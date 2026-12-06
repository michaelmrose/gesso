(ns gesso.assurance.operational-build-inputs
  "Selected compiler input observations. Trusted local process and filesystem;
   not compiler correctness, authenticated receipts or complete toolchain identity."
  (:require [gesso.assurance.wire-edn :as wire]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.live.browser.artifact :as artifact]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.io File]
           [java.lang.management ManagementFactory]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files Path FileVisitOption LinkOption]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- reject! [reason data]
  (throw (ex-info "Selected build inputs or artifacts do not correspond."
                  (assoc data :error/type ::invalid-build-inputs :reason reason))))

(defn- hex [bytes] (.formatHex (HexFormat/of) bytes))

(defn fingerprint [value]
  ;; Both canonical map ordering and the final encoding must be independent
  ;; of diagnostic printing, or changed source bytes can be hidden.
  (wire/with-print-settings
    (let [order #(compare (pr-str %1) (pr-str %2))
          canonical (walk/postwalk #(if (map? %) (into (sorted-map-by order) %) %) value)]
      (hex (.digest (MessageDigest/getInstance "SHA-256")
                    (.getBytes (pr-str canonical) StandardCharsets/UTF_8))))))

(defn file-identity! [file]
  (let [file (io/file file) digest (MessageDigest/getInstance "SHA-256")]
    (when-not (.isFile file) (reject! :missing-input {:file (str file)}))
    (with-open [in (io/input-stream file)]
      (let [buffer (byte-array 65536)]
        (loop [size 0]
          (let [n (.read in buffer)]
            (if (neg? n)
              {:size size :sha256 (hex (.digest digest))}
              (do (.update digest buffer 0 n) (recur (+ size n))))))))))

(defn tree-identity! [dir]
  (let [root (.toPath (.getCanonicalFile (io/file dir)))]
    (when-not (Files/isDirectory root (make-array LinkOption 0))
      (reject! :missing-input-directory {:directory (str dir)}))
    (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
      (let [rows (->> (iterator-seq (.iterator paths))
                      (keep (fn [^Path p]
                              (cond (Files/isSymbolicLink p) (reject! :symbolic-input {:path (str p)})
                                    (Files/isRegularFile p (make-array LinkOption 0))
                                    [(str (.relativize root p)) (file-identity! (.toFile p))]
                                    (Files/isDirectory p (make-array LinkOption 0)) nil
                                    :else (reject! :unsupported-input {:path (str p)}))))
                      (sort-by first) vec)]
        {:files (count rows) :sha256 (fingerprint rows)}))))

(defn source-inputs!
  "Hash ordered, resolved classpath entries including actual source contents.
   Checkout-relative names permit comparison in a second checkout. External
   locations remain explicit. Missing files and nested symlinks fail closed."
  [root classpath]
  (let [root (.toPath (.getCanonicalFile (io/file root)))
        entry (fn [path]
                (let [input (io/file path)
                      file (.getCanonicalFile (if (.isAbsolute input) input (io/file (.toFile root) path)))
                      p (.toPath file)]
                  [(if (.startsWith p root) [:checkout (str (.relativize root p))] [:external (str p)])
                   (if (.isDirectory file) [:directory (tree-identity! file)] [:file (file-identity! file)])]))]
    (when-not (seq classpath) (reject! :empty-classpath {}))
    {:configuration (mapv (fn [name] [name (file-identity! (.toFile (.resolve root name)))])
                          ["deps.edn" "bb.edn" "build.clj"])
     :classpath (mapv entry classpath)}))

(defn- command-output! [& args]
  (let [{:keys [exit out]} (apply shell/sh args)]
    (when-not (zero? exit) (reject! :tool-probe-failed {:tool (first args) :exit exit}))
    (str/trim out)))

(defn- executable! [path]
  (let [file (.getCanonicalFile (io/file (str path)))]
    (when-not (.canExecute file) (reject! :non-executable-tool {:path (str file)}))
    {:path (str file) :bytes (file-identity! file)}))

(defn- aliases [lane]
  (case lane :browser [:dev :outbox-browser] :node [:dev :portable-rule-job] :release [:dev]))

(defn observe!
  "Observe the running JVM and its actual classpath. Probe only the selected
   external launcher. The declared aliases are configuration, not evidence
   that a tools.deps invocation resolved exactly that basis."
  [lane browser-launcher]
  (let [root (io/file (System/getProperty "user.dir"))
        deps (edn/read-string (slurp (io/file root "deps.edn")))
        java-home (io/file (System/getProperty "java.home"))
        java-executable (str (io/file java-home "bin" (if (str/starts-with? (System/getProperty "os.name") "Windows") "java.exe" "java")))
        running-java (.orElse (.command (.info (java.lang.ProcessHandle/current))) nil)
        jvm-file (some #(when (.isFile %) %) (map #(io/file java-home % "server" (System/mapLibraryName "jvm")) ["lib" "bin"]))
        cljs-version ((requiring-resolve 'cljs.util/clojurescript-version))
        clj-version (clojure-version)
        declared (aliases lane)
        [node-version node-path] (when (= lane :node)
                                   (str/split-lines (command-output! "node" "-p" "process.version + '\\n' + process.execPath")))]
    (when-not (and (= 25 (.feature (Runtime/version))) jvm-file running-java
                   (= (executable! running-java) (executable! java-executable))
                   (= clj-version (get-in deps [:deps 'org.clojure/clojure :mvn/version]))
                   (= cljs-version (get-in deps [:aliases :dev :extra-deps 'org.clojure/clojurescript :mvn/version]))
                   (every? #(contains? (:aliases deps) %) declared))
      (reject! :unexpected-compiler-toolchain {:java (str (Runtime/version)) :clojure clj-version :clojurescript cljs-version}))
    {:lane lane :declared-aliases declared
     :source (source-inputs! root (str/split (System/getProperty "java.class.path")
                                            (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)) -1))
     :toolchain (merge {:java-version (str (Runtime/version))
                        :java-vendor (System/getProperty "java.vendor")
                        :java (executable! java-executable)
                        :runtime-image (file-identity! (io/file java-home "lib" "modules"))
                        :jvm-library (file-identity! jvm-file)
                        :jvm-arguments-sha256 (fingerprint (vec (.getInputArguments (ManagementFactory/getRuntimeMXBean))))
                        :clojure clj-version :clojurescript cljs-version}
                       (case lane
                         :node {:node (assoc (executable! node-path) :version node-version)}
                         :browser {:browser-launcher (assoc (executable! browser-launcher)
                                                            :version (command-output! (str browser-launcher) "--version"))}
                         :release {}))}))

(defn require-current! [recorded current]
  (when-not (= recorded current)
    (reject! :stale-build-inputs {:recorded (fingerprint recorded) :current (fingerprint current)}))
  recorded)

(defn required-report [lane]
  {:scope :selected-compiler-input-correspondence :lane lane
   :declared-aliases (aliases lane) :java-feature 25
   :input-observation :unchanged :artifact-binding :matched
   :alias-qualification :not-established :compiler-correctness :not-established
   :observer-premise :trusted-local-processes :qualification :not-performed
   :authority :none :certificate :not-issued})

(defn report! [recorded current artifacts current-artifacts]
  (require-current! recorded current)
  (when-not (and (seq artifacts) (= artifacts current-artifacts))
    (reject! :stale-build-artifacts {}))
  (merge (required-report (:lane recorded))
         {:input-sha256 (fingerprint recorded)
          :classpath-sha256 (fingerprint (get-in recorded [:source :classpath]))
          :configuration (get-in recorded [:source :configuration])
          :toolchain (:toolchain recorded) :artifacts artifacts :snapshot recorded}))

(defn- sha256? [x]
  (and (string? x) (boolean (re-matches #"[0-9a-f]{64}" x))))

(defn- file-id? [x]
  (and (= #{:size :sha256} (set (keys x))) (nat-int? (:size x)) (sha256? (:sha256 x))))

(defn- directory-id? [x]
  (and (= #{:files :sha256} (set (keys x))) (nat-int? (:files x)) (sha256? (:sha256 x))))

(defn- executable-id? [x]
  (and (string? (:path x)) (not (str/blank? (:path x))) (file-id? (:bytes x))))

(defn snapshot-valid? [lane {:keys [declared-aliases source toolchain] :as snapshot}]
  (let [{:keys [configuration classpath]} source
        external (get toolchain (if (= lane :node) :node :browser-launcher))]
    (and (= lane (:lane snapshot)) (= (aliases lane) declared-aliases)
         (= ["deps.edn" "bb.edn" "build.clj"] (mapv first configuration))
         (every? (comp file-id? second) configuration)
         (vector? classpath) (seq classpath)
         (every? (fn [[[location path] [kind descriptor]]]
                   (and (contains? #{:checkout :external} location) (string? path)
                        (case kind :directory (directory-id? descriptor) :file (file-id? descriptor) false))) classpath)
         (every? (set (map first classpath)) (cond-> [[:checkout "src"] [:checkout "resources"]]
                                             (not= lane :release) (conj [:checkout "test"])))
         (string? (:java-version toolchain)) (str/starts-with? (:java-version toolchain) "25.")
         (every? #(and (string? %) (not (str/blank? %))) (map toolchain [:java-vendor :clojure :clojurescript]))
         (executable-id? (:java toolchain)) (file-id? (:runtime-image toolchain)) (file-id? (:jvm-library toolchain))
         (sha256? (:jvm-arguments-sha256 toolchain))
         (if (= lane :release)
           (and (not (contains? toolchain :node)) (not (contains? toolchain :browser-launcher)))
           (and (executable-id? external) (string? (:version external)) (not (str/blank? (:version external))))))))

(defn- browser-artifact? [x]
  (and (= #{:algorithm :digest :size} (set (keys x))) (= :sha-256 (:algorithm x))
       (sha256? (:digest x)) (pos-int? (:size x))))

(defn application-stamps []
  {:claim (artifact/stamp (entrypoint/compile-browser-assembly! (boot/browser-declaration)))
   :reservation (artifact/stamp (entrypoint/compile-browser-assembly! (reservation/browser-declaration)))})

(defn- application-receipts-match? [receipts artifacts]
  (let [stamps (application-stamps)]
    (and (= #{:claim :reservation} (set (keys receipts)))
         (every? (fn [[role stamp]]
                   (let [receipt (get receipts role)]
                     (and (build/receipt? receipt) (= stamp (:stamp receipt))
                          (= (get artifacts role) (:artifact receipt))))) stamps))))

(def framework-job-id :claim-job/browser-framework)

(defn bytes-identity [^bytes bytes]
  {:algorithm :sha-256 :size (alength bytes)
   :digest (hex (.digest (MessageDigest/getInstance "SHA-256") bytes))})

(def required-framework-scenarios
  #{:repeated-chromium-launches-survive-prior-root-cleanup-test
    :queued-progression-survives-real-htmx-sse-single-flight-test
    :failed-refresh-advances-queued-progression-through-real-send-error-test
    :http-response-error-advances-queued-progression-without-swapping-error-body-test
    :sse-reconnect-queues-one-advisory-successor-behind-in-flight-refresh-test
    :canonical-progression-after-reconnect-advisory-refresh-queues-authoritative-successor-test
    :multiple-canonical-progressions-compose-behind-reconnect-advisory-refresh-test
    :duplicate-canonical-progression-is-idempotent-behind-reconnect-advisory-refresh-test
    :duplicate-authority-already-carried-by-bound-request-does-not-schedule-successor-test
    :duplicate-covered-authority-plus-new-authority-queues-only-new-successor-test
    :failed-bound-canonical-refresh-preserves-active-and-queued-authority-test
    :failed-bound-canonical-refresh-via-http-error-preserves-active-and-queued-authority-test
    :two-isolated-browser-contexts-preserve-independent-single-flight-and-shared-authority-test
    :targeted-canonical-progression-does-not-leak-across-browser-contexts-test
    :targeted-and-shared-canonical-progression-compose-per-browser-context-test
    :inconsistent-sse-progression-fails-closed-without-advisory-downgrade-test
    :retired-fragment-aborts-in-flight-request-and-cannot-resurrect-replacement-test
    :continuity-restore-failure-is-local-and-later-refresh-recovers-test
    :explicit-refresh-preserves-debt-across-cancelled-physical-swap-test
    :managed-response-refusals-preserve-physical-footprint-and-debt-test
    :automatic-acquisition-grant-survives-competing-real-htmx-requests-test
    :automatic-acquisition-grant-preserves-debt-after-cancelled-real-htmx-swap-test})

(defn framework-report [runtime responses summary scenarios]
  {:scope :selected-framework-browser-integration-v2
   :runtime runtime :responses responses :summary summary :scenarios scenarios
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn framework-webjar-assets []
  (let [resource-id (fn [paths]
                      (when-let [url (some io/resource paths)]
                        (bytes-identity (.getBytes (slurp url) StandardCharsets/UTF_8))))]
    {"/assets/htmx-2.0.7.js"
     (resource-id ["META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"
                   "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.js"])
     "/assets/htmx-ext-sse-2.2.4.js"
     (resource-id ["META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.min.js"
                   "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"
                   "META-INF/resources/webjars/htmx-ext-sse/2.2.4/sse.min.js"
                   "META-INF/resources/webjars/htmx-ext-sse/2.2.4/sse.js"])}))

(defn framework-matches? [{:keys [runtime responses summary scenarios] :as report}]
  (try
    (and (browser-artifact? runtime)
       (= report (framework-report runtime responses summary scenarios))
       (= #{"/assets/htmx-2.0.7.js" "/assets/htmx-ext-sse-2.2.4.js" "/assets/gesso-live.js"}
          (set (keys responses)))
       (every? (fn [[_ {:keys [status artifact] :as response}]]
                 (and (= #{:status :artifact} (set (keys response)))
                      (= 200 status) (browser-artifact? artifact))) responses)
       (= (assoc (framework-webjar-assets) "/assets/gesso-live.js" runtime)
          (into {} (map (fn [[path response]] [path (:artifact response)])) responses))
       (= #{:test :pass :fail :error :type} (set (keys summary)))
       (= :summary (:type summary))
       (= (count required-framework-scenarios) (:test summary)) (pos-int? (:pass summary))
       (= #{:began :ended} (set (keys scenarios)))
       (every? #(and (vector? %) (= (count required-framework-scenarios) (count %))
                     (= required-framework-scenarios (set %)))
               ((juxt :began :ended) scenarios))
       (= 0 (:fail summary) (:error summary)))
    (catch Exception _ false)))

(defn browser-join [binding application-reports framework]
  (let [artifacts (get-in application-reports [:build-inputs :artifacts])
        claim (:claim artifacts) reservation (:reservation artifacts)
        bound (get-in binding [:artifact-binding :receipt :artifact])
        runtime (:runtime framework)
        framework-ok? (boolean (framework-matches? framework))
        distinct? (and (every? browser-artifact? [claim reservation bound runtime])
                       (not= (:digest claim) (:digest reservation))
                       (not= (:digest bound) (:digest reservation))
                       (not (contains? (set (map :digest [claim reservation bound])) (:digest runtime))))]
    {:status (if (and framework-ok? distinct?) :matched :incomplete-or-mismatched)
     :framework (if framework-ok? :matched :unobserved-or-mismatched)
     :distinct-artifacts? (boolean distinct?)
     :qualification :not-performed :authority :none :certificate :not-issued}))

(defn matches-report?
  "Check the detailed run-bound diagnostic, not just its required labels.
   Entirely fabricated observer output remains outside this trust boundary."
  [binding lane reports]
  (try
    (let [{:keys [snapshot artifacts run-fingerprint] :as report} (:build-inputs reports)]
      (and (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) run-fingerprint)
           (snapshot-valid? lane snapshot)
           (= report (assoc (report! snapshot snapshot artifacts artifacts) :run-fingerprint run-fingerprint))
           (case lane
             :browser (and (application-receipts-match? (:assembly-receipts reports) artifacts)
                           (not= (get-in artifacts [:claim :digest]) (get-in artifacts [:reservation :digest]))
                           (= #{:claim :reservation} (set (keys artifacts)))
                           (every? browser-artifact? (vals artifacts))
                           (= (:claim artifacts) (get-in reports [:browser :artifact])
                              (get-in reports [:pending-reload :artifact]) (get-in reports [:unresolved-reload :artifact]))
                           (= (:reservation artifacts) (get-in reports [:reservation-browser :artifact])))
             :node (and (= #{:runner :compiled-tree} (set (keys artifacts)))
                        (file-id? (:runner artifacts)) (pos? (get-in artifacts [:runner :size]))
                        (directory-id? (:compiled-tree artifacts)) (pos? (get-in artifacts [:compiled-tree :files]))))))
    (catch Exception _ false)))
