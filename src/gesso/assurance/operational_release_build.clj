(ns gesso.assurance.operational-release-build
  "Selected release-build correspondence, relative to trusted local compilation.
   A receipt alone does not identify the compiler input cut."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.wire-edn :as wire]
            [gesso.live.browser.build :as build])
  (:import [java.io PushbackReader]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption StandardCopyOption]))

;; Reviewed exact ordered compiler classpaths from the supplied separately
;; resolved dependency archive. Relocation of identical JAR bytes is allowed;
;; extra, absent or reordered inputs are not. Updating deps requires review.
(def ^:private basis-pins
  {:release [257 "2b1b45a40541391475980e8389269de52bd8edfa8ca68d0da61785e38442cf1c"]
   :node [258 "f0b0b08c46b756b79e19d378a2cf9f9e18b414f2b0cddf39bceed20187830902"]
   :browser [264 "5351294bd5bc3a15339526795103ed2e7c62b5726d6e6354d947a0c7d066d4b8"]})
;; v3772 changed only the :aleph-integration JVM options. Its reviewed
;; configuration digest changes, but the three compiler JAR bases do not.
(def ^:private deps-pin "c483493591e740f5aec30a2f3c496f2e3e9dc6e3a61d3ae2504197b16168c60e")

(def ^:private shared-source-paths #{"src" "resources" "vendor/biff-xtdb/src"})

(defn basis-identity [snapshot]
  (let [entries (get-in snapshot [:source :classpath])
        rows (mapv (fn [[[location path] [kind descriptor]]]
                     (cond
                       (and (= :checkout location) (= :directory kind)
                            (contains? (conj shared-source-paths "test") path)) (str "checkout:" path)
                       (and (= :external location) (= :file kind)
                            (str/ends-with? path ".jar")) (str "jar:" (:size descriptor) ":" (:sha256 descriptor))
                       :else nil)) entries)]
    (when (and (vector? entries) (seq rows) (every? string? rows))
      [(count rows) (:digest (inputs/bytes-identity (.getBytes (str/join "\n" rows) StandardCharsets/UTF_8)))])))

(defn reviewed-basis? [lane snapshot]
  (try
    (and (inputs/snapshot-valid? lane snapshot)
         (= deps-pin (get-in snapshot [:source :configuration 0 1 :sha256]))
         (= (basis-pins lane) (basis-identity snapshot))
         (= "1.12.5" (get-in snapshot [:toolchain :clojure]))
         (= "1.12.145" (get-in snapshot [:toolchain :clojurescript])))
    (catch Exception _ false)))

(defn- shared-cut [source paths]
  {:configuration (:configuration source)
   :directories (into {} (filter (fn [[[location path] _]]
                                   (and (= :checkout location) (contains? paths path))))
                      (:classpath source))})

(defn- java-cut [snapshot]
  (let [t (:toolchain snapshot)]
    (assoc (select-keys t [:java-version :java-vendor :runtime-image :jvm-library :clojure :clojurescript])
           :java-bytes (get-in t [:java :bytes]))))

(defn record [revision snapshot receipt]
  {:scope :reviewed-release-build-v1 :revision revision :snapshot snapshot
   :snapshot-sha256 (inputs/fingerprint snapshot) :receipt receipt})

(defn record-matches? [binding report]
  (try
    (let [{:keys [revision snapshot receipt]} report]
      (and (string? (:revision binding)) (re-matches #"[0-9a-f]{40,64}" revision)
           (= revision (:revision binding))
           (build/receipt? receipt) (= receipt (get-in binding [:artifact-binding :receipt]))
           (reviewed-basis? :release snapshot)
           (= report (record revision snapshot receipt))))
    (catch Exception _ false)))

(defn reviewed-inputs-match?
  "Compare the three reviewed compiler input cuts without requiring build
   artifacts. A pre-dispatch match is diagnostic only; the issuer still
   requires the actual build observations and bound receipt."
  [release node browser]
  (try
    (and (reviewed-basis? :release release)
         (reviewed-basis? :node node) (reviewed-basis? :browser browser)
         (= (java-cut release) (java-cut node) (java-cut browser))
         (= (shared-cut (:source release) shared-source-paths)
            (shared-cut (:source node) shared-source-paths)
            (shared-cut (:source browser) shared-source-paths))
         (= (shared-cut (:source node) #{"test"}) (shared-cut (:source browser) #{"test"})))
    (catch Exception _ false)))

(defn matches? [binding report node browser]
  (try
    (and (record-matches? binding report)
         (reviewed-inputs-match? (:snapshot report)
                                 (get-in node [:build-inputs :snapshot])
                                 (get-in browser [:build-inputs :snapshot]))
         ;; Generated entrypoints intentionally have unique namespaces;
         ;; independently built bytes need not equal the bound artifact.
         (= (get-in report [:receipt :stamp]) (get-in browser [:assembly-receipts :claim :stamp])))
    (catch Exception _ false)))

(defn record-path [artifact-path] (str artifact-path ".release-inputs.edn"))

(defn read-current!
  "Re-read the exact release observation and current checkout source cut.
   Absent or invalid evidence remains unqualified, not a startup credential."
  [root binding]
  (try
    (let [artifact (io/file root (get-in binding [:artifact-binding :path]))
          file (io/file (record-path artifact))]
      (when (and (.isFile file) (not (Files/isSymbolicLink (.toPath file)))
                 (= (.getCanonicalFile file) (.getAbsoluteFile file)))
        (with-open [reader (PushbackReader. (io/reader file))]
          (let [eof (Object.) report (edn/read {:eof eof} reader)]
            (when (and (identical? eof (edn/read {:eof eof} reader))
                       (record-matches? binding report)
                       (= (shared-cut (get-in report [:snapshot :source]) shared-source-paths)
                          (shared-cut (inputs/source-inputs! root (sort shared-source-paths)) shared-source-paths)))
              report)))))
    (catch Exception _ nil)))

(defn- require-fresh-output! [root artifact-path]
  (let [root (.getCanonicalFile (io/file root))
        no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])
        refuse (fn [reason path]
                 (throw (ex-info "Release build requires unused ignored checkout outputs."
                                 {:reason reason :path path})))]
    (when-not (selection/artifact-path? artifact-path)
      (refuse :unsafe-release-output-path artifact-path))
    ;; The normal browser builder may replace an old artifact and receipt.
    ;; Release compilation must instead preserve all three prior files and
    ;; refuse an unusable selection before invoking that builder.
    (doseq [path [artifact-path (build/receipt-path artifact-path) (record-path artifact-path)]]
      (let [file (io/file root path)
            parents (take-while #(not= root %) (iterate #(.getParentFile %) (.getParentFile file)))
            p (.toPath file)]
        (when (or (not= file (.getCanonicalFile file))
                  (Files/isSymbolicLink p)
                  (some (fn [parent]
                          (let [q (.toPath parent)]
                            (or (Files/isSymbolicLink q)
                                (and (Files/exists q no-follow)
                                     (not (Files/isDirectory q no-follow)))))) parents))
          (refuse :unsafe-release-output-path path))
        (when (Files/exists p no-follow)
          (refuse :release-output-exists path))
        (when-not (zero? (:exit (shell/sh "git" "check-ignore" "-q" "--" path :dir (str root))))
          (refuse :release-output-not-ignored path))))
    (io/file root artifact-path)))

(defn build!
  "Build a new release artifact and record its actual unchanged input cut.
   Run from a clean checkout on the reviewed :dev basis, targeting an ignored
   output location. Never retrofit this observation to existing bytes."
  [artifact-path]
  (let [root (System/getProperty "user.dir")
        revision (run/revision! root)
        output (require-fresh-output! root artifact-path)
        sidecar (io/file (record-path output))
        before (inputs/observe! :release nil)]
    (when-not (reviewed-basis? :release before)
      (throw (ex-info "Fresh release build requires the reviewed basis and unused output." {})))
    (let [receipt (boot/build-browser! (str (require-fresh-output! root artifact-path)))]
      (inputs/require-current! before (inputs/observe! :release nil))
      (when-not (= revision (run/revision! root))
        (throw (ex-info "Release checkout changed during build." {})))
      (let [report (record revision before receipt)
            temp (Files/createTempFile (.toPath (.getParentFile (.getAbsoluteFile sidecar)))
                                       "release-inputs-" ".tmp" (make-array java.nio.file.attribute.FileAttribute 0))]
        (try
          (spit (.toFile temp) (wire/encode report))
          (Files/move temp (.toPath sidecar) (into-array java.nio.file.CopyOption [StandardCopyOption/ATOMIC_MOVE]))
          report
          (finally (Files/deleteIfExists temp)))))))

(defn -main [& [artifact-path :as args]]
  (when-not (= 1 (count args)) (throw (ex-info "Supply one new ignored release artifact path." {})))
  (try (prn (select-keys (build! artifact-path) [:scope :revision :snapshot-sha256 :receipt]))
       (finally (shutdown-agents))))
