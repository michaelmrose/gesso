(ns gesso.assurance.operational-claim-browser-job
  "Fresh advanced Claim and Reservation builds followed by installed Chromium observations.
   The ordinary JVM suite never launches this explicit job."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.assurance.claim-generation-fixture :as generation-fixture]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-browser-observation :as browser]
            [gesso.assurance.example.reservation-browser-observation :as reservation-browser]
            [gesso.assurance.operational-browser-inventory :as contract]
            [gesso.assurance.claim-generation-build-job :as generation]
            [gesso.assurance.operational-generation :as generation-contract]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.live.browser.chromium :as chromium]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.nio.file Files]
           [java.util.concurrent TimeUnit]))

(defn- stage! [id f]
  ;; A returned observer is not necessarily a passing observation. Retain
  ;; the last entered boundary even if an external call never returns.
  (prn {:operational-browser-stage id :event :started})
  (flush)
  (let [result (f)]
    (prn {:operational-browser-stage id :event :returned})
    (flush)
    result))

(defn- observe-adapter-reports! [binding]
  (let [report {:scope :reviewed-pure-browser-adapter-v1
                :run-fingerprint (:run-fingerprint binding)
                :tests (reader-job/observe-tests! (floors/required-tests :reviewed-pure-browser-adapter-v1))}
        settlement-report {:scope :reviewed-browser-settlement-v1
                           :run-fingerprint (:run-fingerprint binding)
                           :tests (select-keys (:tests report) (floors/required-test-ids :reviewed-browser-settlement-v1))}]
    (when-not (and (floors/complete-report? :reviewed-pure-browser-adapter-v1 report binding)
                   (floors/complete-report? :reviewed-browser-settlement-v1 settlement-report binding))
      (throw (ex-info "Incomplete browser adapter or settlement observations." {})))
    {:pure-adapter report :optimistic-settlement settlement-report}))

(defn- compile-generation! [classpath path]
  (let [argv [(str (io/file (System/getProperty "java.home") "bin" "java"))
              "-Xmx1800m" "-Xss2m" "--add-opens=java.base/java.nio=ALL-UNNAMED"
              "--enable-native-access=ALL-UNNAMED" "-Dio.netty.tryReflectionSetAccessible=true"
              "-Dio.netty.noUnsafe=false" "-cp" classpath
              "clojure.main" "-m" "gesso.assurance.claim-generation-build-job" "build" path]
        p (.start (doto (ProcessBuilder. ^java.util.List argv) (.inheritIO)))]
    (try
      (when-not (and (.waitFor p 600 TimeUnit/SECONDS) (zero? (.exitValue p)))
        (throw (ex-info "Independent generation compilation failed." {})))
      (finally (when (.isAlive p) (.destroyForcibly p) (.waitFor p 5 TimeUnit/SECONDS))))))

(defn- compile-incompatible! [snapshot dir]
  (let [root (io/file dir "incompatible-overlay")
        source (io/file "src/gesso/live/optimistic/protocol.cljc")
        target (io/file root "gesso/live/optimistic/protocol.cljc")
        path (str (io/file dir "incompatible.js"))
        version generation-contract/incompatible-version
        old (str "  \"" protocol/version "\")")
        new (str "  \"" version "\")")
        text (slurp source)
        cp (str (.getCanonicalPath root) java.io.File/pathSeparator (System/getProperty "java.class.path"))]
    (when-not (= 1 (count (re-seq (re-pattern (java.util.regex.Pattern/quote old)) text)))
      (throw (ex-info "Original protocol version declaration changed." {})))
    (.mkdirs (.getParentFile target))
    (spit target (str/replace text old new))
    (let [overlay (inputs/source-inputs! (System/getProperty "user.dir") [(.getCanonicalPath root)])
          expected (-> snapshot
                       (update-in [:inputs :classpath] #(into (:classpath overlay) %))
                       (assoc-in [:decoder :version] version)
                       (assoc-in [:decoder :protocol] (inputs/file-identity! target)))]
      (compile-generation! cp path)
      (with-redefs [protocol/version version]
        (generation/verified! path expected)))))

(defn- observe-generations! [run-binding old-path new-path]
  (compile-generation! (System/getProperty "java.class.path") new-path)
  (let [snapshot (generation/snapshot!)
        [old new] (generation/verified-pair! old-path new-path snapshot)
        a (:receipt old) b (:receipt new)
        forward (contract/compare-compatible! a b (generation/exercise-browser! old-path new-path))
        reverse (contract/compare-compatible! b a (generation/exercise-browser! new-path old-path))
        incompatible (compile-incompatible! snapshot (.getParentFile (io/file new-path)))
        counts (binding [generation-fixture/*incompatible-artifact* (:path incompatible)]
                 (generation/exercise-incompatible! old-path new-path))]
    (inputs/require-current! snapshot (generation/snapshot!))
    (generation/verified-pair! old-path new-path snapshot)
    {:scope :reviewed-same-source-generations-v1 :run-fingerprint (:run-fingerprint run-binding)
     :old (select-keys old [:build-id :pid :receipt]) :new (select-keys new [:build-id :pid :receipt])
     :snapshot snapshot :forward forward :reverse reverse
     :incompatible-build (select-keys incompatible [:build-id :pid :receipt :snapshot])
     :incompatible {:scope :controlled-incompatible-wire-and-request-gate :from (:artifact a) :to (:artifact b)
                    :rejected-artifact (get-in incompatible [:receipt :artifact]) :counts counts}}))

(defn execute! []
  (let [dir (.toFile (Files/createTempDirectory "gesso-operational-browser-"
                                                (make-array java.nio.file.attribute.FileAttribute 0)))
        path (.getPath (io/file dir "claim.js"))
        verify! #(build/verify-generated-artifact!
                   (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)]
    (try
      (let [observe-inputs! #(inputs/observe! :browser (chromium/chromium-executable))
            before (observe-inputs!)
            provider-binding (or (:binding (observation/current-context)) {:run-fingerprint "standalone"})
            compiler-provider (providers/observe! provider-binding :compiler)
            require-inputs! #(inputs/require-current! before (observe-inputs!))
            built (stage! :claim-build #(if (= contract/job-id (:job-id (observation/current-context)))
                                         (:receipt (generation/build! path))
                                         (boot/build-browser! path)))
            _ (require-inputs!)
            _ (when-not (= built (verify!))
                (throw (ex-info "Fresh Claim artifact changed before browser execution." {})))
            observed (stage! :matrix #(browser/run-observation! path "matrix"))
            _ (prn (:report observed))
            report (contract/compare! built (verify!) observed)
            pending (stage! :pending-reload #(browser/run-observation! path "pending-reload"))
            held (contract/compare-pending! built (verify!) pending)
            committed (stage! :unresolved-reload #(browser/run-observation! path "unresolved-reload"))
            _ (when-not (true? (:passed? committed))
                (throw (ex-info "Committed response-loss browser observation failed."
                                {:phase :unresolved-reload
                                 :counts (get-in committed [:facts :startup :counts])})))
            missing (stage! :missing-reload #(browser/run-observation! path "missing-reload"))
            unresolved (contract/compare-unresolved! built (verify!) committed missing)
            reservation (stage! :reservation-browser #(reservation-browser/build-and-execute! require-inputs!))
            binding (:binding (observation/current-context))
            adapter-reports (when (= contract/job-id (:job-id (observation/current-context)))
                              (stage! :pure-adapter #(observe-adapter-reports! binding)))
            generations (when (= contract/job-id (:job-id (observation/current-context)))
                          (stage! :generation-pair #(observe-generations! binding path (.getPath (io/file dir "successor.js")))))
            input-report (assoc (inputs/report! before (observe-inputs!)
                                  {:claim (:artifact built) :reservation (get-in reservation [:built :artifact])}
                                  {:claim (:artifact (verify!)) :reservation (get-in reservation [:verified :artifact])})
                           :run-fingerprint (get-in (observation/current-context) [:binding :run-fingerprint]))
            reports (merge {:browser report :pending-reload held :unresolved-reload unresolved
                     :reservation-browser (:report reservation) :build-inputs input-report
                     :assembly-receipts {:claim built :reservation (:built reservation)}}
                      adapter-reports
                      (when generations {:generation-compatibility generations}))]
        (when (and generations (not (generation-contract/matches? binding reports generations)))
          (throw (ex-info "Incomplete generation compatibility report." {})))
        (when-not (= compiler-provider (providers/observe! provider-binding :compiler))
          (throw (ex-info "Compiler provider changed." {})))
        (observation/emit! contract/job-id (assoc reports :compiler-provider compiler-provider))
        reports)
      (finally
        (doseq [file (reverse (file-seq dir))] (io/delete-file file))))))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Claim browser job takes no arguments." {})))
  (try (execute!) (finally (shutdown-agents))))
