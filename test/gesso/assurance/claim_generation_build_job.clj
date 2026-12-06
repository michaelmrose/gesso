(ns gesso.assurance.claim-generation-build-job
  "Explicit independently built, same-source Claim generations. Run build in
   two fresh JVMs, then verify and exercise in a third with the same classpath.
   The local compiler, report writer and process supervisor remain trusted."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.claim-generation-fixture :as generation]
            [gesso.assurance.claim-rollback-fixture :as rollback]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.optimistic.protocol :as protocol])
  (:import [java.io File]
           [java.util UUID]
           [java.util.regex Pattern]))

(defn- require! [condition reason]
  (when-not condition (throw (ex-info "Claim generation build pair refused." {:reason reason}))))

(defn snapshot! []
  {:inputs (inputs/source-inputs! (System/getProperty "user.dir")
             (str/split (System/getProperty "java.class.path")
                        (re-pattern (Pattern/quote File/pathSeparator))))
   :java (str (Runtime/version))
   :clojure (clojure-version)
   :decoder {:version protocol/version
             :protocol (inputs/file-identity! (io/file (io/resource "gesso/live/optimistic/protocol.cljc")))
             :transport (inputs/file-identity! "src/gesso/live/outbox/http_operation.clj")}})

(defn- report-file [path] (io/file (str path ".generation.edn")))

(defn build! [path]
  (require! (and (not (.exists (io/file path)))
                 (not (.exists (report-file path)))) :existing-build-output)
  (let [before (snapshot!)
        receipt (boot/build-browser! path)]
    (inputs/require-current! before (snapshot!))
    (let [report {:build-id (UUID/randomUUID) :pid (.pid (java.lang.ProcessHandle/current))
                  :path (.getCanonicalPath (io/file path))
                  :snapshot before :receipt receipt}]
      (spit (report-file path) (pr-str report))
      (prn :generation-built (select-keys report [:build-id :pid :path :receipt]))
      report)))

(defn verified! [path snapshot]
  (let [report (edn/read-string (slurp (report-file path)))
        receipt (build/verify-generated-artifact!
                 (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)]
    (require! (= snapshot (:snapshot report)) :changed-build-inputs)
    (require! (= (.getCanonicalPath (io/file path)) (:path report)) :changed-artifact-location)
    (require! (= receipt (:receipt report)) :changed-artifact-receipt)
    (require! (and (uuid? (:build-id report)) (pos-int? (:pid report))) :invalid-build-identity)
    report))

(defn verified-pair! [old-path new-path snapshot]
  (let [old (verified! old-path snapshot)
        new (verified! new-path snapshot)]
    (require! (and (not= (:path old) (:path new))
                   (not= (:build-id old) (:build-id new))
                   (not= (:pid old) (:pid new))) :reused-build)
    (require! (= (get-in old [:receipt :stamp]) (get-in new [:receipt :stamp])) :different-manifest)
    [old new]))

(defn exercise! [old-path new-path]
  (let [snapshot (snapshot!)
        [old new] (verified-pair! old-path new-path snapshot)]
    (let [counts (ref t/*initial-report-counters*)]
      (binding [t/*report-counters* counts
                recovery/*source-owned-claim-artifact* old-path
                recovery/*source-owned-claim-response-loss* true
                recovery/*source-owned-claim-compatible-generation* true
                generation/*successor-artifact* new-path]
        (recovery/check-source-owned-claim-startup-with-recorded-artifact!))
      (inputs/require-current! snapshot (snapshot!))
      (verified! old-path snapshot)
      (verified! new-path snapshot)
      (prn :generation-pair {:scope :independent-builds-same-source-and-decoder
                             :old (select-keys old [:build-id :pid :receipt])
                             :new (select-keys new [:build-id :pid :receipt])
                             :decoder (:decoder snapshot)
                             :assertions @counts :browser :not-observed :authority :none})
      (require! (and (pos? (:pass @counts)) (zero? (+ (:fail @counts) (:error @counts))))
                :generation-exercise-failed))))

(defn exercise-browser! [old-path new-path]
  (let [snapshot (snapshot!)
        [old new] (verified-pair! old-path new-path snapshot)
        ;; Do not load Chromium infrastructure in a compiler-only invocation.
        observe! (requiring-resolve 'gesso.assurance.example.claim-browser-observation/run-observation!)
        result (binding [generation/*successor-artifact* new-path]
                 (observe! old-path "compatible-generation"))
        facts (get-in result [:facts :recovery])]
    (inputs/require-current! snapshot (snapshot!))
    (verified-pair! old-path new-path snapshot)
    (require! (and (:passed? result)
                   (= (:receipt old) (get-in result [:facts :startup :receipt]))
                   (true? (get-in facts [:reload :asset-matches?]))
                   (= :already-incorporated (get-in facts [:settlement :resolution]))
                   (map? (:server-before facts))
                   (= (:server-before facts) (:server-after facts)))
              :browser-generation-exercise-incomplete)
    (prn :generation-browser-pair {:scope :independent-builds-same-source-and-decoder
                                    :old (select-keys old [:build-id :pid :receipt])
                                    :new (select-keys new [:build-id :pid :receipt])
                                    :facts (:facts result) :browser :observed :authority :none})
    result))

(defn exercise-incompatible! [old-path new-path]
  (let [snapshot (snapshot!)
        [old new] (verified-pair! old-path new-path snapshot)
        test-var (requiring-resolve
                  'gesso.assurance.claim-incompatible-generation-test/obsolete-rendered-action-refused-by-successor-gate)
        counts (ref t/*initial-report-counters*)]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* old-path
              generation/*successor-artifact* new-path]
      (t/test-vars [test-var]))
    (inputs/require-current! snapshot (snapshot!))
    (verified-pair! old-path new-path snapshot)
    (require! (and (= 1 (:test @counts)) (pos? (:pass @counts))
                   (zero? (+ (:fail @counts) (:error @counts))))
              :incompatible-generation-exercise-failed)
    (prn :generation-incompatible-pair
         {:scope :same-decoder-changed-request-gate
          :old (select-keys old [:build-id :pid :receipt])
          :new (select-keys new [:build-id :pid :receipt])
          :decoder (:decoder snapshot) :assertions @counts
          :browser :not-observed :authority :none})
    @counts))

(defn exercise-rollback! [old-path new-path]
  (let [snapshot (snapshot!)
        [old new] (verified-pair! old-path new-path snapshot)
        counts (ref t/*initial-report-counters*)]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* old-path
              recovery/*source-owned-claim-response-loss* true
              recovery/*source-owned-claim-rollback* true
              rollback/*failed-candidate-artifact* new-path]
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))
    (inputs/require-current! snapshot (snapshot!))
    (verified-pair! old-path new-path snapshot)
    (require! (and (pos? (:pass @counts)) (zero? (+ (:fail @counts) (:error @counts))))
              :rollback-generation-exercise-failed)
    (prn :generation-rollback-pair
         {:scope :same-source-failed-installation-rollback
          :old (select-keys old [:build-id :pid :receipt])
          :failed-candidate (select-keys new [:build-id :pid :receipt])
          :assertions @counts :browser :not-observed :authority :none})))

(defn -main [& [mode a b :as args]]
  (try
    (case mode
      "build" (do (require! (= 2 (count args)) :invalid-build-arguments) (build! a))
      "exercise" (do (require! (= 3 (count args)) :invalid-exercise-arguments) (exercise! a b))
      "browser" (do (require! (= 3 (count args)) :invalid-exercise-arguments) (exercise-browser! a b))
      "incompatible" (do (require! (= 3 (count args)) :invalid-exercise-arguments) (exercise-incompatible! a b))
      "rollback" (do (require! (= 3 (count args)) :invalid-exercise-arguments) (exercise-rollback! a b))
      (throw (ex-info "Use build PATH, or exercise/browser/incompatible/rollback OLD NEW." {})))
    (finally (shutdown-agents))))
