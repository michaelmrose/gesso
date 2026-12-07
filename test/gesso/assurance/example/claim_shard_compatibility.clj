(ns gesso.assurance.example.claim-shard-compatibility
  "Opt-in cross-repository wire regression. Synthetic dispositions, no
   worker execution, native custody or release authority."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as profile-jobs]
            [gesso.assurance.example.claim-profile-managed-inventory-test :as inventory]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-acceptance-jobs :as operational]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

;; Run actual Shard publication functions in Babashka, not replicas of
;; its digest, timeout policy, claim, start or receipt writers.
(def ^:private publish-fixture
  '(do
     (require '[clojure.edn :as edn] '[clojure.java.io :as io]
              '[clojure.string :as str])
     (let [[script input] *command-line-args*
           source (str/trimr (slurp script))
           ending "(apply -main *command-line-args*)"
           api (create-ns 'shard_compatibility_fixture)
           {:keys [root head basket inventory exits interrupted claimed]} (edn/read-string (slurp input))]
       (assert (str/ends-with? source ending))
       (System/setProperty "babashka.file" script)
       (binding [*ns* api]
         (load-string (subs source 0 (- (count source) (count ending)))))
       (let [call (fn [name & args] (apply (ns-resolve api name) args))
             policies (into {} (map (fn [{:keys [id timeout-ms]}]
                                      [id ((resolve 'shard.timeout-policy/resolve-job-policy)
                                           timeout-ms {} nil)])) (:jobs inventory))
             manifest (call 'bind-timeout-policy!
                            (call 'inventory-manifest! root head {} inventory) {} policies)
             worker "00000000-0000-0000-0000-000000000099"
             start (java.time.Instant/parse "2026-12-01T00:00:00Z")]
         (call 'publish! basket manifest)
         (doseq [job (:jobs manifest)
                 :let [id (:id job)]
                 :when (or (contains? exits id) (= id interrupted) (= id claimed))]
           (assert (call 'atomic-claim! basket id))
           (when (not= id claimed)
             (call 'publish-job-start! basket manifest job worker start)
             (spit (io/file basket "logs" (str id ".log")) "Synthetic wire regression only\n"))
           (when (contains? exits id)
             (call 'publish-result! basket manifest
                   {:id id :runtime (:runtime job) :worker-id worker
                    :started-at (str start) :completed-at "2026-12-01T00:00:01Z"
                    :duration-ms 1000 :log (str "logs/" id ".log")
                    :status (if (zero? (exits id)) :passed :failed) :exit-code (exits id)})))))))

(defn- checked! [& argv]
  (let [{:keys [exit out err]} (apply shell/sh argv)]
    (when-not (zero? exit)
      (throw (ex-info "Compatibility fixture command failed." {:argv argv :exit exit :stderr err})))
    out))

(defn- check-basket! [script all-passed?]
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           artifact "target/claim.js"
           file (io/file root artifact)
           _ (.mkdirs (.getParentFile file))
           _ (spit file "/* opaque fixture; not a browser build */")
           _ (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) (str file))
           request (cond-> {:profile-id profile/profile-id :artifact-path artifact
                            :selected-operational-job-ids operational/required-job-ids}
                     all-passed? (assoc :observers (zipmap profile-jobs/required-lanes
                                                         (repeat {:status :available}))))
           bound (run/bind-checkout! (selection/freeze! request) (str (random-uuid)) root)
           head (get-in bound [:binding :revision])
           jobs (run/managed-inventory! bound root)
           basket-id "20261201-000000-00000001"
           basket (managed/basket-path root {:ygg-run-id basket-id})
           _ (.mkdirs (.getParentFile (io/file basket)))
           exits (if all-passed?
                   (zipmap (map :id (:jobs jobs)) (repeat 0))
                   {"claim-job-requirements" 0 "claim-job-subject-admission" 7})
           interrupted (when-not all-passed? "claim-job-physical")
           claimed (when-not all-passed? "claim-job-commands")
           input (io/file root "target" "compatibility.edn")]
       (spit input (pr-str {:root root :head head :basket basket :inventory jobs :exits exits
                            :interrupted interrupted :claimed claimed}))
       (checked! "bb" "-e" (pr-str publish-fixture) script (str input))
       (let [manifest (edn/read-string (slurp (io/file basket "jobs.edn")))
             source {:format :shard/source :version 1 :selection :gesso-assurance
                     :git-head head :scope nil :path nil :namespace nil
                     :preflight {:format :shard/preflight :version 1 :status :passed :git-head head
                                 :command ["bb" "script/gesso_test.clj" "preflight"]
                                 :duration-ms 0 :completed-at "2026-12-01T00:00:00Z"}
                     :ygg-run-id basket-id :ygg-snapshot (str "fixture/gesso@ygg-" basket-id)
                     :inventory-sha256 (:inventory-sha256 manifest)
                     :clones [{:dataset (str "fixture/gesso/ygg-" basket-id "-1")
                               :mountpoint (str (io/file root ".ygg/workers/1"))
                               :guid "1" :mounted? true}]}]
         ;; Synthetic source and wrapper markers; no actual mount, control
         ;; or Operational observation, or independent signature.
         (spit (io/file basket "source.edn") (pr-str source))
         (doseq [job (:jobs manifest) :when (contains? exits (:id job))]
           (spit (io/file basket "logs" (str (:id job) ".log"))
                 (str "GESSO-ASSURANCE-EXECUTION "
                      (pr-str (#'run-fixture/marker bound job (exits (:id job)))) "\n") :append true))
         (is (= 18 (count (:jobs manifest))))
         (is (= #{1800000} (set (map :timeout-ms (:jobs manifest)))))
         (is (= :inventory-matched (:status (run/compare-managed-manifest! bound root manifest))))
         (let [collected (run/collect! bound root basket)]
           (if all-passed?
             ;; Even a complete green supervisor report and all correlated
             ;; wrapper exits are insufficient without actual observations.
             (let [combined (get-in collected [:execution-summary :combined-selected])]
               (is (= :ready-to-dispatch (get-in bound [:plan :selection :selection-status])))
               (is (= :pass (:shard-overall collected)))
               (is (= :exits-correlated (:status collected)))
               (is (= #{} (:incomplete-jobs collected)))
               (is (= 18 (count (:jobs collected))))
               (is (every? #(= :passed (get-in % [:receipt :status])) (vals (:jobs collected))))
               (is (= :blocked (:status combined)))
               (is (= (:required-claim-controls combined) (set (keys (:claim-control-blockers combined)))))
               (is (= 21 (count (:claim-control-blockers combined))))
               (is (= operational/required-job-ids (set (keys (:supplement-job-blockers combined)))))
               (is (= #{:incomplete-claim-gates :incomplete-supplement-observations :incomplete-browser-attribution}
                      (:boundary-blockers combined)))
               (is (= :not-performed (:qualification combined)))
               (is (= :none (:authority combined)))
               (is (= :not-issued (:certificate combined))))
             (do
               (is (= :incomplete (:shard-overall collected)))
               (is (= :incomplete-execution (:status collected)))
               (is (= 16 (count (:incomplete-jobs collected))))
               (is (= :passed (get-in collected [:jobs "claim-job-requirements" :receipt :status])))
               (is (= 7 (get-in collected [:jobs "claim-job-subject-admission" :receipt :exit-code])))
               ;; These are actual Shard claim/start publications and report
               ;; rows, not a Gesso-created imitation of the report protocol.
               (let [rows (into {} (map (juxt :id identity))
                                (get-in collected [:attempt-input :supervisor-report :jobs]))]
                 (is (= :claimed-without-result (:status (rows interrupted))
                        (:status (rows claimed))))
                 (is (= {:worker-id "00000000-0000-0000-0000-000000000099"
                         :started-at "2026-12-01T00:00:00Z" :timeout-ms 1800000}
                        (:start-evidence (rows interrupted))))
                 (is (not (contains? (rows claimed) :start-evidence)))
                 (is (= :ready (:status (rows "claim-job-static"))))
                 (is (nil? (get-in collected [:jobs interrupted :receipt])))
                 (is (nil? (get-in collected [:jobs claimed :receipt]))))
               ;; Only the interrupted start is too early; the two completed
               ;; receipts and the claim without a start remain untouched.
               (let [f (io/file basket "claims" interrupted "start.edn")
                     original (slurp f)]
                 (try
                   (spit f (pr-str (assoc (edn/read-string original) :started-at
                                         "2026-11-30T23:59:59.999999999Z")))
                   (is (= :wrong-managed-disposition
                          (:reason (fixture/error-data #(run/collect! bound root basket)))))
                   (finally (spit f original))))
               (is (= collected (run/collect! bound root basket)))))
           (is (= :not-observed (get-in collected [:collection-boundary :workspace])))
           (is (= :none (:authority collected)))
           (is (= :not-issued (:certificate collected))))
         (is (= :wrong-managed-manifest
                (:reason (fixture/error-data
                          #(run/compare-managed-manifest! bound root
                             (assoc-in manifest [:jobs 0 :timeout-ms] 1))))))
         (spit (io/file basket "source.edn") (pr-str (assoc source :git-head "foreign")))
         (is (= :wrong-managed-source
                (:reason (fixture/error-data #(run/collect! bound root basket)))))
         (spit (io/file basket "source.edn") (pr-str source))
         (let [receipt (io/file basket "results" "claim-job-requirements.edn")]
           (spit receipt (pr-str (assoc (edn/read-string (slurp receipt)) :exit-code 9)))
           (let [refusal (fixture/error-data #(run/collect! bound root basket))]
             (is (= :shard-report-rejected (:reason refusal)))
             (is (= 2 (:exit refusal))))))))))

(deftest real-shard-publication-and-collection-wire-compatibility
  (let [script (.getCanonicalPath (io/file (str/trim (checked! "sh" "-c" "command -v shard"))))]
    (println "Wire-only compatibility with" script "(no native custody or authority)")
    (check-basket! script false)))

(deftest real-shard-green-exits-do-not-qualify-unobserved-controls
  (let [script (.getCanonicalPath (io/file (str/trim (checked! "sh" "-c" "command -v shard"))))]
    (check-basket! script true)))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Put the reviewed Shard checkout on PATH; no arguments." {})))
  (let [{:keys [test pass fail error]} (t/run-tests 'gesso.assurance.example.claim-shard-compatibility)]
    (System/exit (if (and (pos? test) (pos? pass) (zero? (+ fail error))) 0 1))))
