(ns gesso.assurance.example.claim-profile-diagnostic-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.live.application-preflight.fixture :as temp]
            [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-requirements-test :as actual]))

(deftest failed-construction-control-retains-business-diagnostic
  (let [job-id :claim-job/requirements
        control-id :claim-control/missing-operation
        r (run/bind-run! (selection/freeze! (assoc fixture/request :selected-job-ids #{job-id}))
                         fixture/run-id fixture/revision (run/environment))
        m (#'fixture/manifest r)
        job (first (:jobs m))
        observe (fn [broken?]
                  (let [records (atom [])
                        counters (ref t/*initial-report-counters*)]
                    (binding [t/*report-counters* counters t/*test-out* (java.io.StringWriter.)]
                      (with-redefs-fn (cond-> {#'controls/emit! (fn [& args]
                                                                 (swap! records conj (apply controls/observation
                                                                                           {:binding (:binding r) :job-id job-id} args)))}
                                         broken? (assoc #'boot/require-original-assembly! requirements/compare-prepared!))
                        #(actual/observe-original-construction-and-missing-operation-refusal)))
                    {:records @records :counts @counters}))
        good (observe false)
        bad (observe true)
        evaluate (fn [records exit]
                   (let [correlation (run/correlate! r fixture/root m [(#'fixture/receipt m job exit)]
                                                     {(:id job) [(#'fixture/marker r job exit)]})]
                     (report/report! r correlation {(:id job) records})))
        passed (evaluate (:records good) 0)
        failed (evaluate (:records bad) 1)
        detail (get-in failed [:blocker-details control-id])
        absent (get-in (evaluate [] 1) [:blocker-details control-id])]
    (is (zero? (get-in good [:counts :fail])))
    (is (pos? (get-in bad [:counts :fail])))
    (is (zero? (get-in bad [:counts :error])))
    (is (= 2 (count (:records good)) (count (:records bad))))
    (is (= :passed (get-in passed [:gates control-id :status])))
    (is (= :failed (:status detail)))
    (is (= :request/claim (:operation detail)))
    (is (= :boundary/application-preflight (:expected-boundary detail) (:observed-boundary detail)))
    (is (nil? (:refusing-boundary detail)))
    (is (= {:outcome :refused :executor-calls 0} (:expected-effect detail)))
    (is (= {:outcome :accepted :refusal nil :executor-calls 0} (:observed-effect detail)))
    (is (= 'gesso.assurance.example.claim-requirements/surface-declaration (get-in detail [:declaration-location :var])))
    (is (= 'gesso.assurance.example.claim-boot/require-original-assembly! (get-in detail [:enforcement-location :var])))
    (is (= [:operation] (get-in detail [:declaration-location :path])))
    (is (re-find #"returned instead of refusing" (:message detail)))
    (is (re-find #"Restore the original construction coverage check" (:repair detail)))
    (is (nil? (:observed-effect absent)))
    (is (not= (:repair detail) (:repair absent)))
    (is (= 21 (count (:required-gates passed)) (count (:required-gates failed))))
    (is (= :none (:release-authority failed)))
    (is (= :not-issued (:certificate failed)))))

(deftest collect-cli-retains-original-control-floor
  (temp/with-temp-dir
   (fn [dir]
     (let [root (.getCanonicalPath (io/file "."))
           job-id :claim-job/requirements
           id :claim-control/missing-operation
           r (run/bind-run! (selection/freeze! (assoc fixture/request :selected-job-ids #{job-id}))
                            fixture/run-id fixture/revision (run/environment))
           inventory (dissoc (run/shard-config! r root) :version)
           m (assoc inventory :format :shard/jobs :version 1
                    :inventory-sha256 (#'run/inventory-sha256 inventory))
           j (first (:jobs m))
           receipt (#'fixture/receipt m j 0)
           supervisor {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                       :overall :pass :unpublished [] :jobs [receipt]}
           run-file (io/file dir "run.edn")
           basket (io/file dir "basket")
           logfile (io/file basket (:log receipt))
           records (atom [])
           calls (atom [])]
       ;; Genuine original construction observations; checkout identity and
       ;; stopped supervisor report are supplied fixture premises.
       (with-redefs [controls/emit! (fn [& args]
                                    (swap! records conj (apply controls/observation
                                                              {:binding (:binding r) :job-id job-id} args)))]
         (actual/observe-original-construction-and-missing-operation-refusal))
       (is (= #{:claim-control/original-assembly id} (set (map :control-id @records))))
       (.mkdirs (io/file basket "results"))
       (.mkdirs (io/file basket "logs"))
       (spit run-file (pr-str r))
       (spit (io/file basket "jobs.edn") (pr-str m))
       (spit (io/file basket "results" (str (:id j) ".edn")) (pr-str receipt))
       (spit logfile (str "GESSO-ASSURANCE-EXECUTION " (pr-str (#'fixture/marker r j 0)) "\n"))
       (let [emit! #(spit logfile (str controls/marker-prefix (pr-str %) "\n") :append true)
             collect! #(edn/read-string (with-out-str (run/-main "collect" (str run-file) (str basket))))]
         (doseq [record @records :when (not= id (:control-id record))] (emit! record))
         (with-redefs [run/revision! (constantly fixture/revision)
                       shell/sh (fn [& argv]
                                  (swap! calls conj (vec argv))
                                  {:exit 0 :out (pr-str supervisor) :err ""})]
           (let [before (collect!)
                 detail (get-in before [:gate-report :blocker-details id])]
             (is (= :incomplete (:status detail)))
             (is (= :request/claim (:operation detail)))
             (is (= :boundary/application-preflight (:expected-boundary detail)))
             (is (nil? (:observed-boundary detail)))
             (is (= 'gesso.assurance.example.claim-requirements/surface-declaration
                    (get-in detail [:declaration-location :var])))
             (is (= [:operation] (get-in detail [:declaration-location :path])))
             (is (= 'gesso.assurance.example.claim-boot/require-original-assembly!
                    (get-in detail [:enforcement-location :var])))
             (is (= :skipped (get-in before [:gate-report :gates :claim-control/wrong-target :status])))
             (is (= 1 (run/dispatch-exit-code "dispatch-narrow" before)))
             (doseq [record @records :when (= id (:control-id record))] (emit! record))
             (let [after (collect!)]
               (is (= r (:run before) (:run after)))
               (is (= 21 (count (get-in before [:gate-report :required-gates]))
                         (count (get-in after [:gate-report :required-gates]))))
               (is (= (get-in before [:gate-report :required-gates])
                      (get-in after [:gate-report :required-gates])))
               (is (= :passed (get-in after [:gate-report :gates id :status])))
               (is (= :boundary/application-preflight
                      (get-in after [:gate-report :gates id :observation :boundary])))
               (is (nil? (get-in after [:gate-report :blocker-details id])))
               (is (= 0 (run/dispatch-exit-code "dispatch-narrow" after)))
               (doseq [result [before after]]
                 (is (= 1 (run/dispatch-exit-code "dispatch" result)))
                 (is (= :blocked (get-in result [:gate-report :status])))
                 (is (= :none (get-in result [:execution-summary :authority])))
                 (is (= :not-issued (get-in result [:execution-summary :certificate])))
                 (is (= 19 (count (get-in result [:execution-summary :unselected-controls])))))))
           (is (= 4 (count @calls)))
           (is (every? #{["shard" "report" (.getCanonicalPath basket) "--edn" :dir root]} @calls))))))))
