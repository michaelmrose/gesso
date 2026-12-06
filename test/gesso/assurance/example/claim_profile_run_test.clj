(ns gesso.assurance.example.claim-profile-run-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-qualification :as qualification]
            [gesso.assurance.example.claim-requirements-test :as requirements-test]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.release.decision :as release]
            [gesso.assurance.claim :as claim]
            [gesso.assurance.example.shared-admission-boundary-test :as admission-test]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.live.application-preflight.fixture :as fixture]))

(def root "/checkout/gesso")
(def request {:profile-id profile/profile-id :selected-job-ids #{:claim-job/requirements :claim-job/subject-admission}})
(def run-id "00000000-0000-0000-0000-000000000001")
(def revision (apply str (repeat 40 "a")))
(defn fixture-artifact-receipt []
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "claim.js")]
       (spit path "/* opaque artifact fixture */")
       (build/record-generated-artifact!
        (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)))))
(defn- bound [] (run/bind-run! (selection/freeze! request) run-id revision (run/environment)))
(defn- manifest [r]
  (let [inventory (-> (run/shard-config! r root) (dissoc :version) (update :jobs #(vec (sort-by :id %))))]
    (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))))
(defn- receipt [m job exit]
  {:format :shard/job-result :version 1 :id (:id job) :runtime (:runtime job)
   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
   :exit-code exit :log (str "logs/" (:id job) ".log")})
(defn- marker [r job exit]
  {:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
   :job-id (get-in job [:unit :profile-job-id]) :shard-job-id (:id job) :exit-code exit})
(defn- reason [f] (:reason (fixture/error-data f)))

(deftest distinct-runs-and-correlated-terminal-exits
  (let [r (bound) m (manifest r) [a b] (:jobs m)
        ar (receipt m a 0) br (receipt m b 1)
        am (marker r a 0) bm (marker r b 1)
        marks {(:id a) [am] (:id b) [bm]}
        report (run/correlate! r root m [ar br] marks)
        other (run/bind-run! (:plan r) "00000000-0000-0000-0000-000000000002" revision (run/environment))]
    (is (= r (edn/read-string (pr-str r))))
    (is (not= (:binding r) (:binding other)))
    (is (not= (:inventory-sha256 m) (:inventory-sha256 (manifest other))))
    (is (= :exits-correlated (:status report)))
    (is (= :failed (get-in report [:jobs (:id b) :receipt :status])))
    (is (= :not-performed (:qualification report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))
    (is (= :missing-receipt (get-in (run/correlate! r root m [ar] {(:id a) [am]}) [:jobs (:id b) :status])))
    (is (= :missing-observation (get-in (run/correlate! r root m [ar br] {(:id a) [am]}) [:jobs (:id b) :status])))
    (let [timeout (assoc br :status :timed-out :exit-code nil)
          incomplete (run/correlate! r root m [ar timeout] {(:id a) [am]})]
      (is (= :incomplete-execution (:status incomplete)))
      (is (= #{(:id b)} (:incomplete-jobs incomplete)))
      (is (= :no-process-exit (get-in incomplete [:jobs (:id b) :status]))))
    (doseq [[expected call]
            [[:wrong-manifest #(run/correlate! other root m [ar br] marks)]
             [:wrong-manifest #(run/correlate! r root (assoc m :inventory-sha256 (apply str (repeat 64 "f"))) [ar br] marks)]
             [:wrong-manifest #(run/correlate! r root (assoc-in m [:jobs 0 :command] ["true"]) [ar br] marks)]
             [:duplicate-receipts #(run/correlate! r root m [ar ar br] marks)]
             [:unexpected-job #(run/correlate! r root m [ar (assoc br :id "foreign")] marks)]
             [:stale-or-invalid-receipt #(run/correlate! r root m [ar (assoc br :inventory-sha256 (:inventory-sha256 (manifest other)))] marks)]
             [:stale-or-invalid-receipt #(run/correlate! r root m [ar (assoc br :status :passed)] marks)]
             [:duplicate-job-observation #(run/correlate! r root m [ar br] (assoc marks (:id a) [am am]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(marker other b 1)]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(assoc-in bm [:binding :revision] (apply str (repeat 40 "b")))]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(assoc-in bm [:binding :environment :java-runtime] "foreign")]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(assoc-in bm [:binding :source-fingerprint] "foreign")]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(assoc bm :job-id (:job-id am))]))]
             [:stale-or-invalid-observation #(run/correlate! r root m [ar br] (assoc marks (:id b) [(assoc bm :exit-code 0)]))]]]
      (is (= expected (reason call))))))

(deftest worker-executes-only-current-command-on-actual-clean-git-source
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (= 0 (:exit r)) (:err r))))
           job-id :claim-job/requirements
           original (jobs/jobs)
           selected (assoc request :selected-job-ids #{job-id})]
       (git! "init" "-q")
       (spit (io/file root "tracked") "original")
       (git! "add" "tracked")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       ;; Execute a real child process against a real Git checkout. Only the
       ;; selected command mapping is replaced for this bounded fixture.
       (with-redefs [jobs/jobs (constantly (mapv #(if (= job-id (:id %)) (assoc % :command ["sh" "-c" "exit 7"]) %) original))]
         (let [head (run/revision! root)
               r (run/bind-run! (selection/freeze! selected) run-id head (run/environment))
               job (first (:jobs (run/shard-config! r root)))
               payload (edn/read-string (peek (:command job)))
               observed (run/execute-job! payload root (:id job))]
           (is (= (marker r job 7) observed))
           (is (= :wrong-job-request (reason #(run/execute-job! payload root "foreign"))))
           (is (= :wrong-job-request (reason #(run/execute-job! (assoc-in payload [:binding :source-fingerprint] "foreign") root (:id job)))))
           (let [foreign (run/bind-run! (:plan r) run-id revision (run/environment))
                 argv (:command (first (:jobs (run/shard-config! foreign root))))]
             (is (= :worker-observation-mismatch (reason #(run/execute-job! (edn/read-string (peek argv)) root (:id job))))))
           (let [foreign (run/bind-run! (:plan r) run-id head (assoc (run/environment) :java-runtime "foreign"))
                 argv (:command (first (:jobs (run/shard-config! foreign root))))]
             (is (= :worker-observation-mismatch (reason #(run/execute-job! (edn/read-string (peek argv)) root (:id job))))))
           (is (= :overlapping-dispatch-paths (reason #(run/dispatch! r root root "/separate-run"))))
           (spit (io/file root "tracked") "dirty")
           (is (= :unclean-or-foreign-checkout (reason #(run/execute-job! payload root (:id job)))))))))))

(deftest collect-matches-validated-report-and-disk-receipts
  (fixture/with-temp-dir
   (fn [dir]
     (let [r (bound) m (manifest r) [a b] (:jobs m)
           ar (merge (receipt m a 0) {:worker-id "worker-a" :started-at "2026-09-01T00:00:00Z"
                                      :completed-at "2026-09-01T00:00:01Z" :duration-ms 1000})
           report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                   :overall :incomplete :unpublished []
                   :jobs [(select-keys ar [:id :runtime :status :worker-id :log :started-at :completed-at :duration-ms])
                          {:id (:id b) :runtime (:runtime b) :status :ready}]}
           result-file (io/file dir "results" (str (:id a) ".edn"))
           log-file (io/file dir (:log ar))
           emit! (fn [value] (spit log-file (str "ordinary diagnostic\nGESSO-ASSURANCE-EXECUTION " (pr-str value) "\n")))
           calls (atom [])]
       (.mkdir (io/file dir "results"))
       (.mkdir (io/file dir "logs"))
       (spit (io/file dir "jobs.edn") (pr-str m))
       (spit result-file (pr-str ar))
       (emit! (marker r a 0))
       ;; Exercise actual file ingestion with a synthetic checkout identity
       ;; and substituted Shard report, not a substituted correlator.
       (with-redefs [run/revision! (constantly revision)
                     shell/sh (fn [& argv] (swap! calls conj argv) {:exit 1 :out (pr-str report) :err ""})]
         (let [result (run/collect! r root dir)]
           (is (= :incomplete (:shard-overall result)))
           (is (= :correlated-exit (get-in result [:jobs (:id a) :status])))
           (is (= :missing-receipt (get-in result [:jobs (:id b) :status])))
           (is (= ["shard" "report" (.getCanonicalPath (io/file dir)) "--edn" :dir root] (vec (first @calls)))))
         (emit! (assoc (marker r a 0) :exit-code 9))
         (is (= :stale-or-invalid-observation (reason #(run/collect! r root dir))))
         (emit! (marker r a 0))
         (spit log-file (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r a 0)) "\n") :append true)
         (is (= :duplicate-job-observation (reason #(run/collect! r root dir))))
         (emit! (marker r a 0))
         (spit result-file (pr-str (assoc ar :worker-id "newer")))
         (is (= :report-receipt-mismatch (reason #(run/collect! r root dir)))))))))

(deftest evaluate-actual-admission-observations-not-process-success
  (let [r (bound) m (manifest r) [a b] (:jobs m)
        ;; Capture the genuine test's observation calls, not invented outcomes.
        actual (atom [])
        job-id :claim-job/subject-admission
        context {:binding (:binding r) :job-id job-id}
        _ (with-redefs [controls/emit! (fn [& args] (swap! actual conj (apply controls/observation context args)))]
            (admission-test/observe-original-claim-subject-admission))
        marks {(:id a) [(marker r a 0)] (:id b) [(marker r b 0)]}
        corr (run/correlate! r root m [(receipt m a 0) (receipt m b 0)] marks)
        status (fn [e id] (get-in e [:controls id :status]))
        positive :claim-control/current-subject negative :claim-control/crossed-handle
        job (:id b)
        eval! #(controls/evaluate! r corr %)
        unobserved (eval! {})
        observed (eval! {job @actual})
        [accepted refused] @actual]
    (is (= job (str (namespace job-id) "-" (name job-id))))
    (is (= 2 (count @actual)))
    (is (= 21 (count (:controls observed))))
    (is (= :unobserved (status unobserved positive) (status unobserved negative)))
    (is (= :observed-match (status observed positive) (status observed negative)))
    (is (= :unobserved (status (eval! {job [accepted]}) negative)))
    (is (= :uncovered (status observed :claim-control/wrong-target)))
    (is (= :unobserved (status observed :claim-control/missing-operation)))
    (is (= :not-performed (:qualification observed)))
    (is (= :none (:authority observed)))
    (is (= :not-issued (:certificate observed)))
    (doseq [wrong [(assoc refused :boundary :boundary/http-admission)
                   (assoc refused :outcome :accepted)
                   (assoc-in refused [:facts :reason] :unknown)
                   (assoc-in refused [:facts :foreign-operation] :slot/reserve)]]
      (is (= :contradicted (status (eval! {job [accepted wrong]}) negative))))
    (doseq [wrong [(assoc-in refused [:binding :run-id] "stale")
                   (assoc refused :control-id :claim-control/wrong-target)
                   (assoc refused :job-id :claim-job/requirements)]]
      (is (= :crossed-or-unsupported-observation (reason #(eval! {job [wrong]})))))
    (is (= :duplicate-control-observation (reason #(eval! {job [refused refused]}))))
    (is (= :unknown-observation-job (reason #(eval! {"foreign" [refused]}))))
    (let [failed (run/correlate! r root m [(receipt m a 0) (receipt m b 1)]
                                 (assoc marks job [(marker r b 1)]))
          missing (run/correlate! r root m [(receipt m a 0) (receipt m b 0)] (dissoc marks job))]
      (doseq [c [failed missing]]
        (is (= :execution-unqualified (status (controls/evaluate! r c {job @actual}) negative)))))
    (is (= :wrong-correlation (reason #(controls/evaluate! r (assoc-in corr [:binding :revision] "wrong") {}))))
    (fixture/with-temp-dir
     (fn [dir]
       (.mkdir (io/file dir "results"))
       (.mkdir (io/file dir "logs"))
       (spit (io/file dir "jobs.edn") (pr-str m))
       (let [receipts (mapv (fn [j] (merge (receipt m j 0)
                                          {:worker-id "worker" :started-at "2026-09-01T00:00:00Z"
                                           :completed-at "2026-09-01T00:00:01Z" :duration-ms 1000})) [a b])
             report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                     :overall :pass :unpublished [] :jobs receipts}]
         (doseq [[j receipt] (map vector [a b] receipts)]
           (spit (io/file dir "results" (str (:id j) ".edn")) (pr-str receipt))
           (spit (io/file dir (:log receipt)) (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r j 0)) "\n")))
         (with-redefs [run/revision! (constantly revision)
                       shell/sh (constantly {:exit 0 :out (pr-str report) :err ""})]
           (let [collected (run/collect! r root dir)]
             (is (= :unobserved (status (:control-evaluation collected) negative)))
             (is (= :incomplete (get-in collected [:gate-report :gates negative :status]))))
           (doseq [record @actual]
             (spit (io/file dir (str "logs/" job ".log"))
                   (str controls/marker-prefix (pr-str record) "\n") :append true))
           (let [e (:control-evaluation (run/collect! r root dir))]
             (is (= :observed-match (status e positive) (status e negative))))))))))

(deftest selected-gate-report-keeps-strength-and-premises-independent
  (let [r (bound) m (manifest r) [a b] (:jobs m)
        actual (atom [])
        context {:binding (:binding r) :job-id :claim-job/subject-admission}
        _ (with-redefs [controls/emit! (fn [& args] (swap! actual conj (apply controls/observation context args)))]
            (admission-test/observe-original-claim-subject-admission))
        [accepted refused] @actual
        corr (fn [exit] (run/correlate! r root m [(receipt m a 0) (receipt m b exit)]
                                       {(:id a) [(marker r a 0)] (:id b) [(marker r b exit)]}))
        positive :claim-control/current-subject negative :claim-control/crossed-handle
        full (report/report! r (corr 0) {(:id b) @actual})
        none (report/report! r (corr 0) {})
        contradicted (report/report! r (corr 0) {(:id b) [accepted (assoc refused :boundary :boundary/http-admission)]})
        failed (report/report! r (corr 1) {(:id b) @actual})
        missing (report/report! r (run/correlate! r root m [] {}) {})]
    (is (= full (edn/read-string (pr-str full))))
    (is (= :blocked (:status full)))
    (is (= 21 (count (:required-gates full)) (count (:gates full))))
    (is (= (:required-gates full) (set (keys (:gates full)))))
    (is (= 9 (count (:requirements full))))
    (is (= 19 (count (:blockers full))))
    (is (= 2 (get-in full [:counts :passed])))
    (doseq [id [positive negative]]
      (is (= :passed (get-in full [:gates id :status])))
      (is (= :tested (get-in full [:gates id :evidence-class])))
      (is (= :incomplete (get-in none [:gates id :status])))
      (is (= :failed (get-in failed [:gates id :status])))
      (is (= :unknown (get-in failed [:gates id :evidence-class])))
      (is (= :missing (get-in missing [:gates id :status]))))
    (is (= :failed (get-in contradicted [:gates negative :status])))
    (is (= (:blockers full) (into {} (map (fn [[id detail]] [id (:status detail)])) (:blocker-details full))))
    (let [wrong (get-in full [:blocker-details :claim-control/wrong-target])]
      (is (= :request/claim (:operation wrong)))
      (is (= "request-list-l1" (:declared-target wrong)))
      (is (nil? (:observed-target wrong)))
      (is (nil? (:refusing-boundary wrong)))
      (is (= :boundary/browser-adoption (:expected-boundary wrong)))
      (is (= :skipped (:status wrong)))
      (is (= [:control :target-id] (:source-path wrong))))
    (let [first (:first-blocker contradicted)]
      (is (= negative (:control first)))
      (is (= :request/claim (:operation first)))
      (is (= :boundary/subject-admission (:expected-boundary first)))
      (is (= :boundary/http-admission (:refusing-boundary first)))
      (is (= :slot/release (get-in first [:observed-facts :foreign-operation])))
      (is (string? (:repair first))))

    (is (= :unknown (get-in contradicted [:gates negative :evidence-class])))
    (is (= :incomplete (get-in full [:gates :claim-control/original-assembly :status])))
    (is (= :skipped (get-in full [:gates :claim-control/typed-source :status])))
    (is (= :skipped (get-in full [:gates :claim-control/wrong-target :status])))
    (is (= #{} (:accepted-premises none)))
    (is (false? (:conditional? none)))
    (is (true? (:conditional? full)))
    (is (= 3 (count (:accepted-premises full))))
    (is (= (:accepted-premises full) (:accepted-premises failed) (:accepted-premises contradicted)))
    (doseq [report [full none contradicted failed missing]]
      (is (= :none (:release-authority report) (:runtime-effect-permission report)))
      (is (= :not-issued (:certificate report)))
      (is (= :not-performed (:qualification report)))
      (is (every? release/gate-statuses (map :status (vals (:gates report)))))
      (is (every? claim/evidence-class? (map :evidence-class (vals (:gates report))))))
    (let [r (run/bind-run! (selection/freeze! (assoc request :observers {:jvm {:status :unavailable :reason "fixture"}}))
                           run-id revision (run/environment))
          m (manifest r)
          c (run/correlate! r root m [] {})
          report (report/report! r c {})]
      (is (= :unavailable (get-in report [:gates positive :status]))))))

(deftest narrow-diagnostic-pass-never-shrinks-strict-profile
  (let [job-id :claim-job/subject-admission
        positive :claim-control/current-subject negative :claim-control/crossed-handle
        browser :claim-control/strict-browser-settlement
        unavailable {:status :unavailable :reason "Chromium cannot navigate in this environment"}
        narrow-request (assoc request :selected-job-ids #{job-id}
                              :observers {:jvm {:status :available} :chromium unavailable})
        bind #(let [plan (selection/freeze! %)]
                (run/bind-run! plan run-id revision (run/environment)
                               (when (run/artifact-required? plan) (fixture-artifact-receipt))))
        r (bind narrow-request)
        actual (atom [])
        _ (with-redefs [controls/emit! (fn [& args]
                                        (swap! actual conj (apply controls/observation
                                                                  {:binding (:binding r) :job-id job-id} args)))]
            (admission-test/observe-original-claim-subject-admission))
        m (manifest r) j (first (:jobs m))
        result (fn [observations exit overall]
                 (let [evaluated (assoc (run/evaluate-attempt! r root
                                         {:manifest m :receipts [(receipt m j exit)]
                                          :exit-markers {(:id j) [(marker r j exit)]}
                                          :control-markers {(:id j) observations}})
                                        :shard-overall overall)]
                   (assoc evaluated :execution-summary (run/execution-summary r evaluated))))
        passed (result @actual 0 :pass)
        summary (:execution-summary passed)]
    (is (= :passed (:narrow-status summary)))
    (is (= :blocked (:strict-status summary)))
    (is (= #{positive negative} (:selected-controls summary)))
    (is (= 21 (count (:original-controls summary))))
    (is (= 19 (count (:unselected-controls summary))))
    (is (= unavailable (get-in summary [:observer-blockers :chromium])))
    (is (= 0 (run/dispatch-exit-code "dispatch-narrow" passed)))
    (is (= 1 (run/dispatch-exit-code "dispatch" passed)))
    (is (= :blocked (get-in passed [:gate-report :status])))
    (is (= :not-issued (:certificate summary)))
    (is (= :none (:authority summary)))
    (is (= :not-performed (:qualification summary)))
    (doseq [bad [(result [] 0 :pass) (result [(first @actual)] 0 :pass)
                 (result @actual 1 :fail) (result @actual 0 :incomplete)]]
      (is (= :blocked (get-in bad [:execution-summary :narrow-status])))
      (is (= 1 (run/dispatch-exit-code "dispatch-narrow" bad))))
    (let [strict (bind (-> narrow-request (dissoc :selected-job-ids)
                           (assoc :artifact-path "target/claim.js")))
          m (manifest strict)
          evaluated (assoc (run/evaluate-attempt! strict root {:manifest m :receipts []
                                                               :exit-markers {} :control-markers {}})
                           :shard-overall :incomplete)
          summary (run/execution-summary strict evaluated)]
      (is (= 21 (count (:original-controls summary))))
      (is (= :blocked (:strict-status summary) (:narrow-status summary)))
      (is (= :unavailable (get-in evaluated [:gate-report :gates browser :status])))
      (is (= unavailable (get-in summary [:observer-blockers :chromium])))
      (is (contains? (:job-blockers summary) :claim-job/browser-matrix))
      (is (contains? (:job-blockers summary) :claim-job/browser-framework))
      (is (contains? (:control-blockers summary) browser)))))

(deftest actual-startup-pair-matches-only-current-correlated-controls
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "claim.js")
           _ (spit path "/* opaque JVM startup fixture, not compiler output */")
           artifact-receipt (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
           r (run/bind-run! (selection/freeze! (assoc request :selected-job-ids #{:claim-job/startup}
                                                    :artifact-path "target/claim.js"
                                                    :observers {:jvm {:status :available}}))
                            run-id revision (run/environment) artifact-receipt)
           m (manifest r) j (first (:jobs m)) job (:id j)
           actual (atom [])
           result (with-redefs [controls/emit! (fn [& args]
                                                (swap! actual conj (apply controls/observation
                                                                          {:binding (:binding r) :job-id :claim-job/startup} args)))]
                    (qualification/qualify! path))
           [accepted refused] @actual
           positive :claim-control/current-installation negative :claim-control/wrong-initializer
           corr (fn [exit] (run/correlate! r root m [(receipt m j exit)] {job [(marker r j exit)]}))
           evaluate (fn [rows exit]
                      (run/evaluate-attempt! r root {:manifest m :receipts [(receipt m j exit)]
                                                     :exit-markers {job [(marker r j exit)]}
                                                     :control-markers {job rows}}))
           status (fn [e id] (get-in e [:gate-report :gates id :status]))
           mutate (fn [f] (mapv #(update % :facts f) @actual))
           pass (evaluate @actual 0)
           summary (run/execution-summary r (assoc pass :shard-overall :pass))]
       (is (= :passed (:selected-http-startup result)))
       (is (= 2 (count @actual)))
       (is (= [positive negative] (mapv :control-id @actual)))
       (is (= (:facts accepted) (:facts refused)))
       (is (= (:artifact result) (get-in accepted [:facts :receipt :artifact])))
       (is (= :passed (status pass positive) (status pass negative)))
       (is (= :tested (get-in pass [:gate-report :gates positive :evidence-class])))
       (is (= 21 (count (get-in pass [:gate-report :required-gates]))))
       (is (= 19 (count (:unselected-controls summary))))
       (is (= :passed (:narrow-status summary)))
       (is (= :blocked (:strict-status summary)))
       (is (= :none (:authority summary)))
       (is (= :not-issued (:certificate summary)))
       (is (= :incomplete (status (evaluate [] 0) positive)))
       (is (= :incomplete (status (evaluate [accepted] 0) negative)))
       (is (= :failed (status (evaluate @actual 1) positive)))
       (is (= :failed (status (evaluate @actual 1) negative)))
       (doseq [f [#(update % :events pop)
                  #(assoc-in % [:events 0 :source-fingerprint] "stale")
                  #(assoc-in % [:events 1 :actual-source-id] "crossed")
                  #(assoc-in % [:events 1 :listener-drained?] false)
                  #(assoc-in % [:events 2 :probe :http-get] 200)
                  #(assoc-in % [:events 3 :source-id] "other")
                  #(assoc-in % [:events 3 :http-statuses] [200 403 200])
                  #(assoc-in % [:events 3 :assets "/claim-assets/runtime.js" :digest] (apply str (repeat 64 "0")))
                  #(assoc-in % [:events 3 :assets "/claim-assets/htmx.js" :digest] (apply str (repeat 64 "0")))
                  #(update-in % [:events 3 :assets "/claim-assets/sse.js" :size] inc)
                  #(update-in % [:events 3 :assets] dissoc "/claim-assets/sse.js")
                  #(assoc-in % [:events 3 :assets "/claim-assets/extra.js"] (get-in % [:receipt :artifact]))
                  #(update-in % [:receipt :artifact :size] inc)
                  #(let [other (update (get-in % [:receipt :artifact]) :size inc)]
                     (-> % (assoc-in [:receipt :artifact] other)
                         (assoc-in [:events 0 :candidate-artifact] other)
                         (assoc-in [:events 1 :candidate-artifact] other)
                         (assoc-in [:events 2 :candidate-artifact] other)
                         (assoc-in [:events 3 :assets "/claim-assets/runtime.js"] other)))
                  #(assoc-in % [:receipt :stamp] {})
                  #(assoc-in % [:counts :fail] 1)]]
         (let [e (evaluate (mutate f) 0)]
           (is (= :failed (status e positive) (status e negative)))))
       (let [e (evaluate [accepted (update-in refused [:facts :counts :pass] inc)] 0)]
         (is (= :failed (status e positive) (status e negative))))
       (is (= :failed (status (evaluate [accepted (assoc refused :boundary :boundary/http-admission)] 0) negative)))
       (doseq [rows [[(assoc-in accepted [:binding :run-id] "stale") refused]
                     [accepted (assoc refused :job-id :claim-job/subject-admission)]
                     [accepted accepted refused]]]
         (is (thrown? clojure.lang.ExceptionInfo (controls/evaluate! r (corr 0) {job rows}))))))))

(deftest actual-construction-pair-requires-original-inventory-and-refusal
  (let [r (run/bind-run! (selection/freeze! (assoc request :selected-job-ids #{:claim-job/requirements}))
                         run-id revision (run/environment))
        m (manifest r) j (first (:jobs m)) job (:id j)
        actual (atom [])
        _ (with-redefs [controls/emit! (fn [& args]
                                        (swap! actual conj (apply controls/observation
                                                                  {:binding (:binding r) :job-id :claim-job/requirements} args)))]
            (requirements-test/observe-original-construction-and-missing-operation-refusal))
        [accepted refused] @actual
        positive :claim-control/original-assembly negative :claim-control/missing-operation
        corr (fn [exit] (run/correlate! r root m [(receipt m j exit)] {job [(marker r j exit)]}))
        eval! (fn [rows exit] (report/report! r (corr exit) {job rows}))
        status (fn [e id] (get-in e [:gates id :status]))
        mutate (fn [f] (mapv #(update % :facts f) @actual))
        pass (eval! @actual 0)]
    (is (= [positive negative] (mapv :control-id @actual)))
    (is (= (:facts accepted) (:facts refused)))
    (is (= :passed (status pass positive) (status pass negative)))
    (is (= :tested (get-in pass [:gates positive :evidence-class])))
    (is (= 21 (count (:required-gates pass))))
    (is (= :blocked (:status pass)))
    (is (= :none (:release-authority pass)))
    (is (= :incomplete (status (eval! [] 0) positive)))
    (is (= :incomplete (status (eval! [accepted] 0) negative)))
    (is (= :failed (status (eval! @actual 1) positive) (status (eval! @actual 1) negative)))
    (doseq [f [#(assoc % :executor-calls 1)
               #(update-in % [:accepted :requirements] dissoc :claim/alternatives)
               #(assoc-in % [:accepted :source-fingerprint] "stale")
               #(assoc-in % [:accepted :dispositions :claim/route] :mismatch)
               #(assoc-in % [:accepted :dispositions :claim/reader] :matched-prepared)
               #(assoc-in % [:refused :reason] :other)
               #(assoc-in % [:refused :requirements-report :prepared-assembly] :invalid-or-unavailable)
               #(update-in % [:refused :requirements-report :missing] disj :claim/operation)
               #(update-in % [:refused :requirements-report :requirements] dissoc :claim/operation)]]
      (let [e (eval! (mutate f) 0)]
        (is (= :failed (status e positive) (status e negative)))))
    (let [e (eval! [accepted (assoc-in refused [:facts :executor-calls] 1)] 0)]
      (is (= :failed (status e positive) (status e negative))))
    (is (= :failed (status (eval! [accepted (assoc refused :boundary :boundary/http-admission)] 0) negative)))
    (doseq [rows [[(assoc-in accepted [:binding :run-id] "stale") refused]
                  [accepted (assoc refused :job-id :claim-job/startup)]
                  [accepted accepted refused]]]
      (is (thrown? clojure.lang.ExceptionInfo (eval! rows 0))))))

(deftest collected-controls-and-gates-share-one-source-evaluation
  (let [r (run/bind-run! (selection/freeze! (assoc request :selected-job-ids #{:claim-job/requirements}))
                         run-id revision (run/environment))
        m (manifest r) j (first (:jobs m)) job (:id j)
        actual (atom [])
        _ (with-redefs [controls/emit! (fn [& args]
                                        (swap! actual conj (apply controls/observation
                                                                  {:binding (:binding r) :job-id :claim-job/requirements} args)))]
            (requirements-test/observe-original-construction-and-missing-operation-refusal))
        evaluate controls/evaluate!
        calls (atom 0)
        base {:manifest m :receipts [(receipt m j 0)] :exit-markers {job [(marker r j 0)]}}
        check! (fn [records]
                 (reset! calls 0)
                 (let [result (with-redefs [controls/evaluate! (fn [& args]
                                                               (swap! calls inc)
                                                               (apply evaluate args))]
                                (run/evaluate-attempt! r root (assoc base :control-markers {job records})))]
                   (is (= 1 @calls))
                   (is (= (:control-evaluation result) (evaluate r result {job records})))
                   (is (= (:gate-report result) (report/report! r result {job records})))
                   result))
        positive (check! @actual)
        negative (check! (mapv #(assoc-in % [:facts :executor-calls] 1) @actual))]
    (doseq [id [:claim-control/original-assembly :claim-control/missing-operation]]
      (is (= :observed-match (get-in positive [:control-evaluation :controls id :status])))
      (is (= :passed (get-in positive [:gate-report :gates id :status])))
      (is (= :contradicted (get-in negative [:control-evaluation :controls id :status])))
      (is (= :failed (get-in negative [:gate-report :gates id :status]))))
    (is (= :none (get-in positive [:gate-report :release-authority])))
    (is (= :duplicate-control-observation
           (reason #(run/evaluate-attempt! r root (assoc base :control-markers {job [(first @actual) (first @actual)]})))))))

(deftest artifact-run-pins-real-bytes-before-and-after-worker
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           path (fixture/child-path dir "claim.js")
           other (fixture/child-path dir "other.js")
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (= 0 (:exit r)) (:err r))))
           job-id :claim-job/startup
           original (jobs/jobs)
           selected (assoc request :selected-job-ids #{job-id} :artifact-path "claim.js")
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))]
       (git! "init" "-q")
       (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\nran\n")
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (let [restore! (fn [] (spit path "/* original */") (build/record-generated-artifact! browser path))
             first-receipt (restore!)
             _ (spit other "/* alternative */")
             second-receipt (build/record-generated-artifact! browser other)
             replace! (fn [] (io/copy (io/file other) (io/file path))
                        (io/copy (io/file (build/receipt-path other)) (io/file (build/receipt-path path))))
             commands (atom ["sh" "-c" "touch ran"])]
         (with-redefs [jobs/jobs (fn [] (mapv #(if (= job-id (:id %)) (assoc % :command @commands) %) original))]
           (let [plan (selection/freeze! selected)
                 r (run/bind-checkout! plan run-id root)
                 job (first (:jobs (run/shard-config! r root)))
                 input (edn/read-string (peek (:command job)))
                 execute #(run/execute-job! input root (:id job))]
             (is (= {:path "claim.js" :receipt first-receipt} (get-in r [:binding :artifact-binding])))
             (is (= :invalid-or-missing-artifact-binding
                    (reason #(run/bind-run! plan run-id (run/revision! root) (run/environment)))))
             (is (= :invalid-or-missing-artifact-binding
                    (reason #(run/bind-run! plan run-id (run/revision! root) (run/environment) (assoc first-receipt :stamp {})))))
             (is (= (marker r job 0) (execute)))
             (is (.isFile (io/file root "ran")))
             (.delete (io/file root "ran"))
             (replace!)
             (is (= :worker-artifact-mismatch (reason execute)))
             (is (not (.exists (io/file root "ran"))))
             (let [rebound (run/bind-checkout! plan run-id root)]
               (is (= second-receipt (get-in rebound [:binding :artifact-binding :receipt])))
               (is (not= (get-in r [:binding :run-fingerprint]) (get-in rebound [:binding :run-fingerprint])))
               (is (= :wrong-manifest (reason #(run/correlate! rebound root (manifest r) [] {})))))
             (restore!)
             (.delete (io/file (build/receipt-path path)))
             (is (= :unsafe-or-missing-artifact (reason execute)))
             (restore!)
             (spit path "changed without receipt")
             (is (thrown? clojure.lang.ExceptionInfo (execute)))
             (is (not (.exists (io/file root "ran"))))
             (restore!))
           ;; A child that changes both bytes and a valid receipt cannot emit
           ;; a matching exit marker, even when it exits successfully.
           (reset! commands ["sh" "-c" "cp other.js claim.js; cp other.js.gesso-artifact.edn claim.js.gesso-artifact.edn; touch ran"])
           (let [r (run/bind-checkout! (selection/freeze! selected) run-id root)
                 job (first (:jobs (run/shard-config! r root)))]
             (is (= :worker-artifact-mismatch
                    (reason #(run/execute-job! (edn/read-string (peek (:command job))) root (:id job)))))
             (is (.isFile (io/file root "ran"))))))))))

(deftest supporting-job-cannot-disappear-behind-matching-control-inventory
  ;; Substitute matched control evaluations to isolate the aggregate gate.
  ;; These are not actual browser observations; correlate fixture receipts
  ;; through the real manifest and wrapper-marker validator.
  (let [support :claim-job/browser-framework
        all jobs/required-job-ids
        available (zipmap jobs/required-lanes (repeat {:status :available}))
        artifact (fixture-artifact-receipt)
        evaluate (fn [ids observers mode]
                   (let [r (run/bind-run! (selection/freeze! {:profile-id profile/profile-id
                                                            :selected-job-ids ids :observers observers
                                                            :artifact-path "target/claim.js"})
                                          run-id revision (run/environment) artifact)
                         m (manifest r)
                         selected (:jobs m)
                         support? #(= support (get-in % [:unit :profile-job-id]))
                         exit #(if (and (support? %) (= mode :failed)) 1 0)
                         received (remove #(and (support? %) (= mode :missing)) selected)
                         marked (remove #(and (support? %) (= mode :unmarked)) received)
                         corr (run/correlate! r root m (mapv #(receipt m % (exit %)) received)
                                              (into {} (map (fn [j] [(:id j) [(marker r j (exit j))]])) marked))
                         evaluation (controls/evaluate! r corr {})
                         matching (update evaluation :controls
                                          (fn [rows] (into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) rows)))
                         report (with-redefs [controls/evaluate! (constantly matching)]
                                  (report/report! r corr {}))
                         summary (run/execution-summary r (assoc corr :gate-report report :shard-overall :pass))]
                     [report summary]))
        [positive summary] (evaluate all available :passed)]
    (is (= 21 (get-in positive [:counts :passed])))
    (is (= 11 (get-in positive [:job-counts :passed])))
    (is (= all (:required-job-ids positive) (set (keys (:job-gates positive)))))
    (is (= :selected-checks-passed-only (:status positive)))
    (is (= :passed (:strict-status summary)))
    (is (= :none (:release-authority positive)))
    (is (= #{} (get-in positive [:job-gates support :controls])))
    (is (= #{:claim-control/wrong-target} (get-in positive [:job-gates support :supporting-controls])))
    (doseq [[ids observers mode expected]
            [[(disj all support) available :passed :skipped]
             [all available :missing :missing]
             [all available :unmarked :incomplete]
             [all available :failed :failed]
             [all (assoc available :chromium {:status :unavailable :reason "Fixture"}) :passed :unavailable]]]
      (let [[r s] (evaluate ids observers mode)]
        (is (= 21 (get-in r [:counts :passed])))
        (is (empty? (:blockers r)))
        (is (= expected (get-in r [:job-blockers support])))
        (is (= expected (get-in s [:required-job-blockers support])))
        (is (= :blocked (:status r) (:strict-status s)))))))

(deftest collect-refuses-inconsistent-or-changing-whole-run-report
  (fixture/with-temp-dir
   (fn [dir]
     (let [r (bound) m (manifest r) [a b] (:jobs m)
           ar (receipt m a 0) br (receipt m b 0)
           report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                   :overall :pass :unpublished [] :jobs [ar br]}
           result-file #(io/file dir "results" (str (:id %) ".edn"))
           write! (fn [job receipt exit]
                    (spit (result-file job) (pr-str receipt))
                    (spit (io/file dir (:log receipt))
                          (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r job exit)) "\n")))
           reports (atom [])
           collect (fn [& snapshots]
                     (reset! reports (vec snapshots))
                     (with-redefs [run/revision! (constantly revision)
                                   shell/sh (fn [& _]
                                             (let [row (first @reports)]
                                               (swap! reports #(if (next %) (subvec % 1) %))
                                               {:exit (if (= :pass (:overall row)) 0 1)
                                                :out (pr-str row) :err ""}))]
                       (run/collect! r root dir)))]
       (.mkdir (io/file dir "results"))
       (.mkdir (io/file dir "logs"))
       (spit (io/file dir "jobs.edn") (pr-str m))
       (write! a ar 0)
       (write! b br 0)
       (is (= :pass (:shard-overall (collect report report))))
       (doseq [[expected wrong]
               [[:wrong-report (dissoc report :unpublished)]
                [:wrong-report (assoc report :jobs (list ar br))]
                [:report-receipt-mismatch (update report :jobs conj ar)]
                [:report-receipt-mismatch (assoc-in report [:jobs 1 :runtime] :foreign)]
                [:report-receipt-mismatch (assoc-in report [:jobs 1 :exit-code] 1)]
                [:inconsistent-successful-report (assoc report :unpublished [(:id b)])]]]
         (is (= expected (reason #(collect wrong)))))
       (let [failed (receipt m b 1)]
         (write! b failed 1)
         (is (= :inconsistent-successful-report
                (reason #(collect (assoc report :jobs [ar failed])))))
         (let [stopped (assoc report :overall :fail :jobs [ar failed])]
           (is (= :blocked (get-in (collect stopped) [:execution-summary :strict-status])))))
       (.delete (result-file b))
       (let [pending {:id (:id b) :runtime (:runtime b) :status :ready}
             partial (assoc report :jobs [ar pending] :overall :incomplete)]
         (is (= :missing-receipt (get-in (collect partial) [:jobs (:id b) :status])))
         (is (= :inconsistent-successful-report (reason #(collect (assoc partial :overall :pass)))))
         (is (= :report-receipt-mismatch (reason #(collect (assoc-in partial [:jobs 1 :runtime] :foreign)))))
         (is (= :report-changed-during-collection (reason #(collect partial report)))))
       (write! b br 0)
       (is (= :report-changed-during-collection
              (reason #(collect report (assoc report :overall :incomplete :unpublished [(:id b)])))))))))

(deftest dispatch-and-collect-recheck-real-checkouts-at-supervisor-boundaries
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str (io/file dir "origin"))
           workspace (str (io/file dir "worker"))
           shell! shell/sh
           git! (fn [cwd & args]
                  (let [r (apply shell! (concat ["git"] args [:dir cwd]))]
                    (is (zero? (:exit r)) (:err r))))
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))
           write-artifact! (fn [cwd text]
                             (let [path (str (io/file cwd "claim.js"))]
                               (spit path text)
                               (build/record-generated-artifact! browser path)))
           restore! (fn []
                      (doseq [cwd [root workspace]]
                        (spit (io/file cwd "tracked") "original")
                        (write-artifact! cwd "/* original */")))]
       (.mkdir (io/file root))
       (git! root "init" "-q")
       (spit (io/file root "tracked") "original")
       (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n")
       (git! root "add" ".")
       (git! root "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (git! (str dir) "clone" "-q" root workspace)
       (restore!)
       (let [r (run/bind-checkout! (selection/freeze! (assoc request :selected-job-ids #{:claim-job/startup}
                                                            :artifact-path "claim.js")) run-id root)
             inventory (#'run/expected-inventory r root)
             m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
             job (first (:jobs m)) receipt (receipt m job 0)
             report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                     :overall :pass :unpublished [] :jobs [receipt]}
             calls (atom []) mode (atom :stable)
             process (fn [_ [program action & _]]
                       (swap! calls conj [program action])
                       (case action
                         "enumerate" (when (= :enumerate-dirty @mode)
                                       (spit (io/file workspace "tracked") "dirty"))
                         "worker" (when (= :worker-artifact @mode)
                                    (write-artifact! workspace "/* replacement */"))
                         nil))
             run-shell (fn [& args]
                         (if (= ["shard" "report"] (vec (take 2 args)))
                           (do (swap! calls conj ["shard" "report"])
                               (when (= 2 (count (filter #{["shard" "report"]} @calls)))
                                 (case @mode
                                   :collect-origin (spit (io/file root "tracked") "dirty")
                                   :collect-worker (write-artifact! workspace "/* replacement */")
                                   nil))
                               {:exit 0 :out (pr-str report) :err ""})
                           (apply shell! args)))
             prepare! (fn [basket]
                        (.mkdir (io/file basket))
                        (.mkdir (io/file basket "results"))
                        (.mkdir (io/file basket "logs"))
                        (spit (io/file basket "jobs.edn") (pr-str m))
                        (spit (io/file basket "results" (str (:id job) ".edn")) (pr-str receipt))
                        (spit (io/file basket (:log receipt))
                              (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r job 0)) "\n")))
             dispatch (fn [scenario]
                        (restore!) (reset! calls []) (reset! mode scenario)
                        (let [basket (str (io/file dir (name scenario)))]
                          (with-redefs [shell/sh run-shell
                                        run/process! (fn [cwd argv]
                                                       (process cwd argv)
                                                       (when (= "enumerate" (second argv)) (prepare! basket)))]
                            (run/dispatch! r root workspace basket))))]
         (let [result (dispatch :stable)]
           (is (= :pass (:shard-overall result)))
           (is (= result (run/evaluate-collected-attempt! r root (:attempt-input result))))
           (is (= {:origin :rechecked :workspace :rechecked
                   :worker-termination :trusted-stopped-run-premise} (:collection-boundary result))))
         (is (= :unclean-or-foreign-checkout (reason #(dispatch :enumerate-dirty))))
         (is (not-any? #{["shard" "worker"]} @calls))
         (is (= :worker-artifact-mismatch (reason #(dispatch :worker-artifact))))
         (is (not-any? #{["shard" "report"]} @calls))
         (is (= :unclean-or-foreign-checkout (reason #(dispatch :collect-origin))))
         (is (= :worker-artifact-mismatch (reason #(dispatch :collect-worker))))
         ;; Standalone inspection verifies the origin, not a worker checkout
         ;; it was never given. A changed origin refuses even stable receipts.
         (restore!) (reset! mode :stable) (reset! calls [])
         (with-redefs [shell/sh run-shell]
           (let [basket (str (io/file dir "stable"))]
             (is (= :not-observed (get-in (run/collect! r root basket) [:collection-boundary :workspace])))
             (write-artifact! root "/* replacement */")
             (is (= :worker-artifact-mismatch (reason #(run/collect! r root basket)))))))))))

(deftest collect-rechecks-raw-evidence-even-when-supervisor-report-is-stable
  (fixture/with-temp-dir
   (fn [dir]
     (let [r (bound) m (manifest r) [a b] (:jobs m)
           ar (receipt m a 0) br (receipt m b 0)
           report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                   :overall :pass :unpublished [] :jobs [ar br]}
           result-file #(io/file dir "results" (str (:id %) ".edn"))
           log-file #(io/file dir (str "logs/" (:id %) ".log"))
           write! (fn [job receipt]
                    (spit (result-file job) (pr-str receipt))
                    (spit (log-file job) (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r job 0)) "\n")))
           collect (fn [change!]
                     (let [calls (atom 0)]
                       (with-redefs [run/revision! (constantly revision)
                                     shell/sh (fn [& _]
                                                (when (= 2 (swap! calls inc)) (change!))
                                                {:exit 0 :out (pr-str report) :err ""})]
                         (run/collect! r root dir))))]
       (.mkdir (io/file dir "results"))
       (.mkdir (io/file dir "logs"))
       (spit (io/file dir "jobs.edn") (pr-str m))
       (doseq [[expected change!]
               [[:receipts-changed-during-collection #(spit (result-file a) (pr-str (assoc ar :duration-ms 1)))]
                [:receipts-changed-during-collection #(.delete (result-file b))]
                [:observations-changed-during-collection #(spit (log-file a) "lost observation\n")]
                [:observations-changed-during-collection #(spit (log-file b) (str controls/marker-prefix "{}\n") :append true)]
                [:observations-changed-during-collection #(spit (log-file b) "GESSO-ASSURANCE-OPERATIONAL {}\n" :append true)]]]
         (write! a ar) (write! b br)
         (is (= expected (reason #(collect change!)))))
       (write! a ar) (write! b br)
       ;; Ordinary log chatter is not an application evidence marker.
       (let [result (collect #(spit (log-file b) "ordinary log message\n" :append true))]
         (is (= :pass (:shard-overall result)))
         (is (= :exits-correlated (:status result)))
         (is (= :none (:authority result))))))))

(deftest inventory-wire-digest-independent-of-diagnostic-print-settings
  (let [digest #'run/inventory-sha256
        original {:project-root "/checkout/gesso"
                  :runtimes {:jvm {:command ["clojure"]}}
                  :jobs [{:id "a" :command ["clojure" "-M:test"]
                          :unit {:controls #{:claim/a :claim/b}}}]}
        changed (assoc-in original [:jobs 0 :command 1] "-M:other")
        expected (digest original)
        different (digest changed)]
    (is (not= expected different))
    (doseq [settings [{#'*print-length* 0}
                      {#'*print-level* 1}
                      {#'*print-readably* false}
                      {#'*print-dup* true}
                      {#'*print-meta* true}
                      {#'*print-namespace-maps* false}]]
      (with-bindings settings
        (is (= expected (digest original)))
        (is (= different (digest changed)))
        (is (not= (digest original) (digest changed)))))
    ;; Isolate correlation from expensive upstream run derivation.
    (with-redefs-fn {#'run/require-run! identity
                     #'run/expected-inventory (fn [_ _] original)}
      (fn []
        (let [manifest (assoc original :format :shard/jobs :version 1
                              :inventory-sha256 expected)
              truncated (assoc manifest :inventory-sha256
                               (.formatHex (java.util.HexFormat/of)
                                           (.digest (java.security.MessageDigest/getInstance "SHA-256")
                                                    (.getBytes "{...}\n" java.nio.charset.StandardCharsets/UTF_8))))]
          (is (= :incomplete-execution (:status (run/correlate! {} root manifest [] {}))))
          (binding [*print-length* 0]
            (is (= :incomplete-execution (:status (run/correlate! {} root manifest [] {}))))
            (is (= :wrong-manifest (reason #(run/correlate! {} root truncated [] {}))))))))))

(deftest execution-wire-preserves-requests-and-child-context
  ;; Isolate upstream derivation while exercising the real command encoder,
  ;; CLI config output and child process environment transport.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           id :claim-job/requirements
           shard-id "claim-job-requirements"
           context-file (io/file root "context.edn")
           job {:id id :command ["sh" "-c" (str "printf '%s' \"$" controls/context-variable "\" > context.edn")]}
           plan {:request request :selection {:jobs [job]}}
           binding {:run-id run-id :run-fingerprint "fixture-fingerprint"
                    :revision revision :environment {:java-runtime "fixture runtime"}}
           r {:plan plan :binding binding}
           input {:request request :binding binding :job-id id}
           context {:binding binding :job-id id}
           config {:version 1 :jobs [{:id shard-id :unit {:profile-job-id id}}]}]
       (with-redefs-fn {#'run/require-run! identity
                        #'run/verify-observation! (fn [& _] nil)
                        #'run/read-file! (constantly r)
                        #'selection/shard-config! (fn [& _] config)
                        #'selection/freeze! (constantly plan)
                        #'run/bind-run! (constantly r)}
         (fn []
           (let [expected (run/shard-config! r root)]
             (doseq [settings [{#'*print-length* 0}
                               {#'*print-level* 1}
                               {#'*print-readably* false}
                               {#'*print-dup* true}
                               {#'*print-meta* true}
                               {#'*print-namespace-maps* false}]]
               (let [observed (with-bindings settings (run/shard-config! r root))
                     payload (peek (:command (first (:jobs observed))))
                     cli (with-bindings settings (with-out-str (run/-main "config" "unused.edn")))
                     result (with-bindings settings (run/execute-job! input root shard-id))]
                 (is (= expected observed))
                 (is (= input (try (edn/read-string payload) (catch Exception _ ::invalid-edn))))
                 (is (= expected (try (edn/read-string cli) (catch Exception _ ::invalid-edn))))
                 (is (= 0 (:exit-code result)))
                 (is (= context (try (edn/read-string (slurp context-file))
                                     (catch Exception _ ::invalid-edn)))))))))))))

(deftest checkout-binding-refuses-hidden-inputs-and-stale-rebuilds
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [{:keys [exit out err]} (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? exit) err)
                    out))
           inputs {"deps.edn" ["{:deps {org.clojure/clojure {:mvn/version \"1.12.5\"}}}\n"
                               "{:deps {org.clojure/clojure {:mvn/version \"1.12.4\"}}}\n"]
                   "src/fixture.clj" ["(ns fixture)\n(def value 1)\n"
                                      "(ns fixture)\n(def value 2)\n"]}]
       (git! "init" "-q")
       (.mkdirs (io/file root "src"))
       (doseq [[path [original _]] inputs] (spit (io/file root path) original))
       (git! "add" ".")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Original")
       (let [plan (selection/freeze! request)
             old (run/bind-checkout! plan run-id root)
             binding (:binding old)
             manifest! (fn [bound]
                         (let [inv (#'run/expected-inventory bound root)]
                           (assoc inv :format :shard/jobs :version 1
                                  :inventory-sha256 (#'run/inventory-sha256 inv))))
             inventory (manifest! old)
             receipts (mapv #(receipt inventory % 0) (:jobs inventory))
             markers (into {} (map (fn [job] [(:id job) [(marker old job 0)]]) (:jobs inventory)))
             observe! #(#'run/verify-observation! binding root)]
         (is (= :exits-correlated (:status (run/correlate! old root inventory receipts markers))))
         (is (= (:revision binding) (:revision (observe!))))
         (doseq [[path [original changed]] inputs
                 flag ["assume-unchanged" "skip-worktree"]]
           (git! "update-index" (str "--" flag) path)
           (try
             (is (= :unchecked-tracked-inputs (reason observe!)))
             (spit (io/file root path) changed)
             (is (= "" (git! "status" "--porcelain=v1")))
             (let [error (fixture/error-data observe!)]
               (is (= :unchecked-tracked-inputs (:reason error)))
               (is (= [path] (mapv #(subs % 2) (:entries error)))))
             (is (= :unchecked-tracked-inputs
                    (reason #(run/bind-checkout! plan run-id root))))
             (finally
               (spit (io/file root path) original)
               (git! "update-index" (str "--no-" flag) path))))
         (is (= (:revision binding) (:revision (observe!))))
         (doseq [[path [_ changed]] inputs]
           (spit (io/file root path) changed)
           (git! "add" path)
           (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" (str "Rebuild " path))
           (is (= :worker-observation-mismatch (reason observe!)))
           (let [fresh (run/bind-checkout! plan run-id root)
                 fresh-inventory (manifest! fresh)
                 fresh-receipts (mapv #(receipt fresh-inventory % 0) (:jobs fresh-inventory))
                 fresh-markers (into {} (map (fn [job] [(:id job) [(marker fresh job 0)]]) (:jobs fresh-inventory)))]
             (is (not= (:run-fingerprint binding) (get-in fresh [:binding :run-fingerprint])))
             (is (= (:source-fingerprint binding) (get-in fresh [:binding :source-fingerprint])))
             (is (= :wrong-manifest (reason #(run/correlate! fresh root inventory receipts markers))))
             (is (= :stale-or-invalid-observation
                    (reason #(run/correlate! fresh root fresh-inventory fresh-receipts markers))))
             (is (= :exits-correlated (:status (run/correlate! fresh root fresh-inventory fresh-receipts fresh-markers)))))))))))
