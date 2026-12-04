(ns gesso.assurance.operational-execution-plan-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.live.application-preflight.fixture :as fixture]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-retry :as retry]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-recovery-inventory :as recovery-inventory]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-job-observation :as observation]))

(def claim-id :claim-job/requirements)
(def orders :operational-job/claim-orders)
(def acquisition :operational-job/claim-acquisition)
(def reservation :operational-job/reservation-installed)
(def portable :operational-job/portable-rules)
(def browser :operational-job/claim-browser)
(def recovery :operational-job/claim-recovery)
(def isolation :operational-job/writer-isolation-lifecycle)
(def request {:profile-id profile/profile-id :selected-job-ids #{claim-id}})
(def root "/checkout/gesso")
(def revision (apply str (repeat 40 "a")))
(def run-id "00000000-0000-0000-0000-000000000001")

(defn- bind! [plan]
  (run/bind-run! plan run-id revision (run/environment)))

(defn- synthetic-origin [r]
  (let [binding (:binding r)]
    (recovery-inventory/required-origin
     binding (into {} (map (fn [role] [role (recovery-inventory/store-reference binding role (str (random-uuid)))]))
                   (keys recovery-inventory/required-store-observations)))))

(defn- synthetic-build-report [r id reports]
  (let [lane (if (= browser id) :browser :node)
        sha (apply str (repeat 64 "a"))
        file {:size 1 :sha256 sha}
        directory {:files 1 :sha256 sha}
        executable {:path "/fixture/tool" :bytes file}
        snapshot {:lane lane :declared-aliases (:declared-aliases (inputs/required-report lane))
                  :source {:configuration (mapv #(vector % file) ["deps.edn" "bb.edn" "build.clj"])
                           :classpath (mapv #(vector [:checkout %] [:directory directory]) ["src" "test" "resources"])}
                  :toolchain {:java-version "25.0.2" :java-vendor "Fixture" :java executable
                              :runtime-image file :jvm-library file :jvm-arguments-sha256 sha
                              :clojure "1.12.5" :clojurescript "1.12.145"
                              (if (= lane :browser) :browser-launcher :node) (assoc executable :version "Fixture")}}
        claim {:algorithm :sha-256 :digest sha :size 1}
        reservation (assoc claim :size 2 :digest (apply str (repeat 64 "b")))
        artifacts (if (= lane :browser) {:claim claim :reservation reservation}
                      {:runner file :compiled-tree directory})
        report (assoc (inputs/report! snapshot snapshot artifacts artifacts)
                      :run-fingerprint (get-in r [:binding :run-fingerprint]))]
    (cond-> (assoc reports :build-inputs report)
      (= lane :browser) (assoc :assembly-receipts
                               (into {} (map (fn [[role stamp]]
                                               [role {:gesso.live.browser.build/type :gesso.live.browser.build/artifact-receipt
                                                      :gesso.live.browser.build/version 1
                                                      :stamp stamp :artifact (get artifacts role)}])) (inputs/application-stamps)))
      (= lane :browser) (assoc-in [:browser :artifact] claim)
      (= lane :browser) (assoc-in [:pending-reload :artifact] claim)
      (= lane :browser) (assoc-in [:unresolved-reload :artifact] claim)
      (= lane :browser) (assoc-in [:reservation-browser :artifact] reservation))))

(defn- synthetic-reports [r id]
  (let [reports (get-in (jobs/describe!) [:jobs id :reports])]
    (cond
      (= recovery id) (assoc-in reports [:recovery :origin] (synthetic-origin r))
      (contains? #{browser portable} id) (synthetic-build-report r id reports)
      :else reports)))

(defn synthetic-framework-marker [r]
  (let [runtime {:algorithm :sha-256 :size 1 :digest (apply str (repeat 64 "c"))}
        responses (into {} (map (fn [[path artifact]] [path {:status 200 :artifact artifact}]))
                         (assoc (inputs/framework-webjar-assets) "/assets/gesso-live.js" runtime))]
    (observation/observation {:binding (:binding r) :job-id inputs/framework-job-id}
      inputs/framework-job-id {:framework-browser (inputs/framework-report runtime responses
                                                   {:type :summary :test (count inputs/required-framework-scenarios) :pass 22 :fail 0 :error 0}
                                                   (zipmap [:began :ended] (repeat (vec (sort inputs/required-framework-scenarios)))))})))

(defn- manifest [r]
  (let [inventory (-> (run/shard-config! r root) (dissoc :version)
                      (update :jobs #(vec (sort-by :id %))))]
    (assoc inventory :format :shard/jobs :version 1
           :inventory-sha256 (#'run/inventory-sha256 inventory))))

(defn- receipt [m job exit]
  {:format :shard/job-result :version 1 :id (:id job) :runtime (:runtime job)
   :inventory-sha256 (:inventory-sha256 m) :status (if (zero? exit) :passed :failed)
   :exit-code exit :log (str "logs/" (:id job) ".log")})

(defn- marker [r job exit]
  {:format :gesso.assurance/job-exit :version 1 :binding (:binding r)
   :job-id (get-in job [:unit :profile-job-id]) :shard-job-id (:id job) :exit-code exit})

(deftest separate-denominators-and-frozen-dispatch
  (let [claim (selection/freeze! request)
        full (selection/freeze! (assoc request :selected-operational-job-ids jobs/required-job-ids))
        small (selection/freeze! (assoc request :selected-operational-job-ids #{orders}))
        omitted (selection/freeze! (assoc request :selected-operational-job-ids #{}))]
    (is (= claim-jobs/required-job-ids (get-in claim [:selection :required-job-ids])))
    (doseq [p [full small omitted]]
      (is (= p (selection/require-current! (edn/read-string (pr-str p)))))
      (is (= (dissoc (:selection p) :jobs :operational-supplement) (dissoc (:selection claim) :jobs)))
      (is (= (jobs/describe!) (get-in p [:selection :operational-supplement :original])))
      (is (not= (:plan-fingerprint claim) (:plan-fingerprint p))))
    (is (= #{acquisition reservation portable browser recovery isolation} (get-in small [:selection :operational-supplement :missing-job-ids])))
    (is (= jobs/required-job-ids (get-in omitted [:selection :operational-supplement :missing-job-ids])))
    (is (= 8 (count (get-in full [:selection :jobs]))))
    (let [config (selection/shard-config! full root)
          units (into {} (map (juxt #(get-in % [:unit :profile-job-id]) identity)) (:jobs config))]
      (is (= #{claim-id orders acquisition reservation portable browser recovery isolation} (set (keys units))))
      (doseq [id jobs/required-job-ids]
        (let [{:keys [command namespace lane]} (get-in (jobs/describe!) [:jobs id])]
          (is (= (or command ["clojure" "-M:test" "-n" namespace]) (:command (units id))))
          (is (= lane (:runtime (units id)))))))
    (doseq [bad [nil [] #{claim-id} #{:unknown/job}]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/freeze! (assoc request :selected-operational-job-ids bad)))))
    (doseq [bad [(update-in full [:selection :jobs] pop)
                 (assoc-in full [:selection :operational-supplement :original :fingerprint] "foreign")
                 (assoc-in full [:request :selected-operational-job-ids] #{orders})]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/require-current! bad))))))

(deftest supplemental-exits-do-not-establish-observations
  (let [p (selection/freeze! (assoc request :selected-operational-job-ids #{orders}))
        r (bind! p) m (manifest r) [a b] (:jobs m)
        ar (receipt m a 0) br (receipt m b 0)
        am (marker r a 0) bm (marker r b 0)
        input {:manifest m :receipts [ar br] :exit-markers {(:id a) [am] (:id b) [bm]} :control-markers {}}
        review #(run/evaluate-attempt! r root %)
        result (review input)
        summary (run/execution-summary r (assoc result :shard-overall :pass :shard-unpublished []))
        plain (bind! (selection/freeze! request))]
    (is (= (get-in r [:binding :operational-job-fingerprint]) (:fingerprint (jobs/describe!))))
    (is (= (get-in r [:binding :job-inventory-fingerprint]) (get-in plain [:binding :job-inventory-fingerprint])))
    (is (= :exits-correlated (:status result)))
    (is (= claim-jobs/required-job-ids (get-in result [:gate-report :required-job-ids])))
    (is (= 21 (count (get-in result [:gate-report :gates]))))
    (is (= jobs/required-job-ids (get-in result [:operational-exits :required-job-ids])))
    (is (= #{acquisition reservation portable browser recovery isolation} (get-in result [:operational-exits :missing-job-ids])))
    (is (= {:correlation :correlated-exit :receipt-status :passed :observation-report :not-collected}
           (get-in result [:operational-exits :jobs orders])))
    (is (= :not-performed (get-in result [:operational-exits :qualification])))
    (is (= :none (get-in result [:operational-exits :authority])))
    (is (= :blocked (:strict-status summary) (:narrow-status summary)))
    (is (= :observation-reports-not-collected (:operational-supplement-status summary)))
    (is (= :missing-receipt (get-in (review (assoc input :receipts [ar] :exit-markers {(:id a) [am]}))
                                   [:operational-exits :jobs orders :correlation])))
    (is (= :failed (get-in (review (assoc input :receipts [ar (receipt m b 7)]
                                         :exit-markers {(:id a) [am] (:id b) [(marker r b 7)]}))
                           [:operational-exits :jobs orders :receipt-status])))
    (is (thrown? clojure.lang.ExceptionInfo (run/evaluate-attempt! plain root input)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (review (assoc-in input [:exit-markers (:id b) 0 :binding :operational-job-fingerprint] "wrong"))))
    ;; This run has a synthetic checkout. Exercise the actual retry refusal
    ;; after the current-binding check, not a failure to find /checkout/gesso.
    (with-redefs [run/bind-checkout! (constantly r)]
      (is (= :operational-supplement-retry-unsupported
             (try (retry/recover! r root [] run-id) nil
                  (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))))

(deftest supplemental-dispatch-cannot-inherit-claim-success
  ;; Isolate the success-summary guard with a hypothetical passing Claim
  ;; result. This is not physical execution or a successful release gate.
  (let [request {:profile-id profile/profile-id :artifact-path "target/claim.js"
                 :observers (zipmap claim-jobs/required-lanes (repeat {:status :available}))}
        plain (selection/freeze! request)
        plans (mapv #(selection/freeze! (assoc request :selected-operational-job-ids %))
                    [#{} #{orders} jobs/required-job-ids])
        summary (fn [plan]
                  (let [rows (get-in plan [:selection :jobs])
                        controls (set (keys (get-in plan [:selection :controls])))
                        result {:shard-overall :pass :shard-unpublished [] :status :exits-correlated
                                :jobs (into {} (map (fn [row] [(:id row) {:receipt {:status :passed}}])) rows)
                                :gate-report {:required-gates controls
                                              :gates (zipmap controls (repeat {:status :passed}))
                                              :job-blockers {} :status :selected-checks-passed-only}}]
                    (run/execution-summary {:plan plan} result)))]
    (is (= :passed (:strict-status (summary plain))))
    (doseq [plan plans]
      (let [s (summary plan)]
        (is (= :blocked (:strict-status s) (:narrow-status s)))
        (is (= :observation-reports-not-collected (:operational-supplement-status s)))
        (is (= 1 (run/dispatch-exit-code "dispatch" {:execution-summary s})))
        (is (= 1 (run/dispatch-exit-code "dispatch-narrow" {:execution-summary s})))))))

(deftest supplemental-marker-correlation
  (let [p (selection/freeze! (assoc request :selected-operational-job-ids jobs/required-job-ids))
        r (bind! p) m (manifest r)
        units (into {} (map (juxt #(get-in % [:unit :profile-job-id]) identity)) (:jobs m))
        shard-id #(get-in units [% :id])
        reports (into {} (map (fn [id] [id (synthetic-reports r id)])) jobs/required-job-ids)
        row #(observation/observation {:binding (:binding r) :job-id %} % (reports %))
        rows (into {} (map (fn [id] [(shard-id id) [(row id)]])) jobs/required-job-ids)
        input {:manifest m :receipts (mapv #(receipt m % 0) (:jobs m))
               :exit-markers (into {} (map (fn [j] [(:id j) [(marker r j 0)]])) (:jobs m))
               :control-markers {} :operational-markers rows}
        review #(run/evaluate-attempt! r root %)
        result (review input)]
    ;; Synthetic report bodies exercise correlation, not physical execution.
    (is (= jobs/required-job-ids (get-in result [:operational-observations :matched-jobs])))
    (is (= :matched (get-in result [:operational-exits :jobs orders :observation-report])))
    (is (= :selected-observations-matched (:operational-supplement-status (run/execution-summary r result))))
    (is (= :blocked (:strict-status (run/execution-summary r result))))
    (is (= :not-performed (get-in result [:operational-observations :qualification])))
    (is (= :matched-local-store-observations
           (get-in result [:operational-observations :recovery-diagnostics :origin :status])))
    (doseq [[id path value] [[browser [:build-inputs :run-fingerprint] "foreign"]
                             [browser [:build-inputs :snapshot :toolchain :java-version] "21.0.1"]
                             [browser [:browser :artifact :size] 99]
                             [browser [:build-inputs :input-sha256] "foreign"]
                             [portable [:build-inputs :snapshot :source :classpath] []]
                             [portable [:build-inputs :artifacts :runner :size] 0]
                             [portable [:build-inputs :snapshot] nil]
                             [isolation [:lifecycle :retained-retired] :matched]
                             [isolation [:lifecycle :distinct-scope-refs?] false]
                             [isolation [:lifecycle :release-authority] :issued]]]
      (is (= #{id} (get-in (review (assoc-in input (into [:operational-markers (shard-id id) 0 :reports] path) value))
                            [:operational-observations :mismatched-jobs]))))
    (let [path [(shard-id recovery) 0 :reports :recovery :origin]
          origin (get-in rows path)
          other (run/bind-run! p "00000000-0000-0000-0000-000000000002" revision (run/environment))]
      (doseq [[changed diagnostic value]
              [[(synthetic-origin other) :run-matches? false]
               [(assoc-in origin [:stores :restart-reopened] (get-in origin [:stores :restart-copy]))
                :mismatched-store-roles #{:restart-reopened}]
               [(assoc-in origin [:stores :restart-origin]
                          (get-in (synthetic-origin r) [:stores :restart-origin]))
                :mismatched-store-roles #{:restart-origin}]
               [(assoc-in origin [:opened :restart-copy] (get-in origin [:opened :restart-reopened]))
                :invalid-opening-roles #{:restart-copy :restart-reopened}]
               [(update origin :stores dissoc :response-loss) :missing-store-roles #{:response-loss}]
               [(assoc-in origin [:stores :foreign] []) :unexpected-store-roles #{:foreign}]]]
        (let [bad (review (assoc input :operational-markers (assoc-in rows path changed)))
              explanation (run/execution-summary r bad)]
          (is (= #{recovery} (get-in bad [:operational-observations :mismatched-jobs])))
          (is (= value (get-in explanation [:combined-selected :recovery-diagnostics :origin diagnostic])))
          (is (= :mismatched (get-in explanation [:combined-selected :supplement-job-blockers recovery]))))))
    (is (nil? (observation/observation {:binding (:binding r) :job-id claim-id} orders (reports orders))))
    (is (= #{orders} (get-in (review (update input :operational-markers dissoc (shard-id orders)))
                            [:operational-observations :missing-jobs])))
    (is (= #{orders} (get-in (review (assoc-in input [:operational-markers (shard-id orders) 0 :reports] {}))
                            [:operational-observations :mismatched-jobs])))
    (doseq [bad [(assoc rows (shard-id orders) [(row orders) (row orders)])
                 (assoc rows (shard-id orders) [(row acquisition)])
                 (assoc rows (shard-id claim-id) [(row orders)])
                 (assoc rows (shard-id orders) [nil])
                 (assoc-in rows [(shard-id orders) 0 :binding :run-id] "foreign")]]
      (is (thrown? clojure.lang.ExceptionInfo (review (assoc input :operational-markers bad)))))
    (let [j (units orders)
          failed (-> input (update :receipts #(mapv (fn [x] (if (= (:id j) (:id x)) (receipt m j 7) x)) %))
                     (assoc-in [:exit-markers (:id j)] [(marker r j 7)]))
          absent (-> input (update :receipts #(filterv (fn [x] (not= (:id j) (:id x))) %))
                     (update :exit-markers dissoc (:id j)))]
      (doseq [bad [failed absent]]
        (is (= #{orders} (get-in (review bad) [:operational-observations :missing-jobs])))
        (is (= :unobserved (get-in (review bad) [:operational-exits :jobs orders :observation-report])))))))

(deftest collect-supplemental-marker-from-receipt-log
  (doseq [selected [acquisition recovery isolation]]
    (fixture/with-temp-dir
     (fn [dir]
       (let [r (bind! (selection/freeze! (assoc request :selected-operational-job-ids #{selected})))
             m (manifest r)
             j (first (filter #(= selected (get-in % [:unit :profile-job-id])) (:jobs m)))
             ar (receipt m j 0)
             report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                     :overall :incomplete :unpublished []
                     :jobs (mapv (fn [job] (if (= (:id j) (:id job)) ar
                                              (assoc (select-keys job [:id :runtime]) :status :ready))) (:jobs m))}
             row (observation/observation {:binding (:binding r) :job-id selected} selected
                                          (synthetic-reports r selected))
             log (io/file dir (:log ar))
             write! (fn [rows] (spit log (str "GESSO-ASSURANCE-EXECUTION " (pr-str (marker r j 0)) "\n"
                                              (apply str (map #(str observation/marker-prefix (pr-str %) "\n") rows)))))]
         (.mkdir (io/file dir "results"))
         (.mkdir (io/file dir "logs"))
         (spit (io/file dir "jobs.edn") (pr-str m))
         (spit (io/file dir "results" (str (:id j) ".edn")) (pr-str ar))
         ;; Actual log ingestion, synthetic supervisor and checkout observation.
         (with-redefs [run/revision! (constantly revision)
                       shell/sh (constantly {:exit 1 :out (pr-str report) :err ""})]
           (write! [row])
           (let [result (run/collect! r root dir)]
             (is (= #{selected} (get-in result [:operational-observations :matched-jobs])))
             (is (= (disj jobs/required-job-ids selected) (get-in result [:operational-observations :missing-jobs])))
             (is (= {(:id j) [row]} (get-in result [:attempt-input :operational-markers])))
             (is (= :blocked (get-in result [:execution-summary :strict-status]))))
           (when (= recovery selected)
             (let [foreign (assoc-in row [:reports :recovery :origin :run-fingerprint] "foreign")]
               (write! [foreign])
               (let [result (run/collect! r root dir)]
                 (is (= #{recovery} (get-in result [:operational-observations :mismatched-jobs])))
                 (is (false? (get-in result [:execution-summary :combined-selected :recovery-diagnostics :origin :run-matches?]))))))
           (write! [])
           (is (= jobs/required-job-ids (get-in (run/collect! r root dir) [:operational-observations :missing-jobs])))
           (write! [row row])
           (is (thrown? clojure.lang.ExceptionInfo (run/collect! r root dir)))
           (write! [(assoc row :job-id orders)])
           (is (thrown? clojure.lang.ExceptionInfo (run/collect! r root dir)))))))))


(deftest combined-selected-evidence-retains-both-denominators
  ;; Real correlation with synthetic control matches and report bodies.
  (let [request {:profile-id profile/profile-id :artifact-path "target/claim.js"
                 :observers (zipmap claim-jobs/required-lanes (repeat {:status :available}))
                 :selected-operational-job-ids jobs/required-job-ids}
        r (run/bind-run! (selection/freeze! request) run-id revision (run/environment)
                         (run-fixture/fixture-artifact-receipt))
        m (manifest r)
        shard-id #(str (namespace %) "-" (name %))
        rows (into {} (map (fn [id] [(shard-id id) [(observation/observation
                                                   {:binding (:binding r) :job-id id} id
                                                   (synthetic-reports r id))]]))
                   jobs/required-job-ids)
        input {:manifest m :receipts (mapv #(receipt m % 0) (:jobs m))
               :exit-markers (into {} (map (fn [j] [(:id j) [(marker r j 0)]])) (:jobs m))
               :control-markers {} :operational-markers (assoc rows (shard-id inputs/framework-job-id) [(synthetic-framework-marker r)])}
        evaluate (fn [input]
                   (let [corr (run/correlate! r root m (:receipts input) (:exit-markers input))
                         evaluation (controls/evaluate! r corr {})
                         matches (update evaluation :controls
                                         #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) %))]
                     (with-redefs [controls/evaluate! (constantly matches)]
                       (assoc (run/evaluate-attempt! r root input) :shard-overall :pass :shard-unpublished []))))
        summarize #(run/execution-summary r %)
        result (evaluate input)
        summary (summarize result)
        combined (:combined-selected summary)
        support :claim-job/browser-framework
        omit (fn [id] (-> input
                          (update :receipts #(filterv (fn [row] (not= (shard-id id) (:id row))) %))
                          (update :exit-markers dissoc (shard-id id))))]
    (is (= :selected-checks-passed-only (:status combined)))
    (is (= :matched (get-in combined [:browser-join :status])))
    (let [framework-path [:operational-markers (shard-id support) 0 :reports :framework-browser]
          application-path [:operational-markers (shard-id browser) 0 :reports]
          framework (get-in input framework-path)
          app (get-in input application-path)]
      (doseq [bad [(update input :operational-markers dissoc (shard-id support))
                   (assoc-in input (conj framework-path :responses "/assets/htmx-2.0.7.js" :status) 404)
                   (assoc-in input (conj framework-path :responses "/assets/gesso-live.js" :artifact) (get-in app [:browser :artifact]))
                   (assoc-in input framework-path (-> framework
                                                   (assoc :runtime (get-in app [:reservation-browser :artifact]))
                                                   (assoc-in [:responses "/assets/gesso-live.js" :artifact] (get-in app [:reservation-browser :artifact]))))
                   (assoc-in input (conj application-path :assembly-receipts :reservation) (get-in app [:assembly-receipts :claim]))]]
        (let [summary (:combined-selected (summarize (evaluate bad)))]
          (is (= :blocked (:status summary)))
          (is (contains? (:boundary-blockers summary) :incomplete-browser-attribution)))))
    (is (= claim-jobs/required-job-ids (:required-claim-jobs combined)))
    (is (= 21 (count (:required-claim-controls combined))))
    (is (= jobs/required-job-ids (:required-supplement-jobs combined)))
    (is (= 12 (count (:unqualified-capabilities combined))))
    (is (= :not-performed (:qualification combined)))
    (is (= :none (:authority combined)))
    (is (= :not-issued (:certificate combined)))
    (is (= :blocked (:strict-status summary) (:narrow-status summary)))
    (is (= 1 (run/dispatch-exit-code "dispatch" {:execution-summary summary})))
    (is (= 1 (run/dispatch-exit-code "dispatch-narrow" {:execution-summary summary})))
    (is (not (contains? (:job-blockers summary) orders)))
    (is (contains? (:job-blockers summary) support))
    (let [bad (:combined-selected (summarize (evaluate (omit support))))]
      (is (= :missing (get-in bad [:claim-job-blockers support])))
      (is (empty? (:supplement-job-blockers bad)))
      (is (= :blocked (:status bad))))
    (let [bad (:combined-selected (summarize (evaluate (update input :operational-markers dissoc (shard-id orders)))))]
      (is (= :unobserved (get-in bad [:supplement-job-blockers orders])))
      (is (empty? (:claim-job-blockers bad)))
      (is (= :blocked (:status bad))))
    (let [bad (:combined-selected (summarize (evaluate (assoc-in input [:operational-markers (shard-id orders) 0 :reports] {}))))]
      (is (= :mismatched (get-in bad [:supplement-job-blockers orders])))
      (is (= :blocked (:status bad))))
    (let [bad (:combined-selected (summarize (evaluate (omit orders))))]
      (is (= :incomplete-execution (get-in bad [:supplement-job-blockers orders])))
      (is (= :blocked (:status bad))))
    (let [bad (:combined-selected (summarize (evaluate (update input :operational-markers dissoc (shard-id reservation)))))]
      (is (= :unobserved (get-in bad [:supplement-job-blockers reservation])))
      (is (= :blocked (:status bad))))
    (doseq [bad [(update-in result [:gate-report :gates] dissoc :claim-control/winning-claim)
                 (assoc-in result [:gate-report :required-job-ids] #{})
                 (update result :jobs dissoc (shard-id support))
                 (assoc result :shard-overall :incomplete)
                 (assoc result :shard-unpublished [(shard-id orders)])
                 (assoc-in result [:operational-observations :fingerprint] "foreign")
                 (assoc-in result [:operational-observations :binding :run-id] "foreign")]]
      (is (= :blocked (get-in (summarize bad) [:combined-selected :status]))))))

(deftest collected-denominator-retains-distinct-execution-dispositions
  ;; Synthetic stopped supervisor report, real collection reconstruction.
  ;; No fabricated application evidence or native execution claim.
  (let [request {:profile-id profile/profile-id :artifact-path "target/claim.js"
                 :selected-operational-job-ids jobs/required-job-ids}
        r (run/bind-run! (selection/freeze! request) run-id revision (run/environment)
                         (run-fixture/fixture-artifact-receipt))
        m (manifest r)
        shard-id #(str (namespace %) "-" (name %))
        support :claim-job/browser-framework
        missing-wrapper :claim-job/subject-admission
        pending #{support acquisition}
        receipts (into [] (keep (fn [j]
                                  (let [id (get-in j [:unit :profile-job-id])]
                                    (when-not (pending id)
                                      (cond
                                        (= browser id) (assoc (receipt m j 0) :status :timed-out :exit-code nil)
                                        (= orders id) (receipt m j 7)
                                        :else (receipt m j 0)))))) (:jobs m))
        by-id (into {} (map (juxt :id identity)) receipts)
        exit-markers (into {} (keep (fn [j]
                                      (let [id (get-in j [:unit :profile-job-id])
                                            exit (:exit-code (by-id (:id j)))]
                                        (when (and (some? exit) (not= missing-wrapper id))
                                          [(:id j) [(marker r j exit)]])))) (:jobs m))
        rows (mapv (fn [j]
                     (or (by-id (:id j))
                         (assoc (select-keys j [:id :runtime]) :status
                                (if (= (shard-id support) (:id j)) :claimed-without-result :waiting)))) (:jobs m))
        input {:manifest m :receipts receipts :exit-markers exit-markers
               :control-markers {} :operational-markers {}
               :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                   :overall :incomplete :unpublished ["temporary-result"] :jobs rows}
               :collection-boundary {:origin :rechecked :workspace :not-observed
                                     :worker-termination :trusted-stopped-run-premise}}
        result (run/evaluate-collected-attempt! r root input)
        summary (get-in result [:execution-summary :combined-selected])
        dispositions (:job-dispositions summary)]
    (is (= (into claim-jobs/required-job-ids jobs/required-job-ids) (set (keys dispositions))))
    (is (= 18 (count dispositions)))
    (is (= :blocked (:status summary)))
    (is (= {:overall :incomplete :unpublished ["temporary-result"]} (:supervisor summary)))
    (is (= {:selected? true :supervisor-status :claimed-without-result :receipt-status :missing
            :exit-code nil :wrapper-status :missing-receipt :job-gate-status :missing :control-statuses {}}
           (get dispositions support)))
    (is (= :waiting (get-in dispositions [acquisition :supervisor-status])))
    (is (= :missing (get-in dispositions [acquisition :receipt-status])))
    (is (= :timed-out (get-in dispositions [browser :supervisor-status])
           (get-in dispositions [browser :receipt-status])))
    (is (= :no-process-exit (get-in dispositions [browser :wrapper-status])))
    (is (= :failed (get-in dispositions [orders :supervisor-status])
           (get-in dispositions [orders :receipt-status])))
    (is (= 7 (get-in dispositions [orders :exit-code])))
    (is (= :correlated-exit (get-in dispositions [orders :wrapper-status])))
    (is (= :passed (get-in dispositions [missing-wrapper :receipt-status])))
    (is (= :missing-observation (get-in dispositions [missing-wrapper :wrapper-status])))
    (is (= :passed (get-in dispositions [reservation :receipt-status])))
    (is (= :correlated-exit (get-in dispositions [reservation :wrapper-status])))
    (is (= :unobserved (get-in dispositions [reservation :observation-status])))
    (is (= :none (:authority summary)))
    (is (= :not-issued (:certificate summary)))))
