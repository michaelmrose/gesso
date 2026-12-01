(ns gesso.assurance.operational-execution-plan-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-retry :as retry]
            [gesso.assurance.operational-acceptance-jobs :as jobs]))

(def claim-id :claim-job/requirements)
(def orders :operational-job/claim-orders)
(def acquisition :operational-job/claim-acquisition)
(def request {:profile-id profile/profile-id :selected-job-ids #{claim-id}})
(def root "/checkout/gesso")
(def revision (apply str (repeat 40 "a")))
(def run-id "00000000-0000-0000-0000-000000000001")

(defn- bind! [plan]
  (run/bind-run! plan run-id revision (run/environment)))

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
    (is (= #{acquisition} (get-in small [:selection :operational-supplement :missing-job-ids])))
    (is (= jobs/required-job-ids (get-in omitted [:selection :operational-supplement :missing-job-ids])))
    (is (= 3 (count (get-in full [:selection :jobs]))))
    (let [config (selection/shard-config! full root)
          units (into {} (map (juxt #(get-in % [:unit :profile-job-id]) identity)) (:jobs config))]
      (is (= #{claim-id orders acquisition} (set (keys units))))
      (doseq [id jobs/required-job-ids]
        (is (= ["clojure" "-M:test" "-n" (get-in (jobs/describe!) [:jobs id :namespace])]
               (:command (units id))))))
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
    (is (= #{acquisition} (get-in result [:operational-exits :missing-job-ids])))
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
    (is (thrown? clojure.lang.ExceptionInfo (retry/recover! r root [] run-id)))))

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
