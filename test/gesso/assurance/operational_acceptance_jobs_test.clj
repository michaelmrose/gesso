(ns gesso.assurance.operational-acceptance-jobs-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-inventory :as operational]))

(deftest selected-denominator-and-report-comparison
  (let [original (jobs/describe!)
        ids #{:operational-job/claim-orders :operational-job/claim-acquisition
              :operational-job/reservation-installed :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery :operational-job/writer-isolation-lifecycle}
        ;; Synthetic descriptions test comparison mechanics only. Actual
        ;; report matching is exercised in the installed fixture tests.
        reports (into {} (map (fn [[id row]] [id (:reports row)])) (:jobs original))
        complete (jobs/review! reports)]
    (is (= ids jobs/required-job-ids (set (keys (:jobs original)))))
    (doseq [[_ {:keys [namespace]}] (:jobs original)]
      (is (some? (io/resource (str (-> namespace (str/replace "." "/") (str/replace "-" "_")) ".clj")))))
    (is (= ids (:matched-jobs complete)))
    (is (= :descriptions-matched (:selected-status complete)))
    (is (= (set (keys (:capabilities (operational/describe!)))) (:unqualified-capabilities complete)))
    (is (= 12 (count (:unqualified-capabilities complete))))
    (is (= :not-performed (:qualification complete)))
    (is (= :none (:authority complete)))
    (is (= :not-issued (:certificate complete)))
    (is (= (:fingerprint original) (:fingerprint complete)))
    (doseq [id ids]
      (is (= #{id} (:missing-jobs (jobs/review! (dissoc reports id)))))
      (is (= #{id} (:mismatched-jobs (jobs/review! (assoc reports id {:exit-code 0 :status :passed})))))
      (is (= :incomplete-or-mismatched (:selected-status (jobs/review! (dissoc reports id))))))
    (is (= ids (:missing-jobs (jobs/review! {}))))
    (is (= #{:other/job} (:unexpected-jobs (jobs/review! (assoc reports :other/job {})))))
    (is (= :incomplete-or-mismatched (:selected-status (jobs/review! (assoc reports :other/job {})))))
    (is (thrown? clojure.lang.ExceptionInfo (jobs/review! [])))))

(deftest capability-crosswalk-preserves-original-requirements
  (let [original (:capabilities (operational/describe!))
        description (jobs/describe!)
        reports (into {} (map (fn [[id row]] [id (:reports row)])) (:jobs description))
        complete (jobs/review! reports)
        rows (:capability-coverage complete)
        links {:operational/rules #{:operational-job/portable-rules}
               :operational/construction #{:operational-job/claim-orders :operational-job/reservation-installed}
               :operational/authority (disj jobs/required-job-ids :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery)
               :operational/commit-recovery #{:operational-job/claim-orders :operational-job/claim-recovery}
               :operational/browser #{:operational-job/claim-browser}
               :operational/live #{:operational-job/claim-acquisition :operational-job/reservation-installed}
               :operational/host #{:operational-job/claim-orders :operational-job/reservation-installed :operational-job/writer-isolation-lifecycle}
               :operational/acceptance (disj jobs/required-job-ids :operational-job/portable-rules)
               :operational/release #{} :operational/execution #{}
               :operational/envelope #{} :operational/build #{:operational-job/claim-browser :operational-job/portable-rules}}]
    (is (= original (into {} (map (fn [[id row]] [id (:original row)])) rows)))
    (is (= links (into {} (map (fn [[id row]] [id (:jobs row)])) rows)))
    (is (= 32 (count (set (mapcat #(get-in % [:original :packets]) (vals rows))))))
    (is (= 3 (count (filter #(= :no-selected-job (:status %)) (vals rows)))))
    (is (= 9 (count (filter #(= :selected-descriptions-matched (:status %)) (vals rows)))))
    (doseq [[id row] rows]
      (is (= (:jobs row) (:matched-jobs row)))
      (is (empty? (:missing-jobs row)))
      (is (seq (:remaining row)))
      (is (= :not-performed (:qualification row)))
      (is (= (get-in description [:capability-inventory id])
             (dissoc row :matched-jobs :missing-jobs :status :qualification))))
    (doseq [job jobs/required-job-ids
            offered [(dissoc reports job) (assoc reports job {:exit-code 0})]
            [id required] links]
      (let [row (get-in (jobs/review! offered) [:capability-coverage id])]
        (is (= (disj required job) (:matched-jobs row)))
        (is (= (if (contains? required job) #{job} #{}) (:missing-jobs row)))
        (is (= (cond (empty? required) :no-selected-job
                     (contains? required job) :incomplete-selected-observations
                     :else :selected-descriptions-matched) (:status row)))
        (is (= (get-in rows [id :remaining]) (:remaining row)))))
    (let [empty-review (jobs/review! {})]
      (is (every? (comp empty? :matched-jobs) (vals (:capability-coverage empty-review))))
      (is (= (set (keys original)) (:unqualified-capabilities empty-review))))))
