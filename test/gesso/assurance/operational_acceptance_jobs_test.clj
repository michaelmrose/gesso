(ns gesso.assurance.operational-acceptance-jobs-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-inventory :as operational]))

(deftest selected-denominator-and-report-comparison
  (let [original (jobs/describe!)
        ids #{:operational-job/claim-orders :operational-job/claim-acquisition
              :operational-job/reservation-installed}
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
