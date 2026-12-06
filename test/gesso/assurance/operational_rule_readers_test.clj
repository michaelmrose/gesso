(ns gesso.assurance.operational-rule-readers-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-rule-readers :as contract]
            [gesso.assurance.operational-rule-reader-job :as job]))

(deftest original-reader-regressions-require-complete-successful-observations
  (let [results (zipmap contract/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))
        report (contract/report! results)
        id (first (sort contract/required-test-ids))]
    (is (= 74 (count results)))
    (is (contract/complete-report? report))
    (is (not (contract/complete-report? (assoc report :scope :other))))
    (doseq [bad [(dissoc results id)
                 (assoc (dissoc results id) "other/test" (get results id))
                 (assoc-in results [id :test] 0)
                 (assoc-in results [id :pass] 0)
                 (assoc-in results [id :fail] 1)
                 (assoc-in results [id :error] 1)]]
      (is (not (contract/complete-report? (assoc report :tests bad))))
      (is (thrown? clojure.lang.ExceptionInfo (contract/report! bad))))))

(deftest observer-runs-actual-vars-and-refuses-inventory-drift
  ;; Exercise the real runner without duplicating the expensive source
  ;; consumer regressions in the ordinary suite. The managed job runs all 74.
  (let [ns-name "gesso.assurance.rule-type-test"
        expected (get contract/required-tests ns-name)
        observe! #'job/observe-namespace!
        results (observe! ns-name expected)]
    (is (= (set (map #(str ns-name "/" %) expected)) (set (keys results))))
    (is (every? #(and (= 1 (:test %)) (pos-int? (:pass %)) (= 0 (:fail %) (:error %)))
                (vals results)))
    (is (thrown? clojure.lang.ExceptionInfo (observe! ns-name (disj expected (first expected)))))
    (is (thrown? clojure.lang.ExceptionInfo (observe! ns-name (conj (disj expected (first expected)) "substitute"))))))
