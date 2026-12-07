(ns gesso.assurance.operational-rule-readers-test
  (:require [clojure.test :as t :refer [deftest is]]
            [clojure.string :as str]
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

(deftest selected-observer-exposes-progress-without-changing-evidence
  (let [ns-name "gesso.assurance.rule-type-test"
        selected (first (sort (get contract/required-tests ns-name)))
        id (str ns-name "/" selected)
        inventory {ns-name #{selected}}
        result (atom nil)
        output (with-out-str (reset! result (job/observe-selected-tests! inventory)))]
    (is (contract/complete-tests? #{id} @result))
    (is (= 2 (count (str/split-lines output))))
    (is (.contains output (str "Regression observation START " id)))
    (is (.contains output (str "Regression observation END " id " elapsed-ms ")))
    (is (.contains output (pr-str (get @result id))))
    (let [failure (ex-info "interrupted fixture" {})
          caught (atom nil)
          interrupted (with-out-str
                        (try
                          (with-redefs [t/test-vars (fn [_] (throw failure))]
                            (job/observe-selected-tests! inventory))
                          (catch Exception e (reset! caught e))))]
      (is (identical? failure @caught))
      (is (.contains interrupted (str "Regression observation START " id)))
      (is (not (.contains interrupted "Regression observation END"))))))
