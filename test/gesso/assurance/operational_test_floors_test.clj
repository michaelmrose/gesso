(ns gesso.assurance.operational-test-floors-test
  (:require [clojure.test :refer [deftest is testing]]
            [gesso.assurance.operational-test-floors :as floors]))

;; Independent denominator of the migrated v3570 report scopes. Test IDs
;; themselves are the unchanged original reviewed inventories.
(def ^:private original-counts
  {:reviewed-atomic-frame-v1 7
   :reviewed-mapped-backend-commitment-v1 1
   :reviewed-pure-browser-adapter-v1 83
   :reviewed-browser-settlement-v1 12
   :reviewed-host-lifecycle-v1 15
   :reviewed-installed-adoption-v1 8
   :reviewed-release-completion-v1 12
   :reviewed-release-decisions-v1 25
   :reviewed-release-lifecycle-v1 6
   :reviewed-request-authority-v1 6
   :reviewed-immutable-submission-v1 6
   :reviewed-outbox-worker-recovery-v1 8})

(deftest each-original-floor-retains-exact-scope-and-run-bound-coverage
  (let [binding {:run-fingerprint "current"}
        passed {:test 1 :pass 1 :fail 0 :error 0}]
    (doseq [[scope n] original-counts]
      (testing (str scope)
        (let [ids (floors/required-test-ids scope)
              id (first (sort ids))
              report {:scope scope :run-fingerprint "current"
                      :tests (zipmap ids (repeat passed))}]
          (is (= n (count ids)))
          (is (= ids (into #{} (for [[ns-name names] (floors/required-tests scope)
                                     test-name names]
                                 (str ns-name "/" test-name)))))
          (is (floors/complete-report? scope report binding))
          (doseq [bad [nil
                       (assoc report :scope :other)
                       (assoc report :run-fingerprint "earlier")
                       (assoc report :extra true)
                       (update report :tests dissoc id)
                       (assoc-in report [:tests "other/test"] passed)
                       (assoc-in report [:tests id :test] 0)
                       (assoc-in report [:tests id :pass] 0)
                       (assoc-in report [:tests id :fail] 1)
                       (assoc-in report [:tests id :error] 1)]]
            (is (not (floors/complete-report? scope bad binding))))
          (is (not (floors/complete-report? scope report {})))
          (is (not (floors/complete-report? scope report {:run-fingerprint "different"}))))))
    (is (not (floors/complete-report? :unknown
                                    {:scope :unknown :run-fingerprint "current" :tests {}} binding)))
    (is (thrown? clojure.lang.ExceptionInfo (floors/required-tests :unknown)))
    (is (thrown? clojure.lang.ExceptionInfo (floors/required-test-ids :unknown)))))
