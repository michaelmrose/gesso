(ns gesso.assurance.operational-recovery-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-recovery-inventory :as inventory]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]))

(deftest selected-installed-recovery-and-deficits
  (let [loss (atom {}) restart (atom {}) conflict (atom {}) revoked (atom {})]
    (binding [fixture/*source-owned-claim-response-loss* true
              fixture/*command-control-facts* loss]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (binding [fixture/*restart-control-facts* restart]
      (fixture/check-assembled-recovery! true false true true false false false true))
    (binding [fixture/*command-control-facts* conflict]
      (fixture/check-assembled-recovery! false false true false true true))
    (binding [fixture/*command-control-facts* revoked]
      (fixture/check-assembled-recovery! false false true false false false true))
    (let [samples {:response-loss @loss :restart @restart :conflicting-replay @conflict
                   :revoked-recovery @revoked}
          report (inventory/compare! samples)
          offered {inventory/job-id {:recovery report}}]
      (is (= (inventory/required-report) report) (pr-str report))
      (is (= #{inventory/job-id} (:matched-jobs (jobs/review! offered))))
      (doseq [id inventory/required-scenarios]
        (let [missing (inventory/compare! (dissoc samples id))]
          (is (= #{id} (:missing-scenarios missing)))
          (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! {inventory/job-id {:recovery missing}}))))))
      (doseq [[id bad] [[:response-loss (assoc-in @loss [:recovery-cut :invocation-count] 2)]
                        [:response-loss (assoc @loss :journals #{})]
                        [:restart (update @restart :attempts pop)]
                        [:restart (assoc-in @restart [:attempts 0 :calls] 1)]
                        [:restart (assoc-in @restart [:attempts 1 :same-history?] false)]
                        [:restart (assoc-in @restart [:attempts 2 :records] [])]
                        [:restart (assoc-in @restart [:attempts 3 :requested] {})]
                        [:restart (assoc-in @restart [:transactions 7 :committed] true)]
                        [:restart (assoc-in @restart [:transactions 2 :journals] [])]
                        [:restart (assoc-in @restart [:transactions 0] 1)]
                        [:restart (assoc @restart :source-fingerprint "foreign")]
                        [:conflicting-replay (assoc-in @conflict [:attempts 0 :policy :calls] 1)]
                        [:conflicting-replay (assoc-in @conflict [:attempts 1 :same-history?] false)]
                        [:revoked-recovery (update @revoked :attempts pop)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :revoked-principals] #{})]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :disclosure :allowed?] true)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :response] (get-in @revoked [:attempts 1 :response]))]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :response :body] "Journal outcome leaked")]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :policy :calls] 1)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :projection-counts] [2 3])]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :retained-records] [])]
                        [:revoked-recovery (assoc-in @revoked [:attempts 2 :same-history?] false)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 3 :response :settlement :outcome] :request/claimed)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 4 :frames :claims] 1)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 6 :disclosure :requested] {})]]]
        (let [r (inventory/compare! (assoc samples id bad))]
          (is (= #{id} (:mismatched-scenarios r)))
          (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! {inventory/job-id {:recovery r}}))))))
      (is (= #{:other} (:unexpected-scenarios (inventory/compare! (assoc samples :other {})))))
      (is (= :not-performed (:qualification report)))
      (when (= (inventory/required-report) report)
        (observation/emit! inventory/job-id (get offered inventory/job-id))))))
