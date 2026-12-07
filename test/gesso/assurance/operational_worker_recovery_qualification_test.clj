(ns gesso.assurance.operational-worker-recovery-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-recovery-inventory :as recovery]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-execution-plan-test :as fixtures]))

(deftest packet-27-requires-original-current-worker-recovery
  (let [binding {:run-fingerprint "worker-run"}
        job recovery/job-id
        original (jobs/describe!)
        observed (#'fixtures/synthetic-reports {:binding binding} job)
        report {:scope :reviewed-outbox-worker-recovery-v1
                :run-fingerprint "worker-run"
                :tests (zipmap (floors/required-test-ids :reviewed-outbox-worker-recovery-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                (str (namespace job) "-" (name job))]
        reports (into marker [0 :reports])
        worker-path (conj reports :worker-recovery)
        receipt [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        assessment (-> {:binding binding
                        :requirements {:required-evidence #{[:packet 27] [:packet 17] [:packet 12] [:packet 60]}}
                        :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker [{:binding binding :job-id job :reports (assoc observed :worker-recovery report)}])
                       (assoc-in receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}))
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        id (first (sort (floors/required-test-ids :reviewed-outbox-worker-recovery-v1)))]
    (is (= 8 (count (floors/required-test-ids :reviewed-outbox-worker-recovery-v1))))
    (is (floors/complete-report? :reviewed-outbox-worker-recovery-v1 report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 27]} (qualify assessment)))
      (doseq [bad [(update-in assessment reports dissoc :worker-recovery)
                   (update-in assessment reports dissoc :concurrent-recovery)
                   (assoc-in assessment (into reports [:concurrent-recovery :worker-acknowledgments]) :foreign)
                   (assoc-in assessment (into reports [:recovery :origin :run-fingerprint]) "foreign")
                   (assoc-in assessment (conj worker-path :run-fingerprint) "foreign")
                   (assoc-in assessment (conj worker-path :scope) :other)
                   (update-in assessment (conj worker-path :tests) dissoc id)
                   (update-in assessment (conj worker-path :tests) #(assoc (dissoc % id) "substitute" (get % id)))
                   (assoc-in assessment (into worker-path [:tests id :pass]) 0)
                   (assoc-in assessment (into worker-path [:tests id :fail]) 1)
                   (assoc-in assessment (into worker-path [:tests id :error]) 1)
                   (assoc-in assessment marker [])
                   (assoc-in assessment (into marker [0 :binding]) {:run-fingerprint "other"})
                   (assoc-in assessment (conj receipt :receipt-status) :failed)
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 60]})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
