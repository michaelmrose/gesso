(ns gesso.assurance.operational-live-acquisition-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-live-acquisition :as acquisition]))

(deftest packet-28-requires-current-authorized-acquisition-and-retirement
  ;; Synthetic reconstructed inputs test the consumer, not native custody.
  (let [binding {:run-fingerprint "live-run"}
        claim :operational-job/claim-acquisition
        reservation :operational-job/reservation-installed
        aleph :claim-job/aleph
        control :claim-control/aleph-delivery
        ids #{claim reservation}
        original (jobs/describe!)
        report {:scope :reviewed-live-acquisition-v1 :run-fingerprint "live-run"
                :tests (zipmap acquisition/required-test-ids
                               (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        profile {:binding binding :status :selected-checks-passed-only
                 :required-job-ids #{aleph} :required-gates #{control}
                 :job-gates {aleph {:status :passed :lane :aleph :selected? true
                                    :correlation :correlated-exit :receipt-status :passed}}
                 :gates {control {:status :passed :control-status :observed-match
                                  :evidence-class :tested :contract-implemented? true
                                  :original-jobs #{aleph} :selected-jobs #{aleph}
                                  :job-executions {aleph {:correlation :correlated-exit :receipt-status :passed}}
                                  :observation {:binding binding :job-id aleph :control-id control
                                                :boundary :boundary/live-acquisition :outcome :accepted}}}}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc-in [claim :live-acquisition] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        profile-path [:candidate-evidence :profile]
        combined-path [:candidate-evidence :execution-summary :combined-selected]
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 28] [:packet 29] [:packet 60]}}
                            :candidate-evidence {:binding binding :profile profile
                                                 :collected-attempt {:binding binding :gate-report profile}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-claim-jobs #{aleph}
                                                                                        :required-claim-controls #{control}
                                                                                        :claim-job-blockers {}
                                                                                        :claim-control-blockers {}
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        change-gate (fn [path value]
                      (-> assessment (assoc-in (into profile-path path) value)
                          (assoc-in (into [:candidate-evidence :collected-attempt :gate-report] path) value)))
        report-path (conj (reports claim) :live-acquisition)]
    (is (= 4 (count acquisition/required-test-ids)))
    (is (acquisition/complete-report? report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 28]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      (doseq [bad [(update-in assessment (reports claim) dissoc :reconnect)
                   (update-in assessment (reports claim) dissoc :interrupted-publication)
                   (assoc-in assessment (into (reports claim) [:reader :acquisition :observed-denials]) #{})
                   (assoc-in assessment (into (reports reservation) [:lifecycle :acquisition :observed-fragment-operations]) #{})
                   (assoc-in assessment (conj report-path :run-fingerprint) "foreign")
                   (update-in assessment (conj report-path :tests) dissoc (first acquisition/required-test-ids))
                   (assoc-in assessment (into report-path [:tests (first acquisition/required-test-ids) :fail]) 1)
                   (assoc-in assessment (conj combined-path :required-claim-jobs) #{})
                   (assoc-in assessment (into combined-path [:claim-control-blockers control]) :failed)
                   (assoc-in assessment (into profile-path [:gates control :status]) :failed)
                   (change-gate [:binding] {:run-fingerprint "foreign"})
                   (change-gate [:job-gates aleph :receipt-status] :failed)
                   (change-gate [:gates control :control-status] :unobserved)
                   (change-gate [:gates control :observation :binding] {:run-fingerprint "foreign"})
                   (change-gate [:gates control :observation :boundary] :boundary/http-admission)
                   (change-gate [:gates control :selected-jobs] #{})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
