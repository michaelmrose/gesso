(ns gesso.assurance.operational-request-authority-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-request-authority :as authority]))

(deftest packet-10-requires-current-principal-context-and-route-observations
  ;; Synthetic collected rows exercise the production decision only.
  (let [binding {:run-fingerprint "request-authority-run"}
        orders :operational-job/claim-orders
        acquisition :operational-job/claim-acquisition
        reservation :operational-job/reservation-installed
        ids #{orders acquisition reservation}
        original (jobs/describe!)
        report {:scope :reviewed-request-authority-v1
                :run-fingerprint (:run-fingerprint binding)
                :tests (zipmap authority/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc-in [acquisition :request-authority] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 10] [:packet 14] [:packet 15] [:packet 28]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports acquisition) :request-authority)
        test-id (first (sort authority/required-test-ids))]
    (is (= 6 (count authority/required-test-ids)))
    (is (authority/complete-report? report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 10]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      (doseq [bad [(update-in assessment (reports acquisition) dissoc :request-authority)
                   (assoc-in assessment (conj path :scope) :foreign)
                   (assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (update-in assessment (conj path :tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                   (assoc-in assessment (into path [:tests test-id :pass]) 0)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (assoc-in assessment (into path [:tests test-id :error]) 1)
                   (assoc-in assessment (into (reports orders) [:helper-1 :replay :observed-dispatch]) #{})
                   (assoc-in assessment (into (reports acquisition) [:reader :acquisition :observed-denials]) #{})
                   (assoc-in assessment (into (reports reservation) [:lifecycle :acquisition :observed-denials]) #{})
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 14] [:packet 28]})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
