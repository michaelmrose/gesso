(ns gesso.assurance.operational-host-lifecycle-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-host-lifecycle :as host-lifecycle]))

(deftest packet-09-requires-current-lifecycle-and-failed-compensation-observations
  ;; Synthetic collection isolates the actual production consumer.
  (let [binding {:run-fingerprint "host-lifecycle-run"}
        lifecycle :operational-job/writer-isolation-lifecycle
        reservation :operational-job/reservation-installed
        ids #{lifecycle reservation}
        original (jobs/describe!)
        report {:scope :reviewed-host-lifecycle-v1
                :run-fingerprint (:run-fingerprint binding)
                :tests (zipmap host-lifecycle/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc-in [lifecycle :host-lifecycle] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 8] [:packet 9] [:packet 14] [:packet 31]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports lifecycle) :host-lifecycle)
        test-id (first (sort host-lifecycle/required-test-ids))]
    (is (= 15 (count host-lifecycle/required-test-ids)))
    (is (host-lifecycle/complete-report? report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 9]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      (doseq [bad [(update-in assessment (reports lifecycle) dissoc :host-lifecycle)
                   (assoc-in assessment (conj path :scope) :foreign)
                   (assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (update-in assessment (conj path :tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                   (assoc-in assessment (into path [:tests test-id :pass]) 0)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (assoc-in assessment (into path [:tests test-id :error]) 1)
                   (assoc-in assessment (into (reports lifecycle) [:lifecycle :fresh-retired]) :accepted)
                   (assoc-in assessment (into (reports reservation) [:lifecycle :restart :successor :distinct-generation?]) false)
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 8] [:packet 31]})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
