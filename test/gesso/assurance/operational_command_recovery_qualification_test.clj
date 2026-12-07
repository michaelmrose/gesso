(ns gesso.assurance.operational-command-recovery-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-recovery-inventory :as recovery]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-execution-plan-test :as fixtures]))

(deftest packet-12-requires-current-recovery-and-browser-settlement
  ;; Reuse the existing synthetic report generator. These inputs exercise
  ;; the real comparison and issuer, not physical execution or custody.
  (let [binding {:run-fingerprint "fixture-run"}
        orders :operational-job/claim-orders
        recovered recovery/job-id
        browser :operational-job/claim-browser
        ids #{orders recovered browser}
        original (jobs/describe!)
        reports (into {} (for [id ids]
                           [id (#'fixtures/synthetic-reports {:binding binding} id)]))
        marker-path (fn [id] [:candidate-evidence :collected-attempt :attempt-input
                              :operational-markers (str (namespace id) "-" (name id))])
        report-path (fn [id] (into (marker-path id) [0 :reports]))
        exit-path (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker-path id) [{:binding binding :job-id id :reports (reports id)}])
                                 (assoc-in (exit-path id) {:correlation :correlated-exit :receipt-status :passed
                                                          :observation-report :matched})))
                           {:binding binding
                            :requirements {:required-evidence #{[:packet 12] [:packet 17] [:packet 27] [:packet 24]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}}
                           ids)
        backend-path (conj (report-path recovered) :backend-commitment)
        backend-report {:scope :reviewed-mapped-backend-commitment-v1
                        :run-fingerprint "fixture-run"
                        :tests (zipmap (floors/required-test-ids :reviewed-mapped-backend-commitment-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        both (assoc-in assessment backend-path backend-report)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)]
    (is (inputs/matches-report? binding :browser (reports browser)))
    (is (= :matched-local-store-observations
           (:status (recovery/origin-diagnostics binding (get-in reports [recovered :recovery :origin])))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 12]} (qualify assessment)))
      (is (= #{[:packet 12] [:packet 17]} (qualify both)))
      (is (= #{[:packet 17]} (qualify (assoc-in both (marker-path browser) []))))
      (doseq [bad [(assoc-in both (conj backend-path :run-fingerprint) "foreign")
                   (assoc-in both (conj backend-path :tests) {})
                   (assoc-in both (into backend-path [:tests (first (floors/required-test-ids :reviewed-mapped-backend-commitment-v1)) :fail]) 1)
                   (assoc-in both (into backend-path [:tests (first (floors/required-test-ids :reviewed-mapped-backend-commitment-v1)) :pass]) 0)]]
        (is (= #{[:packet 12]} (qualify bad))))
      (is (= #{} (qualify (assoc-in both (marker-path recovered) []))))
      (is (= #{} (qualify (assoc-in both (into (report-path orders) [:helper-2 :writer :aborted-alternatives]) #{}))))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker-path id) []))))
        (is (= #{} (qualify (assoc-in assessment (into (marker-path id) [0 :binding]) {:run-fingerprint "other"}))))
        (is (= #{} (qualify (assoc-in assessment (conj (exit-path id) :receipt-status) :failed)))))
      (doseq [bad [(update-in assessment (report-path orders) dissoc :helper-2)
                   (update-in assessment (report-path recovered) dissoc :concurrent-recovery)
                   (assoc-in assessment (into (report-path recovered) [:recovery :missing-scenarios]) #{:conflicting-replay})
                   (assoc-in assessment (into (report-path recovered) [:recovery :origin :run-fingerprint]) "foreign")
                   (update-in assessment (into (report-path recovered) [:recovery :origin :stores]) dissoc :restart-reopened)
                   (update-in assessment (report-path browser) dissoc :unresolved-reload)
                   (assoc-in assessment (into (report-path browser) [:unresolved-reload :pre-delivery-loss]) :recovered)
                   (assoc-in assessment (into (report-path browser) [:unresolved-reload :artifact :digest]) "foreign")
                   (assoc-in assessment (into (report-path browser) [:build-inputs :run-fingerprint]) "foreign")
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 17] [:packet 27]})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment)))
      (is (= #{} (qualify both))))))
