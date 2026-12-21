(ns gesso.assurance.operational-publication-qualification-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-recovery-inventory :as recovery]
            [gesso.assurance.operational-execution-plan-test :as fixtures]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]))

(defn- audited-order [order]
  (let [writer (:writer order)
        [accepted refused] (sort-by name (:committed-alternatives writer))
        aborted (first (:aborted-alternatives writer))
        transactions [{:tx-id 2 :alternative accepted :committed true}
                      {:tx-id 3 :alternative aborted :committed false}
                      {:tx-id 4 :alternative refused :committed true}]
        steps (mapv (fn [{:keys [tx-id committed alternative]}]
                      (cond-> {:tx-id tx-id :committed? committed
                               :classification (if committed :verified-mapped-transition :aborted-stutter)}
                        committed (assoc :alternative alternative :publication-expectation :matched :publication-outbox :matched
                                         :recorded-envelope :matched))) transactions)]
    (-> order
        (assoc-in [:writer :transactions] transactions)
        (assoc :publication-history {:profile :selected-mapped-ledger-coverage-v19
                                     :status :observed-interval-checked
                                     :publication-expectation-profile :declared :steps steps}))))

(deftest packet-26-requires-current-originating-publication-and-acquisition
  (let [binding {:run-fingerprint "publication-run"}
        order-id :operational-job/claim-orders
        acquisition-id :operational-job/claim-acquisition
        reservation-id :operational-job/reservation-installed
        ids #{order-id acquisition-id reservation-id}
        original (jobs/describe!)
        report {:scope :reviewed-commit-publication-v1 :run-fingerprint "publication-run"
                :tests (zipmap publication/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (update-in [order-id :helper-1] audited-order)
                    (update-in [order-id :helper-2] audited-order)
                    (assoc-in [acquisition-id :commit-publication] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                          (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 26] [:packet 28] [:packet 29]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        audit-path (into (reports order-id) [:helper-1 :publication-history])
        writer-path (into (reports order-id) [:helper-1 :writer])
        report-path (conj (reports acquisition-id) :commit-publication)]
    (is (= 2 (count publication/required-test-ids)))
    (is (publication/complete-report? report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 26]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      ;; Swapping the two committed alternatives preserves the ID set,
      ;; outcomes and inventory, but attributes publication to the refusal.
      (doseq [helper [:helper-1 :helper-2]]
        (let [base (conj (reports order-id) helper)
              txs (into base [:writer :transactions])
              steps (into base [:publication-history :steps])
              swap-branches (fn [rows]
                              (assoc-in (assoc-in rows [0 :alternative] (get-in rows [2 :alternative]))
                                        [2 :alternative] (get-in rows [0 :alternative])))]
          (is (= #{} (qualify (update-in assessment txs swap-branches))))
          (is (= #{} (qualify (update-in assessment steps swap-branches))))
          (is (= #{} (qualify (update-in assessment (conj steps 2) dissoc :alternative))))))
      (doseq [bad [(assoc-in assessment (conj audit-path :status) :unclassified-steps)
                   (assoc-in assessment (conj audit-path :publication-expectation-profile) :not-declared)
                   (assoc-in assessment (into audit-path [:steps 0 :publication-expectation]) :not-declared)
                   (assoc-in assessment (into audit-path [:steps 1 :classification]) :unclassified)
                   (update-in assessment (conj audit-path :steps) pop)
                   (update-in assessment (conj audit-path :steps) conj
                              {:tx-id 99 :classification :unclassified :committed? true})
                   (update-in assessment (conj audit-path :steps) #(conj % (first %)))
                   (assoc-in assessment (into writer-path [:transactions 0 :tx-id]) 99)
                   (update-in assessment (conj writer-path :transactions) pop)
                   (assoc-in assessment (conj report-path :run-fingerprint) "foreign")
                   (update-in assessment (conj report-path :tests) dissoc (first publication/required-test-ids))
                   (assoc-in assessment (into (reports reservation-id) [:lifecycle :acquisition :observed-publications]) #{})
                   (update-in assessment (reports acquisition-id) dissoc :reader)]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))

(deftest history-report-is-portable-without-losing-required-observations
  (let [audit {:profile :selected-mapped-ledger-coverage-v19
               :status :observed-interval-checked :publication-expectation-profile :declared
               :steps [{:tx-id 2 :alternative :claim/accept :classification :verified-mapped-transition :committed? true
                        :publication-expectation :matched :publication-outbox :matched
                        :recorded-envelope :matched :system-time (java.time.Instant/now)}]}
        report (publication/history-report audit)
        writer {:transactions [{:tx-id 2 :alternative :claim/accept :committed true}]
                :committed-alternatives #{:claim/accept} :aborted-alternatives #{}}]
    (is (= report (edn/read-string (pr-str report))))
    (is (not (contains? (first (:steps report)) :system-time)))
    (is (= :claim/accept (get-in report [:steps 0 :alternative])))
    (is (publication/claim-history-matched? writer report))
    (is (not (publication/claim-history-matched? writer
                 (publication/history-report (update-in audit [:steps 0] dissoc :publication-expectation)))))))

(deftest packet-14-requires-current-envelopes-and-installed-ingress
  (let [binding {:run-fingerprint "submission-run"}
        orders :operational-job/claim-orders
        reservation :operational-job/reservation-installed
        lifecycle :operational-job/writer-isolation-lifecycle
        ids #{orders reservation lifecycle}
        original (jobs/describe!)
        report {:scope :reviewed-immutable-submission-v1 :run-fingerprint "submission-run"
                :tests (zipmap (floors/required-test-ids :reviewed-immutable-submission-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (update-in [orders :helper-1] audited-order)
                    (update-in [orders :helper-2] audited-order)
                    (assoc-in [lifecycle :immutable-submission] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 14] [:packet 15] [:packet 17] [:packet 26]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports lifecycle) :immutable-submission)
        test-id (first (sort (floors/required-test-ids :reviewed-immutable-submission-v1)))]
    (is (= 6 (count (floors/required-test-ids :reviewed-immutable-submission-v1))))
    (is (floors/complete-report? :reviewed-immutable-submission-v1 report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 14]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      (doseq [bad [(assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (update-in assessment (conj path :tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                   (assoc-in assessment (into path [:tests test-id :pass]) 0)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (assoc-in assessment (into path [:tests test-id :error]) 1)
                   (assoc-in assessment (into (reports orders) [:helper-1 :publication-history :steps 0 :recorded-envelope]) :unmatched)
                   (assoc-in assessment (into (reports orders) [:helper-2 :writer :aborted-alternatives]) #{})
                   (assoc-in assessment (into (reports reservation) [:lifecycle :owned :provider-api-calls]) 1)
                   (assoc-in assessment (into (reports lifecycle) [:lifecycle :retained-retired]) :accepted)
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 15]})]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))

(deftest packet-15-requires-current-guarded-images-and-full-frame
  (let [binding {:run-fingerprint "atomic-frame-run"}
        orders :operational-job/claim-orders
        reservation :operational-job/reservation-installed
        lifecycle :operational-job/writer-isolation-lifecycle
        recovered recovery/job-id
        ids #{orders reservation lifecycle recovered}
        original (jobs/describe!)
        report (fn [scope ids] {:scope scope :run-fingerprint (:run-fingerprint binding)
                                :tests (zipmap ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))})
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc recovered (#'fixtures/synthetic-reports {:binding binding} recovered))
                    (update-in [orders :helper-1] audited-order)
                    (update-in [orders :helper-2] audited-order)
                    (assoc-in [lifecycle :immutable-submission] (report :reviewed-immutable-submission-v1 (floors/required-test-ids :reviewed-immutable-submission-v1)))
                    (assoc-in [lifecycle :atomic-frame] (report :reviewed-atomic-frame-v1 (floors/required-test-ids :reviewed-atomic-frame-v1)))
                    (assoc-in [recovered :backend-commitment] (report :reviewed-mapped-backend-commitment-v1 (floors/required-test-ids :reviewed-mapped-backend-commitment-v1))))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 14] [:packet 15] [:packet 17]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports lifecycle) :atomic-frame)
        test-id (first (sort (floors/required-test-ids :reviewed-atomic-frame-v1)))]
    (is (= 7 (count (floors/required-test-ids :reviewed-atomic-frame-v1))))
    (is (floors/complete-report? :reviewed-atomic-frame-v1 (get-in offered [lifecycle :atomic-frame]) binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 14] [:packet 15] [:packet 17]} (qualify assessment)))
      (is (= #{[:packet 15]} (qualify (assoc-in assessment [:requirements :required-evidence] #{[:packet 15]}))))
      (doseq [bad [(update-in assessment (reports lifecycle) dissoc :atomic-frame)
                   (assoc-in assessment (conj path :scope) :foreign)
                   (assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (update-in assessment (conj path :tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                   (assoc-in assessment (into path [:tests test-id :pass]) 0)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (assoc-in assessment (into path [:tests test-id :error]) 1)]]
        (is (= #{[:packet 14] [:packet 17]} (qualify bad))))
      (is (= #{[:packet 14]} (qualify (update-in assessment (reports recovered) dissoc :backend-commitment))))
      (is (= #{[:packet 17]} (qualify (update-in assessment (reports lifecycle) dissoc :immutable-submission))))
      (doseq [id ids]
        (is (not (contains? (qualify (assoc-in assessment (marker id) [])) [:packet 15])))
        (is (not (contains? (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed)) [:packet 15])))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
