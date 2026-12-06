(ns gesso.assurance.operational-publication-qualification-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]))

(defn- audited-order [order]
  (let [writer (:writer order)
        [accepted refused] (sort (:committed-alternatives writer))
        aborted (first (:aborted-alternatives writer))
        transactions [{:tx-id 2 :alternative accepted :committed true}
                      {:tx-id 3 :alternative aborted :committed false}
                      {:tx-id 4 :alternative refused :committed true}]
        steps (mapv (fn [{:keys [tx-id committed]}]
                      (cond-> {:tx-id tx-id :committed? committed
                               :classification (if committed :verified-mapped-transition :aborted-stutter)}
                        committed (assoc :publication-expectation :matched :publication-outbox :matched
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
               :steps [{:tx-id 2 :classification :verified-mapped-transition :committed? true
                        :publication-expectation :matched :publication-outbox :matched
                        :recorded-envelope :matched :system-time (java.time.Instant/now)}]}
        report (publication/history-report audit)
        writer {:transactions [{:tx-id 2 :alternative :claim/accept :committed true}]
                :committed-alternatives #{:claim/accept} :aborted-alternatives #{}}]
    (is (= report (edn/read-string (pr-str report))))
    (is (not (contains? (first (:steps report)) :system-time)))
    (is (publication/claim-history-matched? writer report))
    (is (not (publication/claim-history-matched? writer
                 (publication/history-report (update-in audit [:steps 0] dissoc :publication-expectation)))))))
