(ns gesso.assurance.operational-construction-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-construction :as construction]
            [gesso.assurance.operational-choreo :as choreo]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]))

(deftest original-construction-requires-both-current-installed-reports
  ;; Synthetic managed inputs isolate the real issuer's decision, not native
  ;; custody or physical execution. Use the existing original report floor.
  (let [job-ids #{:operational-job/claim-orders :operational-job/reservation-installed}
        claim :operational-job/claim-orders
        reservation :operational-job/reservation-installed
        binding {:run-id "fixture" :operational-source-fingerprint "source"}
        original (jobs/describe!)
        report {:scope :reviewed-public-operation-construction-v1
                :source-fingerprint "source"
                :tests (zipmap construction/required-test-ids
                               (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        reports (-> (into {} (for [job job-ids] [job (get-in original [:jobs job :reports])]))
                    (assoc-in [claim :construction] report))
        marker-path (fn [job] [:candidate-evidence :collected-attempt :attempt-input
                               :operational-markers (str (namespace job) "-" (name job))])
        receipt-path (fn [job] [:candidate-evidence :collected-attempt :operational-exits :jobs job])
        assessment (reduce (fn [a job]
                             (-> a
                                 (assoc-in (marker-path job) [{:binding binding :job-id job :reports (reports job)}])
                                 (assoc-in (receipt-path job) {:correlation :correlated-exit :receipt-status :passed
                                                               :observation-report :matched})))
                           {:binding binding
                            :requirements {:required-evidence #{[:packet 11] [:packet 19] [:packet 30]
                                                                [:source-duty :supported-public-constructors]
                                                                [:source-duty :role-knowledge]}
                                           :source-inventory-fingerprint "source"}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :source-inventory-evidence {:status :description-matched
                                                                             :fingerprint "source" :missing #{}
                                                                             :unexpected #{} :mismatched #{}}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs job-ids
                                                                                        :supplement-job-blockers {}}}}}
                           job-ids)
        construction-path (into (marker-path claim) [0 :reports :construction])
        choreo-path (into (marker-path claim) [0 :reports :choreo])
        choreo-report {:scope :reviewed-global-choreo-admission-v1
                       :source-fingerprint "source"
                       :tests (zipmap choreo/required-test-ids
                                      (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        both (assoc-in assessment choreo-path choreo-report)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)]
    (is (= 19 (count construction/required-test-ids)))
    (is (= 230 (count choreo/required-test-ids)))
    (is (choreo/complete-report? choreo-report "source"))
    (is (construction/complete-report? report "source"))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 11]} (qualify assessment)))
      (is (= #{[:packet 11] [:packet 19]} (qualify both)))
      (is (= #{[:packet 19]} (qualify (assoc-in both [:requirements :required-evidence]
                                               #{[:packet 19] [:source-duty :role-knowledge]}))))
      (let [test-id (first (sort choreo/required-test-ids))]
        (doseq [bad [(assoc-in both (conj choreo-path :source-fingerprint) "other")
                     (assoc-in both (conj choreo-path :scope) :other)
                     (update-in both (conj choreo-path :tests) dissoc test-id)
                     (assoc-in both (into choreo-path [:tests test-id :pass]) 0)
                     (assoc-in both (into choreo-path [:tests test-id :fail]) 1)
                     (assoc-in both (into choreo-path [:tests test-id :error]) 1)]]
          (is (= #{[:packet 11]} (qualify bad)))))
      (is (= #{} (qualify (assoc-in both (marker-path reservation) []))))
      (is (= #{} (qualify (update-in both (into (marker-path claim) [0 :reports]) dissoc :construction))))
      (doseq [bad [(assoc-in assessment (marker-path claim) [])
                   (assoc-in assessment (marker-path reservation) [])
                   (update-in assessment (into (marker-path claim) [0 :reports]) dissoc :helper-2)
                   (update-in assessment (into (marker-path reservation) [0 :reports :lifecycle]) dissoc :writer)
                   (assoc-in assessment (into (marker-path reservation) [0 :binding]) {:run-id "other"})
                   (assoc-in assessment (conj (receipt-path reservation) :receipt-status) :failed)
                   (assoc-in assessment (conj construction-path :source-fingerprint) "other")
                   (update-in assessment (conj construction-path :tests) dissoc (first construction/required-test-ids))
                   (assoc-in assessment [:candidate-evidence :source-inventory-evidence :missing] #{:operation})
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 19]})]]
        (is (= #{} (qualify bad)))))
    ;; Both duties traverse the same construction and original job floors.
    ;; Instrument the actual comparator at its two root reports (not its
    ;; recursive map entries). Each new decision must reconstruct its floor.
    (let [descriptions (atom 0)
          comparisons (atom {})
          current-floor (atom original)
          compare-report jobs/report-matches?
          root-floors (set (map #(get-in original [:jobs % :reports]) job-ids))]
      (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                    jobs/describe! (fn [] (swap! descriptions inc) @current-floor)
                    jobs/report-matches? (fn [required offered]
                                           (when (contains? root-floors required)
                                             (swap! comparisons update required (fnil inc 0)))
                                           (compare-report required offered))]
        (is (= #{[:packet 11] [:packet 19]} (qualify both)))
        (is (= 1 @descriptions))
        (is (= (zipmap root-floors (repeat 1)) @comparisons))
        (reset! comparisons {})
        (is (= #{[:packet 11] [:packet 19]} (qualify both)))
        (is (= 2 @descriptions))
        (is (= (zipmap root-floors (repeat 1)) @comparisons))
        (swap! current-floor assoc-in [:jobs reservation :reports] {})
        (is (= #{} (qualify both)))
        (is (= 3 @descriptions))
        (reset! current-floor original)
        (is (= #{} (qualify (assoc-in both (marker-path reservation) []))))
        ;; Missing marker short-circuits before floor evaluation.
        (is (= 3 @descriptions))
        (is (= #{[:packet 11] [:packet 19]} (qualify both)))
        (is (= 4 @descriptions))))
    ;; Packet 19 depends on the exact same retained construction as 11.
    ;; Both success and refusal must be evaluated once, but never reused
    ;; for a subsequent decision (even on the identical assessment).
    (let [calls (atom 0)
          check construction/complete-report?]
      (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                    jobs/describe! (constantly original)
                    construction/complete-report? (fn [report source-id]
                                                    (swap! calls inc)
                                                    (check report source-id))]
        (is (= #{[:packet 11] [:packet 19]} (qualify both)))
        (is (= 1 @calls))
        (is (= #{[:packet 11] [:packet 19]} (qualify both)))
        (is (= 2 @calls))
        (is (= #{} (qualify (assoc-in both (conj construction-path :source-fingerprint) "foreign"))))
        (is (= 3 @calls))
        (is (= #{[:packet 19]} (qualify (assoc-in both [:requirements :required-evidence] #{[:packet 19]}))))
        (is (= 4 @calls))
        (is (= #{} (qualify (assoc-in both [:requirements :required-evidence] #{}))))
        (is (= 4 @calls))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment)))
      (is (= #{} (qualify both))))))
