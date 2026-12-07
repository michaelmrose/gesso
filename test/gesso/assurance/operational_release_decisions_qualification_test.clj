(ns gesso.assurance.operational-release-decisions-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-requirements :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-acceptance-jobs :as jobs]))

(deftest packet-35-requires-the-exact-current-candidate-and-original-release-floor
  ;; The managed execution and independent custody seams are synthetic here;
  ;; their actual validators have their own original regression inventories.
  (let [floor (requirements/describe!)
        original (claim/describe! (model/model-source))
        receipt {:artifact {:digest "artifact"} :stamp {:digest "assembly"}}
        binding {:run-fingerprint "release-floor-run" :application-id claim/application-id
                 :source-fingerprint (:source-fingerprint original)
                 :operational-source-fingerprint (:source-inventory-fingerprint floor)
                 :operational-inventory-fingerprint (:operational-inventory-fingerprint floor)
                 :artifact-binding {:receipt receipt}}
        job :operational-job/writer-isolation-lifecycle
        marker "operational-job-writer-isolation-lifecycle"
        report {:scope :reviewed-release-decisions-v1 :run-fingerprint (:run-fingerprint binding)
                :tests (zipmap (floors/required-test-ids :reviewed-release-decisions-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        rows (assoc (get-in (jobs/describe!) [:jobs job :reports]) :release-decisions report)
        candidate {:binding binding :candidate {:status :selected-checks-passed-only
                                                :application-id claim/application-id
                                                :source-fingerprint (:source-fingerprint original)
                                                :original-requirements (:requirements original)
                                                :requirements (zipmap [:candidate/original-source :candidate/current-induction
                                                                       :candidate/browser-artifact :candidate/application-assembly]
                                                                      (repeat :checked))
                                                :artifact (:artifact receipt) :browser-stamp (:stamp receipt)
                                                :authority :none :certificate :not-issued}
                   :supervisor {:managed-source {:format :shard/source}}
                   :collection-boundary {:workspace :not-observed}
                   :blockers {:profile :operational-release-qualification-required :workspace :not-observed}
                   :status :blocked :release-authority :none :candidate-admission :not-issued :certificate :not-issued
                   :source-inventory-evidence {:status :description-matched :fingerprint (:source-inventory-fingerprint floor)
                                               :missing #{} :unexpected #{} :mismatched #{}}
                   :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                          :required-supplement-jobs #{job} :supplement-job-blockers {}}}
                   :collected-attempt {:binding binding
                                       :attempt-input {:operational-markers {marker [{:binding binding :job-id job :reports rows}]}}
                                       :operational-exits {:jobs {job {:correlation :correlated-exit :receipt-status :passed
                                                                      :observation-report :matched}}}}}
        refs (zipmap (:required-evidence floor) (repeat "review-reference"))
        assess (fn [c offered] (requirements/assess-submission! c "fixture-origin"
                                                                (get-in c [:collected-attempt :attempt-input :operational-markers]) offered))
        assessment (assess candidate refs)
        path [:collected-attempt :attempt-input :operational-markers marker 0 :reports :release-decisions]
        test-id (first (sort (floors/required-test-ids :reviewed-release-decisions-v1)))
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        packet? #(contains? (qualify %) [:packet 35])]
    (is (= 25 (count (floors/required-test-ids :reviewed-release-decisions-v1))))
    (is (floors/complete-report? :reviewed-release-decisions-v1 report binding))
    (is (evidence/original-candidate-floor-matched? assessment))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  run/managed-execution-matched? (constantly true)]
      (is (packet? assessment))
      (is (not (contains? (qualify assessment) [:packet 36])))
      (doseq [bad [(assoc-in assessment [:requirements :selected-phase-gates :completion] [])
                   (update-in assessment [:requirements :required-evidence] disj [:packet 39])
                   (update-in assessment [:requirements :source-duties] dissoc :claim-writers)
                   (assoc-in assessment [:candidate-report :browser-stamp] :foreign)
                   (assoc-in assessment [:submitted-evidence [:packet 35]]
                             {:origin "foreign" :observation {:job-id job}})
                   (assoc-in assessment [:observation-dispositions [:packet 35]] :current-selected-observation)
                   (assoc assessment :release-authority :granted)]]
        (is (not (packet? bad))))
      (is (not (packet? (assess candidate (dissoc refs [:packet 39])))))
      (is (not (packet? (assess candidate (assoc refs [:packet 999] "extra")))))
      (doseq [bad [(assoc-in candidate [:candidate :requirements :candidate/current-induction] :stale)
                   (update-in candidate [:candidate :requirements] dissoc :candidate/application-assembly)
                   (assoc-in candidate [:candidate :original-requirements] {})
                   (assoc-in candidate [:candidate :artifact] :foreign)
                   (assoc-in candidate [:candidate :browser-stamp] :foreign)
                   (assoc-in candidate [:source-inventory-evidence :missing] #{:route})
                   (assoc-in candidate [:binding :operational-source-fingerprint] "foreign")
                   (assoc-in candidate (conj path :run-fingerprint) "foreign")
                   (update-in candidate (conj path :tests) dissoc test-id)
                   (assoc-in candidate (into path [:tests test-id :fail]) 1)
                   (assoc-in candidate [:collected-attempt :operational-exits :jobs job :receipt-status] :failed)
                   (assoc-in candidate [:collected-attempt :attempt-input :operational-markers marker] [])]]
        (is (not (packet? (assess bad refs)))))
      (with-redefs [run/managed-execution-matched? (constantly false)]
        (is (not (packet? assessment)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})
                  run/managed-execution-matched? (constantly true)]
      (is (not (packet? assessment))))))
