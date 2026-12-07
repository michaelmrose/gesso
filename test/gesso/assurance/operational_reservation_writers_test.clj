(ns gesso.assurance.operational-reservation-writers-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-reservation-writers :as writers]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]))

(deftest independent-reservation-writer-inventory-refuses-substitutions
  (let [binding {:run-fingerprint "reservation-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (writers/observe! binding))]
    (is (= writers/required-inventory observed))
    (is (= 5 (count writers/required-test-ids)))
    (is (= 3 (count writers/consumers)))
    (doseq [bad [(update observed :operations disj :slot/release)
                 (assoc observed :table :foreign)
                 (assoc-in observed [:physical :slot/reserve :frame] false)
                 (assoc-in observed [:physical :slot/release :after] ["available" 1 8])
                 (assoc-in observed [:physical :slot/reserve :guard] false)
                 (update-in observed [:transitions :slot/release :frame] disj :slot/audit-tag)
                 (assoc-in observed [:transitions :slot/reserve :replacements :slot/active-claims] [:literal 2])
                 (update observed :ingress dissoc :raw-provider)
                 (assoc-in observed [:ingress :history-callbacks] :mediate)
                 (assoc-in observed [:publication :topic] :foreign)]]
      (with-redefs [writers/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (writers/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (writers/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest reservation-writers-issuer-requires-each-current-boundary
  (let [binding {:run-fingerprint "reservation-writers-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty writers/duty]
        job :operational-job/writer-isolation-lifecycle
        installed :operational-job/reservation-installed
        installed-marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers "operational-job-reservation-installed"]
        installed-receipt [:candidate-evidence :collected-attempt :operational-exits :jobs installed]
        retained (get-in (jobs/describe!) [:jobs installed :reports])
        retained-path (into installed-marker [0 :reports :lifecycle])
        marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers "operational-job-writer-isolation-lifecycle"]
        receipt [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        path (into marker [0 :reports :reservation-writers])
        report (assoc (writers/observe! binding) :tests (zipmap writers/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        floor (requirements/describe!)
        assessment (-> {:binding binding :requirements (assoc floor :required-evidence #{duty})
                        :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job installed}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker [{:binding binding :job-id job :reports {:reservation-writers report}}])
                       (assoc-in receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})
                       (assoc-in installed-marker [{:binding binding :job-id installed :reports retained}])
                       (assoc-in installed-receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}))
        joins [#'admission/original-reservation-deployment-matched? #'admission/original-submission-matched?
               #'admission/original-atomic-frame-matched?
               #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort writers/required-test-ids))]
    (is (writers/original-duty? floor))
    (is (writers/retained-matches? retained))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{[:source-duty :reservation-initializer]}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc writers/duty)
                     (update-in assessment [:requirements :source-duty-consumers writers/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (assoc-in assessment (into path [:inventory :physical :slot/reserve :guard]) false)
                     (update-in assessment (into path [:inventory :ingress]) dissoc :raw-provider)
                     (assoc-in assessment installed-marker [])
                     (assoc-in assessment (conj installed-receipt :receipt-status) :failed)
                     (update-in assessment (into retained-path [:writer :observed-writers]) disj :slot/release)
                     (assoc-in assessment (into retained-path [:writer :unmatched-version-rows]) 1)
                     (update-in assessment (into retained-path [:writer]) dissoc :missing-version-rows)
                     (assoc-in assessment (into retained-path [:writer :complete-writer-coverage]) :established)
                     (assoc-in assessment (into retained-path [:unmediated-controls :outside-unmatched-rows]) 0)
                     (update-in assessment (conj path :tests) dissoc test-id)
                     (assoc-in assessment (into path [:tests test-id :pass]) 0)
                     (assoc-in assessment (into path [:tests test-id :fail]) 1)
                     (assoc-in assessment marker [])
                     (assoc-in assessment (conj receipt :receipt-status) :failed)]]
          (is (= #{} (qualify bad))))
        (doseq [v joins]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))))))
