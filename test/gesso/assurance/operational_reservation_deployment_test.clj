(ns gesso.assurance.operational-reservation-deployment-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-reservation-deployment :as deployment]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]))

(deftest independent-reservation-deployment-inventory-refuses-substitutions
  (let [binding {:run-fingerprint "reservation-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (deployment/observe! binding))]
    (is (= deployment/required-inventory observed))
    (is (= 8 (count deployment/required-test-ids)))
    (is (= 4 (count deployment/consumers)))
    (doseq [bad [(update observed :operations disj :slot/release)
                 (update-in observed [:callbacks :executors] disj :slot/reserve)
                 (assoc-in observed [:callbacks :principal] false)
                 (assoc-in observed [:callbacks :authorization] false)
                 (assoc-in observed [:callbacks :query] false)
                 (assoc-in observed [:callbacks :render] false)
                 (assoc-in observed [:callbacks :serializer] false)
                 (assoc-in observed [:reader :public?] true)
                 (assoc-in observed [:reader :swap] :innerHTML)
                 (assoc-in observed [:reader :graph] {})
                 (update-in observed [:reader :scopes] conj :extra)
                 (assoc-in observed [:reader :stream-route :path] "/foreign")
                 (assoc observed :settlement-restrictions #{:slot/reserve})]]
      (with-redefs [deployment/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (deployment/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (deployment/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest reservation-deployment-issuer-requires-each-current-boundary
  (let [binding {:run-fingerprint "reservation-deployment-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty deployment/duty]
        job :operational-job/claim-acquisition
        marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers "operational-job-claim-acquisition"]
        receipt [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        path (into marker [0 :reports :reservation-deployment])
        report (assoc (deployment/observe! binding) :tests (zipmap deployment/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        floor (requirements/describe!)
        assessment (-> {:binding binding :requirements (assoc floor :required-evidence #{duty})
                        :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker [{:binding binding :job-id job :reports {:reservation-deployment report}}])
                       (assoc-in receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}))
        joins [#'admission/original-construction-matched? #'admission/original-installed-adoption-matched?
               #'admission/original-live-acquisition-matched? #'admission/original-host-lifecycle-matched?
               #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort deployment/required-test-ids))]
    (is (deployment/original-duty? floor))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{[:source-duty :reservation-writers]}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc deployment/duty)
                     (update-in assessment [:requirements :source-duty-consumers deployment/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (assoc-in assessment (into path [:inventory :reader :public?]) true)
                     (assoc-in assessment (into path [:inventory :callbacks :render]) false)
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
