(ns gesso.assurance.operational-reservation-initializer-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-reservation-initializer :as initializer]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]))

(deftest independent-initializer-inventory-refuses-substitutions
  (let [binding {:run-fingerprint "initializer-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (initializer/observe! binding))]
    (is (= initializer/required-inventory observed))
    (is (= 2 (count initializer/required-test-ids)))
    (is (= 2 (count initializer/consumers)))
    (doseq [bad [(assoc-in observed [:initial-condition :expression] [:literal true])
                 (update-in observed [:seeds "review-slot"] dissoc :audit-tag)
                 (assoc-in observed [:seeds "review-slot" :claims] 1)
                 (update-in observed [:bootstrap "review-slot"] #(subvec % 1))
                 (assoc-in observed [:bootstrap "other-slot" 0 2] "review-slot")
                 (assoc-in observed [:abstract :slot/status] :reserved)
                 (assoc observed :writer :foreign)
                 (assoc observed :source-id "foreign")]]
      (with-redefs [initializer/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (initializer/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (initializer/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest initializer-issuer-requires-current-root-and-both-retained-cuts
  (let [binding {:run-fingerprint "initializer-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty initializer/duty]
        job :operational-job/writer-isolation-lifecycle
        installed :operational-job/reservation-installed
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers (str "operational-job-" (name id))])
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        path (into (marker job) [0 :reports :reservation-initializer])
        retained-path (into (marker installed) [0 :reports :lifecycle])
        retained (get-in (jobs/describe!) [:jobs installed :reports])
        report (assoc (initializer/observe! binding) :tests (zipmap initializer/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        floor (requirements/describe!)
        assessment (reduce (fn [a [id offered]]
                             (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports offered}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})))
                           {:binding binding :requirements (assoc floor :required-evidence #{duty})
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                         :required-supplement-jobs #{job installed}
                                                                                         :supplement-job-blockers {}}}}}
                           [[job {:reservation-initializer report}] [installed retained]])
        joins [#'admission/original-reservation-writers-matched? #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort initializer/required-test-ids))]
    (is (initializer/original-duty? floor))
    (is (initializer/retained-matches? retained))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc initializer/duty)
                     (update-in assessment [:requirements :source-duty-consumers initializer/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (assoc-in assessment (into path [:inventory :seeds "review-slot" :claims]) 1)
                     (update-in assessment (conj path :tests) dissoc test-id)
                     (assoc-in assessment (into path [:tests test-id :pass]) 0)
                     (assoc-in assessment (into path [:tests test-id :fail]) 1)
                     (assoc-in assessment (marker job) [])
                     (assoc-in assessment (conj (receipt job) :receipt-status) :failed)
                     (assoc-in assessment (marker installed) [])
                     (assoc-in assessment (conj (receipt installed) :receipt-status) :failed)
                     (update-in assessment (into retained-path [:writer :observed-writers]) disj :initializer/bootstrap)
                     (update-in assessment retained-path dissoc :restart)
                     (update-in assessment retained-path dissoc :provisioned)
                     (assoc-in assessment (into retained-path [:restart :cut :schema-matched?]) false)
                     (update-in assessment (into retained-path [:provisioned :cut]) dissoc :schema-matched?)
                     (assoc-in assessment (into retained-path [:restart :cut :manifest-matched?]) false)
                     (assoc-in assessment (into retained-path [:provisioned :cut :unexplained-count]) 1)
                     (assoc-in assessment (into retained-path [:restart :successor :distinct-generation?]) false)
                     (assoc-in assessment (into retained-path [:provisioned :successor :predecessor-captures-excluded?]) false)]]
          (is (= #{} (qualify bad))))
        (doseq [v joins]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))))))
