(ns gesso.assurance.operational-claim-writers-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-claim-writers :as writers]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]))

(deftest selected-writer-inventory-refuses-changed-footprints
  (let [binding {:run-fingerprint "writer-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (writers/observe! binding))]
    (is (= writers/required-inventory observed))
    (is (= 8 (count (:write-targets observed))))
    (is (= 7 (count writers/required-test-ids)))
    (doseq [bad [(update observed :write-targets dissoc writers/a2)
                 (assoc-in observed [:write-targets writers/r1] writers/accepted-targets)
                 (assoc-in observed [:write-targets (first writers/read-only)] #{writers/journal-1})
                 (update observed :publication-writers conj writers/r1)
                 (update-in observed [:targets] dissoc :membership/two)
                 (update observed :reserved-tables disj :gesso_commands)
                 (assoc-in observed [:maintenance-tables :requests] :worker)]]
      (with-redefs [writers/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (writers/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (writers/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest selected-writer-issuer-joins-current-orders-and-maintenance
  (let [binding {:run-fingerprint "writers-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty writers/duty]
        job :operational-job/writer-isolation-lifecycle
        orders-job :operational-job/claim-orders
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers (str "operational-job-" (name id))])
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        path (into (marker job) [0 :reports :claim-writers])
        orders-path (into (marker orders-job) [0 :reports])
        report (assoc (writers/observe! binding) :tests (zipmap writers/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        order (fn [committed aborted replays]
                {:writer {:required-writers writers/writers :required-read-only writers/read-only
                          :installed-alternatives (into writers/writers writers/read-only)
                          :committed-alternatives committed :aborted-alternatives #{aborted}
                          :authority :none :generation-correspondence :not-established}
                 :replay {:observed-read-only replays :authority :none :generation-correspondence :not-established}})
        orders {:helper-1 (order #{writers/a1 writers/r2} writers/a2 writers/replay-1)
                :helper-2 (order #{writers/a2 writers/r1} writers/a1 writers/replay-2)}
        floor (requirements/describe!)
        assessment (reduce (fn [a [id offered]]
                             (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports offered}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})))
                           {:binding binding :requirements (assoc floor :required-evidence #{duty})
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                         :required-supplement-jobs #{job orders-job}
                                                                                         :supplement-job-blockers {}}}}}
                           [[job {:claim-writers report}] [orders-job orders]])
        joins [#'admission/original-claim-deployment-matched? #'admission/original-atomic-frame-matched?
               #'admission/original-worker-recovery-matched? #'admission/original-publication-matched?
               #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort writers/required-test-ids))]
    (is (writers/original-duty? floor))
    (is (writers/orders-match? orders))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{[:writer-premise :raw-provider-exclusion]}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc writers/duty)
                     (update-in assessment [:requirements :source-duty-consumers writers/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (update-in assessment (into path [:inventory :write-targets]) dissoc writers/r2)
                     (update-in assessment (conj path :tests) dissoc test-id)
                     (assoc-in assessment (into path [:tests test-id :pass]) 0)
                     (assoc-in assessment (into path [:tests test-id :fail]) 1)
                     (assoc-in assessment (marker job) [])
                     (assoc-in assessment (conj (receipt job) :receipt-status) :failed)
                     (assoc-in assessment (marker orders-job) [])
                     (update-in assessment orders-path dissoc :helper-2)
                     (assoc-in assessment (into orders-path [:helper-2]) (:helper-1 orders))
                     (update-in assessment (into orders-path [:helper-1 :writer :required-writers]) disj writers/a2)
                     (update-in assessment (into orders-path [:helper-1 :writer :required-read-only]) disj (first writers/read-only))
                     (assoc-in assessment (into orders-path [:helper-2 :writer :aborted-alternatives]) #{})
                     (assoc-in assessment (into orders-path [:helper-2 :replay :observed-read-only]) #{})
                     (assoc-in assessment (into orders-path [:helper-1 :writer :authority]) :granted)]]
          (is (= #{} (qualify bad))))
        (doseq [v joins]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))))))
