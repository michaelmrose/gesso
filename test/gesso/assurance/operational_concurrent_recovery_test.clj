(ns gesso.assurance.operational-concurrent-recovery-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-concurrent-recovery :as concurrent]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-recovery-inventory :as inventory]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox :as outbox]
            [gesso.model.command-resolution :as resolution]))

(defn- sample []
  (let [original {:command-id (identity/command-id "claim-1")
                  :execution-id (identity/execution-id "boot-claim")
                  :operation :request/claim :arguments {:request-id "r1"}}
        attempt (assoc original :execution-id (identity/execution-id "boot-claim-recovery"))
        pending (:intents (outbox/prepare!
                           {:source-id "assembled-recovery" :intent-ids [(random-uuid) (random-uuid)]
                            :operation :request/claim :purpose :gesso.live/refresh :command-id "claim-1"}
                           [{:topic :request :id "l1"} {:topic :request-assignment :id "l1"}]))
        leased (mapv #(assoc % :gesso.live.outbox/status :leased
                             :gesso.live.outbox/lease-id (random-uuid)
                             :gesso.live.outbox/lease-owner "assembled-recovery") pending)
        terminal (mapv #(assoc % :gesso.live.outbox/status :dispatch-accepted
                               :gesso.live.outbox/dispatch-receipt-id (random-uuid)) leased)
        results (mapv (fn [row] {:intent-id (:xt/id row) :status :dispatch-accepted
                                :worker-id (:gesso.live.outbox/lease-owner row)
                                :lease-id (:gesso.live.outbox/lease-id row)
                                :receipt-id (:gesso.live.outbox/dispatch-receipt-id row)}) terminal)
        history (mapv (fn [i row] {:tx-id i :committed true
                                  :ops [["ASSERT TRUE"] [:put-docs :gesso_live_outbox row]]})
                      (range 4 8) (interleave leased terminal))
        before {:requests #{{:xt/id "r1" :revision 1 :status :claimed}}
                :request_assignments #{{:xt/id "primary-r1" :request-id "r1" :helper "helper-1"}}
                :gesso_commands #{(resolution/command-record
                                    (assoc (dissoc original :execution-id) :principal (identity/principal "helper-1"))
                                    {:outcome :request/claimed :helper "helper-1"} "t1")}}]
    {:source-fingerprint (:source-fingerprint (concurrent/required-report))
     :original original :attempt attempt :settlement (assoc (select-keys attempt [:command-id :execution-id])
                                                     :resolution :already-incorporated :outcome :request/claimed
                                                     :authoritative {:projection {:status :claimed :helper "helper-1"}})
     :overlap {:worker-held? true :recovery-held? true :response-pending-after-worker? true}
     :before before :after before :pending pending :origin-intents pending :terminal terminal
     :history-prefix? true :history history :results results :invocations 1}))

(deftest concurrent-recovery-refuses-duplicate-effects-and-uncorrelated-maintenance
  (let [facts (sample) required (concurrent/required-report)
        reports (get-in (jobs/describe!) [:jobs inventory/job-id :reports])]
    (is (= required (concurrent/compare! facts)))
    (is (= required (:concurrent-recovery reports)))
    (is (not (jobs/report-matches? reports (dissoc reports :concurrent-recovery))))
    (doseq [bad [(assoc-in facts [:overlap :response-pending-after-worker?] false)
                 (assoc-in facts [:attempt :execution-id] (get-in facts [:original :execution-id]))
                 (assoc-in facts [:settlement :resolution] :confirmed)
                 (assoc facts :invocations 2)
                 (assoc facts :after {})
                 (assoc facts :before {} :after {})
                 (assoc facts :history-prefix? false)
                 (assoc-in facts [:pending 0 :gesso.live.outbox/command-id] "foreign")
                 (update facts :origin-intents pop)
                 (update facts :terminal conj (first (:terminal facts)))
                 (assoc-in facts [:results 0 :receipt-id] (random-uuid))
                 (assoc-in facts [:history 0 :committed] false)
                 (assoc-in facts [:history 0 :ops 0] ["DELETE FROM requests"])
                 (update-in facts [:history 0 :ops] conj [:put-docs :requests {:xt/id "r1"}])
                 (assoc-in facts [:history 1 :ops 1 2 :gesso.live.outbox/subject-id] "l2")
                 (assoc-in facts [:history 2 :tx-id] 4)
                 (update facts :history pop)]]
      (is (thrown? clojure.lang.ExceptionInfo (concurrent/compare! bad))))))
