(ns gesso.assurance.example.reservation-ingress-fixture
  "Selected physical writer observations, not authority."
  (:require [clojure.test :refer [is]]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.maintenance-policy :as maintenance]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.application-preflight.fixture :as fixture])
  (:import [java.time Instant]))

(defn check-census! [system assembly delegate current?]
  (let [report (ingress/observe! system assembly delegate)]
    (is (= (if current? :current :unobserved) (:owner report)))
    (is (= (if current? :other-registered :unobserved) (:adapter-policy report)))
    (is (= (if current? #{:slot/reserve :slot/release} #{}) (:operation-executors report)))
    (is (= (if current? :present :unobserved) (:raw-owner-connectable report)))
    (is (= (if current? :unqualified :unobserved) (:bootstrap report)))
    (is (= (ingress/reviewed-entry-points) (:reviewed-entry-points report)))
    (is (= :not-established (:complete-writer-coverage report)
           (:continuous-mediation report) (:callback-body-exclusion report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))))

(defn check-domain-call! [node sample call]
  (let [{:keys [tx-id system-time]} sample
        checked (envelope/check-envelope! node tx-id (:tx-ops call) true)]
    (is (= :execute-tx (:api call)))
    (is (= :returned (:outcome call)))
    (is (empty? (:tx-options call)))
    (is (= {:tx-id tx-id :system-time system-time}
           (select-keys (xtdb/tx-consistency (:tx-result call)) [:tx-id :system-time])))
    (is (= :matched (:status checked)) (pr-str checked))
    (is (= (count (:tx-ops call)) (:operation-count checked)))
    (is (true? (:committed? checked)))))

(defn check-bootstrap-history! [node slot capture]
  (let [call (first (:calls capture))
        expected [["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE _id = ?)" 0 slot]
                  [:put-docs physical/table (physical/initial-document slot)]]
        {:keys [tx-id]} (xtdb/tx-consistency (:tx-result call))]
    (is (= 1 (count (:calls capture))))
    (is (= expected (:tx-ops call)))
    (is (= :matched (:status (envelope/check-envelope! node tx-id expected true))))
    (is (= :mismatch (:status (envelope/check-envelope! node tx-id (subvec expected 1) true))))
    (is (= :mismatch (:status (envelope/check-envelope! node tx-id (assoc-in expected [1 2 :xt/id] "foreign") true))))
    (is (= :mismatch (:status (envelope/check-envelope! node tx-id expected false))))))

(defn capture-bootstrap! [node ctx slot]
  (let [before (frontier/query-options! node)
        foreign (str slot "-foreign")
        attempted (xtdb/capture-tx-api-calls! #(physical/initialize-slot! ctx foreign))]
    (is (= :threw (:outcome attempted)))
    (is (= :submission-policy-refused (:reason (ex-data (:error attempted)))))
    (is (empty? (:events attempted)))
    (is (= before (frontier/query-options! node)))
    (is (empty? (xtdb/q node ["SELECT _id FROM gesso_v1494_reservation_slots WHERE _id = ?" foreign])))
    (let [capture (xtdb/capture-policy-outcomes! node 2 #(physical/initialize-slot! ctx slot))]
      (when (= :threw (:outcome capture)) (throw (:error capture)))
      (is (= :matched-local-policy-outcome-window (:policy-window capture)))
      (is (xtdb/policy-capture-origin-matches? capture node))
      (is (not (xtdb/policy-capture-origin-matches? (into {} capture) node)))
      (is (= :committed (get-in capture [:result :commit/status])))
      (check-bootstrap-history! node slot capture)
      capture)))

(defn check-retained-maintenance! [node worker-calls]
  (doseq [{:keys [api outcome tx-options tx-result admission tx-ops]} worker-calls]
    (let [{:keys [tx-id system-time]} (xtdb/tx-consistency tx-result)
          id (:intent-id admission)
          at (fn [t] (first (xtdb/q node
                                    ["SELECT *, _system_from FROM gesso_live_outbox FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?"
                                     system-time t id])))
          before (at (.minusNanos ^Instant system-time 1000))
          after (at system-time)
          committed (xtdb/q node ["SELECT _id, committed, system_time FROM xt.txs WHERE _id = ?" tx-id])
          reconstructed (maintenance/historical-worker-envelope physical/outbox-source-id system-time before after)
          kind (:maintenance reconstructed)
          projected (envelope/project-worker-attempt-ops kind tx-ops)
          retained (envelope/check-worker-envelope! node tx-id (:ops reconstructed))
          captured (envelope/check-worker-attempt-envelope! node tx-id projected true)]
      (is (= :execute-tx api))
      (is (= :returned outcome))
      (is (empty? tx-options))
      (is (= [{:xt/id tx-id :committed true}] (mapv #(dissoc % :system-time) committed)))
      (is (= system-time (some-> committed first :system-time .toInstant)))
      (is (= :matched-scheduled-maintenance (get-in admission [:worker-origin :call-chain])))
      (is (= (get-in admission [:worker-origin :maintenance]) kind))
      (is (= id (:xt/id after)))
      (is (= (:command-id admission) (:gesso.live.outbox/command-id after)))
      (is (= physical/outbox-source-id (:gesso.live.outbox/source-id after)
             (get-in admission [:worker-origin :source-id])))
      (is (= (:gesso.live.outbox/lease-owner after) (get-in admission [:worker-origin :worker-id])))
      (is (= :matched (:status retained)) (pr-str retained))
      (is (= :matched (:status captured)) (pr-str captured))
      (is (= tx-id (:tx-id retained) (:tx-id captured)))
      (is (= (count tx-ops) (:operation-count retained) (:operation-count captured)))
      (is (true? (:committed? retained)))
      (is (true? (:committed? captured)))
      ;; Alternative envelopes must not match the same retained transaction.
      (is (= :mismatch (:status (envelope/check-worker-attempt-envelope!
                                node tx-id (assoc-in projected [0 1] (random-uuid)) true))))
      (is (= :mismatch (:status (envelope/check-worker-attempt-envelope!
                                node tx-id (assoc-in projected [(dec (count projected)) 2 :fixture/extra] true) true))))
      (is (= :mismatch (:status (envelope/check-worker-attempt-envelope! node tx-id projected false))))
      (let [other-id (:tx-id (xtdb/tx-consistency (:tx-result (first (remove #(identical? tx-result (:tx-result %)) worker-calls)))))]
        (is (= :mismatch (:status (envelope/check-worker-attempt-envelope! node other-id projected true)))))
      (is (nil? (maintenance/historical-worker-envelope "foreign-source" system-time before after)))))
  nil)


(defn capture-pending! [node worker sample-fn post!]
  (is (= :drained (:outcome (lifecycle/stop! worker 10000))))
  (let [before (xtdb/q node "SELECT * FROM gesso_live_outbox")
        capture (xtdb/capture-policy-outcomes! node 4 post!)
        calls (:calls capture)
        rows (xtdb/q node "SELECT * FROM gesso_live_outbox")
        pending (filterv #(= :pending (:gesso.live.outbox/status %)) rows)]
    (when (= :threw (:outcome capture)) (throw (:error capture)))
    (is (= :matched-local-policy-outcome-window (:policy-window capture)))
    (is (xtdb/policy-capture-origin-matches? capture node))
    (is (= 1 (count calls) (count pending)))
    (is (= 2 (count before)))
    (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) before))
    (is (= (set before) (set (remove #(= :pending (:gesso.live.outbox/status %)) rows))))
    (check-domain-call! node (sample-fn) (first calls))
    (is (= [(first pending)] (:intents (sample-fn))))
    {:capture capture :intent (first pending) :terminal (set before)}))

(defn recover-pending! [old-node old-worker node pending activate-and-drain!]
  (let [{:keys [capture intent terminal]} pending
        id (:xt/id intent)
        recovered (xtdb/capture-policy-outcomes! node 4 activate-and-drain!)
        calls (:calls recovered)
        rows (xtdb/q node "SELECT * FROM gesso_live_outbox")
        after (first (filter #(= id (:xt/id %)) rows))]
    (when (= :threw (:outcome recovered)) (throw (:error recovered)))
    (is (= :matched-local-policy-outcome-window (:policy-window recovered)))
    (is (xtdb/policy-capture-origin-matches? capture old-node))
    (is (not (xtdb/policy-capture-origin-matches? capture node)))
    (is (xtdb/policy-capture-origin-matches? recovered node))
    (is (not (xtdb/policy-capture-origin-matches? recovered old-node)))
    (is (= :retired-lifecycle
           (:reason (fixture/error-data #(lifecycle/restart-after-acquisition!
                                         old-worker {:worker-id "retired-restart" :poll-ms 20})))))
    (is (= 2 (count calls)))
    (is (= [:leased :dispatch-accepted] (mapv #(get-in % [:admission :status]) calls)))
    (is (= [id id] (mapv #(get-in % [:admission :intent-id]) calls)))
    (check-retained-maintenance! node calls)
    (is (= 3 (count rows)))
    (is (= terminal (set (remove #(= id (:xt/id %)) rows))))
    (is (= :dispatch-accepted (:gesso.live.outbox/status after)))
    (is (= (dissoc intent :gesso.live.outbox/status)
           (dissoc after :gesso.live.outbox/status :gesso.live.outbox/lease-id
                   :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until
                   :gesso.live.outbox/dispatch-receipt-id :gesso.live.outbox/dispatch-adapter)))
    (set rows)))
