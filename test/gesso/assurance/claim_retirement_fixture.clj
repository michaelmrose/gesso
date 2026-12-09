(ns gesso.assurance.claim-retirement-fixture
  "Physical response drainage and pending outbox handoff between Claim owners."
  (:require [clojure.test :refer [is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.live.outbox.history-coverage :as audit]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle])
  (:import [java.util.concurrent TimeUnit]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- rows [node tables]
  (into {} (map (fn [table]
                  [table (set (xtdb/q-from node (str "SELECT *, _system_from FROM " (name table))))])) tables))

(defn- wait-for-cycle! [worker]
  (let [deadline (+ (System/nanoTime) 30000000000)]
    (loop []
      (let [s (lifecycle/status worker)]
        (cond
          (and (= :idle (:status s)) (pos? (:cycles s))) s
          (or (= :failed (:status s)) (> (System/nanoTime) deadline))
          (throw (ex-info "Replacement worker did not settle" {:snapshot s}))
          :else (do (Thread/sleep 20) (recur)))))))

(defn- retired-writes-refused! [node adapter ops]
  ;; Exercise both actual adapter entry points against the retired owner.
  (doseq [submit! [xtdb/execute-tx! xtdb/submit-tx!]]
    (is (= :invalid-adapter-connectable (reason #(submit! adapter ops))))
    (is (= :owned-submission-retired (reason #(submit! node ops)))))
  (is (= :owned-submission-retired
         (reason #(xtdb/register-submission-policy! node (constantly true))))))

(defn exercise!
  "Retire a host with a committed response held inside Ring. Observe the
   timeout fence, release the admitted response, then drain the actual
   listener and hand off durable pending intents to a fresh host."
  [running options pending response-gate invocations get! post! command check-response!]
  (let [system (:system running)
        node (:xtdb/connectable system)
        token (xtdb/current-submission-policy-token node)
        adapter (xtdb/adapter-connectable! node)
        worker (get system managed/handle-key)
        listener (get system host/listener-key)
        ring (:biff.ring/handler system)
        protected #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
        late {:request-method :post :uri "/operations/request/claim"}]
    (try
      (when-not (= true (deref (:projected response-gate) 20000 ::timeout))
        (throw (ex-info "Claim response barrier not reached" {})))
      (is (not (.isDone pending)))
      (is (= 1 ((:active-count listener))))
      (let [before (rows node protected)
            outbox (xtdb/q-from node "SELECT * FROM gesso_live_outbox")
            ids (set (map :xt/id outbox))
            calls @invocations
            old-cycles (:cycles (lifecycle/status worker))
            cut (coverage/observe-local-processed-retained-clocked-inputs! node)
            last-effect (peek (:clocked-replay-inputs cut))
            ops (get-in last-effect [:transaction :ops])]
        (is (= :observed (:status cut)))
        (is (seq ops))
        (is (= true (:committed (first (xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (get-in last-effect [:transaction :tx-id])])))))
        (is (some (fn [[op table & _]] (and (= :put-docs op) (= :gesso_commands table))) ops))
        (is (seq ids))
        (is (every? #(= :pending (:gesso.live.outbox/status %)) outbox))
        (is (= 1 old-cycles))
        ;; Timeout is deliberate: the admitted Ring response retains its
        ;; provider context, but no new invocation can enter the owner.
        (is (= :request-drain-timed-out (reason #(boot/stop! running))))
        (is (not (.isDone pending)))
        (is (not (live/closed? (:gesso.live/system system))))
        (is (= :open (:phase (xtdb/owned-submission-policy-state node token))))
        (is (= 503 (:status (ring late))))
        (is (= 503 (.statusCode (get! "/claim-observer" "helper-1"))))
        (is (= 503 (.statusCode (post! "yes" "helper-1" command))))
        (is (= before (rows node protected)))
        (is (= (set outbox) (set (xtdb/q-from node "SELECT * FROM gesso_live_outbox"))))
        (is (= calls @invocations))
        (is (= cut (coverage/observe-local-processed-retained-clocked-inputs! node)))
        (deliver (:release response-gate) true)
        (let [response (.get pending 20 TimeUnit/SECONDS)]
          (is (= 200 (.statusCode response)))
          (check-response! node response))
        (is (= before (rows node protected)))
        (is (= cut (coverage/observe-local-processed-retained-clocked-inputs! node)))
        (boot/stop! running)
        (let [retired (lifecycle/status worker)]
          (is (= :stopped (:status retired)))
          (is (= old-cycles (:cycles retired)))
          (is ((:drained? listener)))
          (is (live/closed? (:gesso.live/system system)))
          (is (nil? (xtdb/current-submission-policy-token node)))
          (retired-writes-refused! node adapter ops)
          (is (= :retired-lifecycle (reason #(lifecycle/restart-after-acquisition! worker {:worker-id "forbidden-old-successor"}))))
          (let [replacement (boot/start! (assoc-in options [:worker-options :worker-id] "retirement-successor"))
                next-system (:system replacement)
                next-node (:xtdb/connectable next-system)
                next-worker (get next-system managed/handle-key)]
            (try
              (is (not (identical? node next-node)))
              (is (some? (xtdb/current-submission-policy-token next-node)))
              (is (not (identical? token (xtdb/current-submission-policy-token next-node))))
              (let [done (wait-for-cycle! next-worker)
                    terminal (xtdb/q-from next-node "SELECT * FROM gesso_live_outbox")
                    after (coverage/observe-local-processed-retained-clocked-inputs! next-node)
                    old (:clocked-replay-inputs cut)
                    full (:clocked-replay-inputs after)
                    suffix (mapv :transaction (drop (count old) full))
                    checked (audit/audit! next-node (:admission options) 128)
                    maintenance (filterv #(contains? (set (map :tx-id suffix)) (:tx-id %)) (:steps checked))]
                (is (= :observed (:status after)))
                (is (= old (vec (take (count old) full))))
                (is (= last-effect (last (take (count old) full))))
                (is (= (* 2 (count ids)) (count suffix) (count maintenance)))
                (is (= :observed-interval-checked (:status checked)))
                (is (= (mapv :tx-id suffix) (mapv :tx-id maintenance)))
                (is (every? #(and (= :verified-infrastructure-transition (:classification %))
                                  (= :matched (:worker-envelope %)) (true? (:committed? %))) maintenance))
                (is (= (vec (mapcat (constantly [:lease-acquisition :dispatch-acknowledgment]) ids))
                       (mapv :maintenance maintenance)))
                (is (= ids (set (map :intent-id maintenance))))
                (is (every? #(apply = (map :intent-id %)) (partition 2 maintenance)))
                (retired-writes-refused! node adapter ops)
                (is (= after (coverage/observe-local-processed-retained-clocked-inputs! next-node)))
                (is (= (count ids) (:total-dispatch-accepted done)))
                (is (= ids (set (map :xt/id terminal))))
                (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) terminal))
                (is (= before (rows next-node protected)))
                (is (= calls @invocations))
                (is (= retired (lifecycle/status worker)))
                (is (= 503 (:status (ring late))))
                (is (nil? (xtdb/current-submission-policy-token node))))
              (finally (boot/stop! replacement))))))
      (finally (deliver (:release response-gate) true)))))
