(ns gesso.assurance.claim-retirement-fixture
  "Physical response drainage and pending outbox handoff between Claim owners."
  (:require [clojure.test :refer [is]]
            [gesso.assurance.example.claim-boot :as boot]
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

(defn exercise!
  "Retire a host with a committed response held inside Ring. Observe the
   timeout fence, release the admitted response, then drain the actual
   listener and hand off durable pending intents to a fresh host."
  [running options pending response-gate invocations get! post! command check-response!]
  (let [system (:system running)
        node (:xtdb/connectable system)
        token (xtdb/current-submission-policy-token node)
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
            old-cycles (:cycles (lifecycle/status worker))]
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
        (deliver (:release response-gate) true)
        (let [response (.get pending 20 TimeUnit/SECONDS)]
          (is (= 200 (.statusCode response)))
          (check-response! node response))
        (is (= before (rows node protected)))
        (boot/stop! running)
        (let [retired (lifecycle/status worker)]
          (is (= :stopped (:status retired)))
          (is (= old-cycles (:cycles retired)))
          (is ((:drained? listener)))
          (is (live/closed? (:gesso.live/system system)))
          (is (nil? (xtdb/current-submission-policy-token node)))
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
                    terminal (xtdb/q-from next-node "SELECT * FROM gesso_live_outbox")]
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
