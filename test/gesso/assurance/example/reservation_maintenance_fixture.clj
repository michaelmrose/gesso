(ns gesso.assurance.example.reservation-maintenance-fixture
  "Selected managed reclamation after a real lease commit loses its local result."
  (:require [clojure.test :refer [is]]
            [gesso.assurance.example.reservation-ingress-fixture :as ingress]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.acquisition :as acquisition]
            [gesso.live.application-preflight.fixture :as fixture])
  (:import [java.time Instant]))

(defn- await! [f]
  (let [deadline (+ (System/nanoTime) 30000000000)]
    (loop []
      (or (f) (if (< (System/nanoTime) deadline)
                (do (Thread/sleep 20) (recur))
                (throw (ex-info "Maintenance observation timed out." {})))))))

(defn- row [node id]
  (first (frontier/q-from! node ["SELECT * FROM gesso_live_outbox WHERE _id = ?" id])))

(defn- checked-window! [node window]
  (when (= :threw (:outcome window)) (throw (:error window)))
  (is (= :matched-local-policy-outcome-window (:policy-window window)))
  (is (xtdb/policy-capture-origin-matches? window node))
  (:calls window))

(defn exercise-reclaim! [system sample! post!]
  (let [node (:xtdb/connectable system)
        root (get system managed/handle-key)
        token (xtdb/current-submission-policy-token node)
        existing (set (frontier/q-from! node "SELECT * FROM gesso_live_outbox"))
        original xtdb/tx-result-progression
        lost (atom nil)
        ;; Fail result conversion after the actual API returned; do not
        ;; substitute the acquisition, admission or provider API.
        initial (xtdb/capture-policy-outcomes!
                 node 8
                 (fn []
                   (with-redefs [xtdb/tx-result-progression
                                 (fn [& args]
                                   (if (and (= "gesso-live-outbox-reservation-installed" (.getName (Thread/currentThread)))
                                            (compare-and-set! lost nil (first args)))
                                     (throw (ex-info "Selected lost lease result." {:fixture/lost-lease true}))
                                     (apply original args)))]
                     (let [response (post!)]
                       (is (= 200 (.statusCode response)))
                       (await! #(when (= :failed (:status (lifecycle/status root))) true))))))
        calls (checked-window! node initial)
        [domain lease] calls
        id (get-in lease [:admission :intent-id])
        before (row node id)
        failure (:failure (lifecycle/status root))
        old-origin (get-in lease [:admission :worker-origin])
        old-deadline (.toInstant (:gesso.live.outbox/lease-until before))]
    (is (= 2 (count calls)))
    (ingress/check-domain-call! node (sample!) domain)
    (is (= @lost (:tx-result lease)))
    (is (= :returned (:outcome lease)))
    (is (= :lease-acquisition (:maintenance old-origin)))
    (is (= :acquisition (:phase failure)))
    (is (= :acquisition-exception (:reason failure)))
    (is (= :leased (:gesso.live.outbox/status before)))
    (is (= (lifecycle/lifecycle-reference root) (:lifecycle-ref old-origin)))
    (is (= 2 (:total-dispatch-accepted (lifecycle/status root))))
    ;; A real expired lease does not authorize an unscheduled constructor.
    (await! #(when (.isAfter (Instant/now) old-deadline) true))
    (let [now (Instant/now)
          frontier-before (frontier/query-options! node)
          denied (xtdb/capture-tx-api-calls!
                  #(acquisition/reclaim-expired!
                    node {:intent-id id :source-id (:source-id old-origin)
                          :worker-id (:worker-id old-origin) :lease-id (random-uuid)
                          :now now :lease-until (.plusSeconds now 20)}))]
      (is (= :threw (:outcome denied)))
      (is (= :submission-policy-refused (:reason (ex-data (:error denied)))))
      (is (empty? (:events denied)))
      (is (= frontier-before (frontier/query-options! node)))
      (is (= before (row node id))))
    (let [successor (atom nil)
          recovered (xtdb/capture-policy-outcomes!
                     node 8
                     (fn []
                       (let [result (lifecycle/restart-after-acquisition!
                                     root {:worker-id "reservation-reclaim" :poll-ms 20 :lease-millis 20000})]
                         (is (= :acquisition-rescan (:recovery-mode result)))
                         (reset! successor (:handle result))
                         (await! (fn [] (let [status (lifecycle/status @successor)]
                                          (when (and (= :idle (:status status))
                                                     (= 1 (:total-dispatch-accepted status))
                                                     (not (:in-cycle? status))) true)))))))
          recovered-calls (checked-window! node recovered)
          [reclaim ack] recovered-calls
          origins (mapv #(get-in % [:admission :worker-origin]) recovered-calls)
          after (row node id)
          receipt (get-in ack [:admission :local-dispatch-receipt])]
      (is (= 2 (count recovered-calls)))
      (is (= [:expired-lease-reclamation :dispatch-acknowledgment] (mapv :maintenance origins)))
      (is (= [id id] (mapv #(get-in % [:admission :intent-id]) recovered-calls)))
      (is (= (mapv #(select-keys % [:lifecycle-ref :source-id :worker-id]) [old-origin (first origins)])
             (lifecycle/managed-lineage-members root)))
      (is (every? #(= (lifecycle/lifecycle-reference @successor) (:lifecycle-ref %)) origins))
      (is (= :dispatch-accepted (:gesso.live.outbox/status after)))
      (is (not= (:gesso.live.outbox/lease-id before) (:gesso.live.outbox/lease-id after)))
      (is (= "reservation-reclaim" (:gesso.live.outbox/lease-owner after) (:worker-id receipt)))
      (is (= (:gesso.live.outbox/lease-id after) (:lease-id receipt)))
      (is (= (:gesso.live.outbox/dispatch-receipt-id after) (:receipt-id receipt)
             (get-in ack [:admission :local-source-acceptance :receipt-id])))
      (is (= (dissoc before :gesso.live.outbox/status :gesso.live.outbox/lease-id :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until)
             (dissoc after :gesso.live.outbox/status :gesso.live.outbox/lease-id :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until
                     :gesso.live.outbox/dispatch-receipt-id :gesso.live.outbox/dispatch-adapter)))
      (is (= (conj existing after) (set (frontier/q-from! node "SELECT * FROM gesso_live_outbox"))))
      (is (identical? token (xtdb/current-submission-policy-token node)))
      (ingress/check-retained-maintenance! node (into [lease] recovered-calls))
      @successor)))

(defn check-retired! [successor]
  (is (= :stopped (:status (lifecycle/status successor))))
  (is (= :retired-lifecycle
         (:reason (fixture/error-data #(lifecycle/restart-after-acquisition!
                                       successor {:worker-id "retired-reclaim" :poll-ms 20}))))))
