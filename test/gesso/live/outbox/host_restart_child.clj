(ns gesso.live.outbox.host-restart-child
  "v2107: concrete, canonical Gesso/Biff host across three independent JVMs.

   :crash starts real host providers and atomically writes the domain/outbox,
   witnesses source acceptance, then HALTS before XTDB acknowledgment.
   :recover boots that same host over the persisted files and reclaims.
   :verify boots a third host to confirm terminal state without replay.
   The v3387 workload also witnesses actual authorized JDK HTTP/SSE
   bytes, a stalled physical reader and nine retained publication intents.
   This is not a browser or production load proof."
  (:require [clojure.edn :as edn]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture
             :refer [with-surfaced-application standard-operations render-context
                     rendered-operation-button]]
            [gesso.live.core :as live]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.acknowledgment :as acknowledgment]
            [gesso.live.outbox.delivery :as delivery]
            [gesso.live.outbox.discovery :as discovery]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.restart-transport-fixture :as transport]
            [xtdb.api :as xt])
  (:import [java.util UUID]
           [java.net Socket]))

(def ^:private source-id "gesso/physical-host-restart")
(def ^:private other-source "gesso/foreign-host-restart")
(def ^:private intent-id
  (UUID/fromString "00000000-0000-0000-0000-000000021701"))
(def ^:private foreign-id
  (UUID/fromString "00000000-0000-0000-0000-000000021702"))
(def ^:private subject-id "v2107-claim")

(def ^:private owned-ids
  (into [intent-id]
        (map #(UUID/fromString (format "00000000-0000-0000-0000-%012d" %))
             (range 21703 21711))))
(def ^:private subjects (into [subject-id] (map #(str subject-id "-" %) (range 1 9))))

(defn- config [root worker timeouts]
  (merge (transport/config subject-id timeouts)
  {:xtdb-config {:log [:local {:path (str root "/log")}]
                 :storage [:local {:path (str root "/storage")}]}
   :source-id source-id
   :worker-options {:worker-id worker
                    :poll-ms 25 :max-items 1
                    ;; The first source emits, then its entire process dies.
                    ;; The new host must reclaim, not immediately assume
                    ;; that the previous lease was unacquired.
                    :lease-millis 12000}
   :rules-context {}
   :live-options {:rules [{:when-topic :request
                           :expand (fn [_ change]
                                     [(select-keys change [:topic :id :change/kind])])}]
                  :source-options {:coalesce-window-ms 0
                                   :max-active-consumers 2
                                   :max-pending-puts-per-consumer 2}
                  :dispatch-options {:threads 1 :queue-size 2
                                     :on-overflow :throw}}}))

(defn- assembly-host! [root worker f]
  (let [ops (standard-operations)
        render (render-context ops)]
    (with-surfaced-application
      {:request-board
       [:main (rendered-operation-button render :request/claim
                                         "/operations/request/claim")]}
      (fn [{:keys [assembly]}]
        (let [handler
              (fn [_]
                (g/html-response
                 [:main (rendered-operation-button
                         render :request/claim "/operations/request/claim")]))
              timeouts (atom 0)
              started (host/start! assembly handler (config root worker timeouts))]
          (f started timeouts))))))

(defn- stable-query [node query]
  ;; XTDB 2.2.0-beta1 occasionally invalidates a SELECT * plan while the
  ;; outbox document adds lease/receipt fields. Retry ONLY that typed schema
  ;; replan conflict and cap retries; do not conceal unrelated query failures.
  (loop [remaining 8]
    (let [result (try {:value (xt/q node query)}
                      (catch Throwable e {:failure e}))]
      (if-let [error (:failure result)]
        (if (and (pos? remaining)
                 (= :prepared-query-out-of-date
                    (:xtdb.error/code (ex-data error))))
          (do (Thread/sleep 30) (recur (dec remaining)))
          (throw error))
        (:value result)))))

(defn- row [node id]
  (first (stable-query node
                       ["SELECT * FROM gesso_live_outbox WHERE _id = ?" id])))

(defn- intent-observation [row]
  ;; EDN-safe across JVM zones, including exact durable intent and lease IDs.
  (cond-> (into {} (remove (comp nil? val)) row)
    (:gesso.live.outbox/lease-until row)
    (update :gesso.live.outbox/lease-until #(str (.toInstant %)))))

(defn- publication-identity [observation]
  (dissoc observation :gesso.live.outbox/status :gesso.live.outbox/lease-id
          :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until
          :gesso.live.outbox/dispatch-receipt-id :gesso.live.outbox/dispatch-adapter))

(defn- domain [node]
  (first (stable-query node
                       ["SELECT * FROM requests WHERE _id = ?" subject-id])))

(defn- state-cut [node]
  {:domain (stable-query node "SELECT * FROM requests ORDER BY _id")
   :outbox (mapv intent-observation
                 (stable-query node "SELECT * FROM gesso_live_outbox ORDER BY _id"))})

(defn- owned [cut]
  (filterv #(= source-id (:gesso.live.outbox/source-id %)) (:outbox cut)))

(defn- foreign [cut]
  (filterv #(= other-source (:gesso.live.outbox/source-id %)) (:outbox cut)))

(defn- require! [pred reason details]
  (when-not pred (throw (ex-info reason details))))

(defn- eventually [pred]
  (loop [i 0]
    (cond (pred) true
          (>= i 1000) false
          :else (do (Thread/sleep 20) (recur (inc i))))))

(defn- verified-handler! [started]
  (require! (= 200 (:status ((:biff.ring/handler started) {:uri "/"})))
            "Canonical Gesso Ring handler failed" {}))

(defn- seed! [node]
  (let [primary (outbox/prepare!
                 {:intent-ids owned-ids :source-id source-id
                  :operation :request/claim :purpose :gesso.live/refresh}
                 (mapv (fn [id] {:topic :request :id id :change/kind :updated}) subjects))
        foreign (outbox/prepare!
                 {:intent-ids [foreign-id] :source-id other-source
                  :operation :request/claim :purpose :gesso.live/refresh}
                 [{:topic :request :id "other-source-only"}])]
    (xt/execute-tx node
                   (into (into (vec (:guard-ops primary)) (:guard-ops foreign))
                         [(into [:put-docs :requests]
                                (map (fn [id] {:xt/id id :status :claimed}) subjects))
                          (:tx-op primary) (:tx-op foreign)]))))

(defn- write-result! [file m]
  (spit file (pr-str (assoc m
                           :pid (.pid (java.lang.ProcessHandle/current))
                           :default-zone (str (java.time.ZoneId/systemDefault)))))
  (flush))

(def ^:private crash-context (atom {}))

(defn- crash! [root output]
  (let [intercepted? (atom false)]
    (with-redefs
      [acknowledgment/acknowledge-dispatch!
       (fn [node receipt]
         ;; Synchronous Live source emission has already completed, but no
         ;; acknowledgment CAS has executed. Explicitly witness the stream.
         (require! (compare-and-set! intercepted? false true)
                   "Acknowledgment called more than once" {})
         (let [{:keys [started samples timeouts reader slow]} @crash-context
               event (deref (:event reader) 4000 ::timeout)
               pending (row node intent-id)
               foreign-row (row node foreign-id)
               cut (state-cut node)
               physical (transport/sample! started samples)]
           (require! (and (= {:route 1 :source 1 :listener 2}
                             (select-keys physical [:route :source :listener]))
                          (= 1 @timeouts) (not (.isClosed ^Socket slow))
                          (pos? @(:frames reader)))
                     "Crash point did not retain stalled physical ownership" physical)
           (require! (and (= (set subjects) (set (map :xt/id (:domain cut))))
                          (= #{:claimed} (set (map :status (:domain cut))))
                          (= (set owned-ids) (set (map :xt/id (owned cut))))
                          (= {:leased 1 :pending 8}
                             (frequencies (map :gesso.live.outbox/status (owned cut))))
                          (= 10 (count (:outbox cut)))
                          (= [foreign-id] (mapv :xt/id (foreign cut))))
                     "Crash did not retain the declared backlog" cut)
           (require! (and (= subject-id (:id event))
                          (= :updated (:change/kind event))
                          (some? (:progression event)))
                     "Actual source acceptance was not observed" {:event event})
           (require! (and (= :leased (:gesso.live.outbox/status pending))
                          (uuid? (:gesso.live.outbox/lease-id pending))
                          (nil? (:gesso.live.outbox/dispatch-receipt-id pending))
                          (= :pending (:gesso.live.outbox/status foreign-row)))
                     "Source-accepted crash point not physically leased"
                     {:pending pending :foreign foreign-row})
           (write-result! output
                          {:phase :crash
                           :source-accepted? true
                           :pre-ack-status (:gesso.live.outbox/status pending)
                           :pre-ack-receipt (:gesso.live.outbox/dispatch-receipt-id
                                              pending)
                           :lease-id (:gesso.live.outbox/lease-id pending)
                           :intent (intent-observation pending)
                           :attempted-ack receipt
                           :logical-event (select-keys event
                                                       [:topic :id :change/kind])
                           :progression? (some? (:progression event))
                           :foreign-status (:gesso.live.outbox/status foreign-row)
                           :cut cut :physical-cut physical
                           :transport-maxima (transport/high-water samples)
                           :sample-count (count @samples)
                           :healthy-frames @(:frames reader) :write-timeouts @timeouts
                           :module-ids (host/module-ids)})
           ;; Neither host/stop! nor XTDB close nor JVM shutdown hooks run.
           (.halt (Runtime/getRuntime) 0)))]
      (assembly-host! root "before-hard-crash"
                      (fn [started timeouts]
                        (verified-handler! started)
                        (let [samples (atom [])]
                          (transport/with-reader!
                           started samples
                           (fn [reader]
                             (with-open [slow (Socket.)]
                               (require! (.startsWith (transport/slow-socket! slow (:port (get started host/listener-key)))
                                                     "HTTP/1.1 200")
                                         "Slow socket was not admitted" {})
                               (transport/await! started samples #(= 2 (:route %) (:source %) (:listener %)))
                               (transport/await! started samples #(and (= 1 @timeouts)
                                                                      (= 1 (:route %) (:source %))
                                                                      (= 2 (:listener %))))
                               (let [before @(:frames reader)]
                                 (transport/await! started samples (fn [_] (> @(:frames reader) before))))
                               (reset! crash-context {:started started :samples samples :timeouts timeouts
                                                      :reader reader :slow slow})
                               (seed! (:xtdb/connectable started))
                               ;; Hard halt in acknowledgment callback is required.
                               (Thread/sleep 20000)
                               (throw (ex-info "Worker failed to reach crash point"
                                               {:status (lifecycle/status (get started managed/handle-key))})))))))))))

(defn- recover! [root output]
  ;; Gate discovery before acquisition so the crash-time row is observed
  ;; even if the original lease expired during JVM startup.
  (let [original delivery/dispatch-acquired!
        discover discovery/discover-eligible!
        crash (edn/read-string (slurp (str root "/crash.edn")))
        crashed-lease (:lease-id crash)
        ready (promise)
        recovered (promise)]
    (with-redefs [discovery/discover-eligible!
                  (fn [& args]
                    (require! (true? (deref ready 25000 false))
                              "Recovery subscription not ready" {})
                    (apply discover args))
                  delivery/dispatch-acquired!
                  (fn [node system ctx acquisition source]
                    (if (not= intent-id (:intent-id acquisition))
                      (original node system ctx acquisition source)
                      (let [leased (row node intent-id)
                          before (intent-observation leased)
                          reason (try (acknowledgment/acknowledge-dispatch!
                                       node (:attempted-ack crash))
                                      nil
                                      (catch clojure.lang.ExceptionInfo error
                                        (select-keys (ex-data error) [:error/type :reason])))]
                      (require! (= {:error/type :gesso.live.outbox/invalid-acknowledgment
                                    :reason :stale-lease} reason)
                                "Old acknowledgment was not fenced" {:reason reason})
                      (require! (= leased (row node intent-id))
                                "Old acknowledgment modified successor lease" {})
                      (require! (and (= :reclaimed (:status acquisition))
                                     (= intent-id (:intent-id acquisition))
                                     (= (:lease-id acquisition) (:gesso.live.outbox/lease-id before))
                                     (= (:worker-id acquisition) (:gesso.live.outbox/lease-owner before))
                                     (= (publication-identity (:intent crash))
                                        (publication-identity before)))
                                "Successor acquired a different publication" {:lease before})
                      (let [result (original node system ctx acquisition source)]
                        (require! (= :dispatch-accepted (:status result))
                                  "Successor dispatch did not acknowledge" {:result result})
                        (deliver recovered {:lease before :receipt-id (:receipt-id result)
                                            :old-ack-refusal reason})
                        result))))]
      (assembly-host!
       root "after-hard-crash"
       (fn [started timeouts]
         (let [node (:xtdb/connectable started)
               system (:gesso.live/system started)
               handle (get started managed/handle-key)
               samples (atom [])]
           (try
             (verified-handler! started)
             (transport/with-reader!
              started samples
              (fn [reader]
             (let [old (row node intent-id)
                   foreign-row (row node foreign-id)
                   initial (state-cut node)]
               (require! (and (= (:cut crash) initial)
                              (= :claimed (:status (domain node)))
                              (= (:intent crash) (intent-observation old))
                              (= :leased (:gesso.live.outbox/status old))
                              (nil? (:gesso.live.outbox/dispatch-receipt-id old))
                              (= :pending (:gesso.live.outbox/status foreign-row)))
                         "Host did not reopen the crash-time persisted state"
                         {:old old :domain (domain node) :foreign foreign-row})
               (deliver ready true)
               (require! (eventually
                          #(do (transport/sample! started samples)
                               (= 9 (:total-dispatch-accepted (lifecycle/status handle)))))
                         "Reopened host did not finish recovered dispatch"
                         {:worker (lifecycle/status handle)})
               (let [event (deref (:event reader) 4000 ::timeout)
                     after (row node intent-id)
                     terminal (intent-observation after)
                     observed (deref recovered 5000 nil)
                     cut (state-cut node)
                     receipts (map :gesso.live.outbox/dispatch-receipt-id (owned cut))
                     leases (map :gesso.live.outbox/lease-id (owned cut))]
                 (require! (and (= (:domain initial) (:domain cut))
                                (= (foreign initial) (foreign cut))
                                (= 10 (count (:outbox cut)))
                                (= (mapv publication-identity (owned initial))
                                   (mapv publication-identity (owned cut)))
                                (= {:dispatch-accepted 9}
                                   (frequencies (map :gesso.live.outbox/status (owned cut))))
                                (= #{"after-hard-crash"}
                                   (set (map :gesso.live.outbox/lease-owner (owned cut))))
                                (= 9 (count (set receipts)) (count (set leases)))
                                (every? uuid? receipts) (every? uuid? leases))
                           "Recovered backlog changed durable identities" cut)
                 (require! (and (map? observed)
                                (= (:receipt-id observed) (:gesso.live.outbox/dispatch-receipt-id terminal))
                                (not= (get-in crash [:attempted-ack :receipt :receipt-id]) (:receipt-id observed))
                                (= (:lease observed)
                                   (-> terminal
                                       (assoc :gesso.live.outbox/status :leased)
                                       (dissoc :gesso.live.outbox/dispatch-receipt-id
                                               :gesso.live.outbox/dispatch-adapter))))
                           "Terminal receipt does not match the successor lease" {:terminal terminal})
                 (require! (and (= subject-id (:id event))
                                (some? (:progression event))
                                (uuid? crashed-lease)
                                (not= crashed-lease
                                      (:gesso.live.outbox/lease-id after))
                                (= "after-hard-crash"
                                   (:gesso.live.outbox/lease-owner after))
                                (uuid? (:gesso.live.outbox/dispatch-receipt-id after)))
                           "Reclaimed host work was not physically witnessed"
                           {:event event :after after :crashed-lease crashed-lease})
                 (let [before @(:frames reader)]
                   (transport/await! started samples #(and (= 1 (:route %) (:source %))
                                                            (> @(:frames reader) before))))
                 (require! (zero? @timeouts) "Healthy successor timed out" {})
                 (let [frames @(:frames reader)]
                   ((:close! reader))
                   (transport/cleanup! started samples)
                 (let [result {:phase :recover
                               :recovered? true
                               :initial-cut initial :cut cut
                               :healthy-frames frames :write-timeouts @timeouts
                               :transport-maxima (transport/high-water samples)
                               :sample-count (count @samples) :transport-cleanup? true
                               :prior-intent (intent-observation old)
                               :successor observed
                               :terminal terminal
                               :before-status (:gesso.live.outbox/status old)
                               :after-status (:gesso.live.outbox/status after)
                               :reclaimed? (and (not= crashed-lease
                                                      (:gesso.live.outbox/lease-id after))
                                                (= "after-hard-crash"
                                                   (:gesso.live.outbox/lease-owner after)))
                               :new-lease? (not= crashed-lease
                                                (:gesso.live.outbox/lease-id after))
                               :receipt? (uuid? (:gesso.live.outbox/dispatch-receipt-id
                                                 after))
                               :logical-event (select-keys event
                                                           [:topic :id :change/kind])
                               :progression? (some? (:progression event))
                               :foreign-status (:gesso.live.outbox/status
                                                (row node foreign-id))
                               :module-ids (host/module-ids)}]
                   (host/stop! started)
                   (require! (and ((:drained? (get started host/listener-key)))
                                  ((:drained? (get started host/sse-status-key))))
                             "Recovered host did not drain transport" {})
                   (require! (live/closed? system)
                             "Recovered host did not close Live" {})
                   (require! (try (xt/q node ["SELECT 1 AS x"]) false
                                  (catch Throwable _ true))
                             "Recovered host did not close XTDB" {})
                   (write-result! output result)))))))
             (finally
               (deliver ready true)
               (when-not (live/closed? system)
                 (host/stop! started))))))))))

(defn- verify! [root output]
  (assembly-host!
   root "terminal-verification"
   (fn [started timeouts]
     (let [node (:xtdb/connectable started)
           system (:gesso.live/system started)
           worker (get started managed/handle-key)
           samples (atom [])]
       (try
         (verified-handler! started)
         (require! (= :claimed (:status (domain node)))
                   "Domain write did not survive second restart" {})
         (require! (= :dispatch-accepted (:gesso.live.outbox/status
                                          (row node intent-id)))
                   "Terminal acknowledgment did not persist" {})
         (require! (= :pending (:gesso.live.outbox/status (row node foreign-id)))
                   "Foreign outbox source was modified" {})
         (require! (empty? (:candidates
                            (discovery/discover-eligible!
                             node {:source-id source-id})))
                   "Terminal owned intent reappeared in discovery" {})
         (require! (eventually #(>= (:cycles (lifecycle/status worker)) 1))
                   "Terminal host did not poll" {})
         (require! (and (zero? (:total-dispatch-accepted
                                 (lifecycle/status worker)))
                        (zero? (:total-processed (lifecycle/status worker))))
                   "Terminal intent replayed from third JVM" {})
         (let [terminal (intent-observation (row node intent-id))
               recovery (edn/read-string (slurp (str root "/recover.edn")))
               cut (state-cut node)
               _ (require! (and (= terminal (:terminal recovery)) (= cut (:cut recovery)))
                           "Terminal receipt or intent changed after reopening" {:terminal terminal})
               frames (transport/with-reader! started samples
                        (fn [reader]
                          (require! (not (realized? (:event reader))) "Unexpected terminal re-emission" {})
                          @(:frames reader)))
               _ (transport/cleanup! started samples)
               _ (require! (and (zero? @timeouts)
                                (zero? (:total-dispatch-accepted (lifecycle/status worker))))
                           "Unexpected terminal reader failure or resend" {})
               report {:phase :verify
                       :terminal terminal :cut cut
                       :healthy-frames frames :write-timeouts @timeouts
                       :transport-maxima (transport/high-water samples)
                       :sample-count (count @samples) :transport-cleanup? true
                       :verified? true
                       :status (:gesso.live.outbox/status (row node intent-id))
                       :foreign-status (:gesso.live.outbox/status
                                         (row node foreign-id))
                       :resends (:total-dispatch-accepted (lifecycle/status worker))
                       :module-ids (host/module-ids)}]
           (host/stop! started)
           (require! (and ((:drained? (get started host/listener-key)))
                          ((:drained? (get started host/sse-status-key))))
                     "Verification host failed to drain transport" {})
           (require! (live/closed? system)
                     "Verification host failed to close Live" {})
           (write-result! output report))
         (finally
           (when-not (live/closed? system)
             (host/stop! started))))))))

(defn -main [phase root output]
  (try
    (case phase
      "crash" (crash! root output)
      "recover" (recover! root output)
      "verify" (verify! root output)
      (throw (ex-info "Unknown host restart phase" {:phase phase})))
    (shutdown-agents)
    (catch Throwable ex
      (binding [*out* *err*] (.printStackTrace ex))
      (System/exit 2))))
