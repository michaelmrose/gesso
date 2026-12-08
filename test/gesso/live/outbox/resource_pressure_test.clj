(ns gesso.live.outbox.resource-pressure-test
  "Selected single-node limits, not a general throughput or heap bound."
  (:require [clojure.test :refer [deftest is]]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.core :as live]
            [gesso.live.dispatch :as dispatch]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.source :as source]
            [manifold.stream :as stream]
            [xtdb.api :as xt]
            [gesso.live.outbox.physical-fixture :as physical])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.util.concurrent CountDownLatch TimeUnit]))

(defn- eventually [f]
  (loop [n 0]
    (cond (f) true
          (>= n 500) false
          :else (do (Thread/sleep 20) (recur (inc n))))))
(defn- change [id] {:topic :request :id id :change/kind :updated})
(defn- expand-change [_ c] [(select-keys c [:topic :id :change/kind])])
(defn- hold! [entered release]
  (deliver entered (Thread/currentThread))
  (when-not (.await ^CountDownLatch release 30 TimeUnit/SECONDS)
    (throw (ex-info "Pressure hold expired" {}))))
(defn- failure [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))
(defn- http-get [client base token body-handler]
  (let [b (-> (HttpRequest/newBuilder (URI/create (str base "/pressure-events")))
              (.timeout (Duration/ofSeconds 5)))]
    (when token (.header b "authorization" token))
    (.send client (.build b) body-handler)))

(deftest bounded-async-pressure-preserves-commit-and-authorization
  (let [entered (promise) release (CountDownLatch. 1) error (promise)
        authorizations (atom [])
        ops (fixture/standard-operations)
        surface [:main (fixture/rendered-operation-button (fixture/render-context ops)
                              :request/claim "/operations/request/claim")]
        ;; Declare limits before host startup.
        config {:xtdb-config {} :source-id "gesso/pressure" :rules-context {} :http-jdk {}
                :worker-options {:worker-id "pressure-host" :poll-ms 20 :max-items 1}
                :live-options
                {:rules [{:when-topic :request
                          :expand (fn [ctx c]
                                    (when (= "held" (:id c)) (hold! entered release))
                                    (expand-change ctx c))}]
                 :source-options {:coalesce-window-ms 0 :max-active-consumers 1
                                  :max-pending-puts-per-consumer 1 :max-recorded-errors 4}
                 :dispatch-options {:threads 1 :queue-size 2 :on-overflow :throw
                                    :on-error (fn [e _]
                                                (deliver error {:cause (ex-cause e)
                                                                :interrupted? (.isInterrupted (Thread/currentThread))}))}}
                :authorized-sse {:path "/pressure-events" :max-connections 2
                                 :max-pending-authorizations 2
                                 :sse-options {:keepalive-ms 25 :frame-write-timeout-ms 1000}
                                 :authorize-subscription
                                 (fn [req]
                                   (let [token (get-in req [:headers "authorization"])]
                                     (swap! authorizations conj token)
                                     (when (= "allowed" token) {:topic :request :id "overflow"})))}}]
    (fixture/with-surfaced-application
      {:request-board surface}
      (fn [{:keys [assembly]}]
        (let [started (host/start! assembly (fn [_] (g/html-response surface)) config)
              sys (:gesso.live/system started) src (:source sys) dispatcher (:dispatcher sys)
              node (:xtdb/connectable started) route (get started host/sse-status-key)
              listener (get started host/listener-key) base (:base-url listener)
              slow (source/changes src)
              commit! (fn [id]
                        (live/transact-and-notify! sys {:xtdb/connectable node}
                          {:tx-ops [[:put-docs :pressure_rows {:xt/id id :status :committed}]]
                           :change (change id) :emit :async}))]
          (try
            (with-open [client (HttpClient/newHttpClient)]
              (live/emit! sys (change "initial"))
              (is (= 1 (:pending-consumer-put-count (source/stats src))))
              (is (= :submitted (:status (live/submit-expanded! sys {} (change "held")))))
              (let [worker (deref entered 5000 nil)]
                (is (instance? Thread worker))
                (doseq [id ["queued-1" "queued-2"]]
                  (is (= :submitted (get-in (commit! id) [:emit-results 0 :status]))))
                (is (= {:queue-size 2 :queue-capacity 2 :threads 1}
                       (select-keys (dispatch/stats dispatcher) [:queue-size :queue-capacity :threads])))
                (let [e (failure #(commit! "overflow"))]
                  (is (live/post-commit-delivery-failure? e))
                  (is (= :committed (:commit/status (ex-data e))))
                  (is (= 2 (:queue-capacity (ex-data (ex-cause e)))))
                  (is (= #{"queued-1" "queued-2" "overflow"}
                         (set (map :xt/id (xt/q node "SELECT * FROM pressure_rows"))))))
                (is (= 2 (:queue-size (dispatch/stats dispatcher))))
                (is (= 403 (.statusCode (http-get client base nil (HttpResponse$BodyHandlers/ofString)))))
                (let [r (http-get client base "allowed" (HttpResponse$BodyHandlers/ofString))]
                  (is (= 503 (.statusCode r)))
                  (is (= "Live source capacity reached" (.body r))))
                (is (= [nil "allowed"] @authorizations))
                (is (zero? ((:occupied-count route))))
                (is (zero? ((:pending-authorization-count route))))
                (is (= 1 (:active-consumer-count (source/stats src))))
                (is (= 1 (:consumer-capacity-rejection-count (source/stats src))))
                (when worker (.interrupt ^Thread worker))
                (let [e (deref error 5000 nil)]
                  (is (instance? InterruptedException (:cause e)))
                  (is (true? (:interrupted? e))))
                (is (eventually #(and (zero? (:queue-size (dispatch/stats dispatcher)))
                                      (= 3 (:accepted-count (source/stats src))))))
                (is (= 1 (:error-count (dispatch/stats dispatcher))))
                (is (stream/closed? slow))
                (is (= 1 (:slow-consumer-retire-count (source/stats src))))
                (is (zero? (:pending-consumer-put-count (source/stats src))))
                (is (= 403 (.statusCode (http-get client base nil (HttpResponse$BodyHandlers/ofString)))))
                (let [r (http-get client base "allowed" (HttpResponse$BodyHandlers/ofInputStream))]
                  (with-open [body (.body r)]
                    (is (= 200 (.statusCode r)))
                    (is (= 1 ((:occupied-count route))))
                    (is (not= -1 (.read body)))
                    (is (= #{{:xt/id "overflow" :status :committed}}
                           (set (xt/q node "SELECT * FROM pressure_rows WHERE _id = 'overflow'"))))))
                (is (= [nil "allowed" nil "allowed"] @authorizations))))
            (finally (.countDown release) (stream/close! slow) (host/stop! started)))
          (is ((:drained? route)))
          (is ((:drained? listener)))
          (is (live/closed? sys))
          (is (dispatch/closed? dispatcher))
          (is (zero? (:queue-size (dispatch/stats dispatcher))))
          (is (every? #(not (.isAlive ^Thread %)) (:workers dispatcher)))
          (is (zero? (:active-consumer-count (source/stats src)))))))))

(deftest interrupted-durable-worker-requires-explicit-lease-recovery
  (let [entered (promise) release (CountDownLatch. 1)
        source-id "gesso/pressure-worker" id (random-uuid) calls (atom 0)
        sys (live/create {:rules [{:when-topic :request
                                   :expand (fn [ctx c]
                                             (when (= 1 (swap! calls inc)) (hold! entered release))
                                             (expand-change ctx c))}]
                          :source-options {:coalesce-window-ms 0 :max-active-consumers 1
                                           :max-pending-puts-per-consumer 1}
                          :dispatch-options {:threads 1 :queue-size 2 :on-overflow :throw}})]
    (try
      (with-open [node (physical/start-outbox-node!)]
        (let [plan (outbox/prepare! {:intent-ids [id] :source-id source-id
                                     :operation :request/claim :purpose :gesso.live/refresh}
                                    [(change "durable")])
              _ (xt/execute-tx node (into (vec (:guard-ops plan))
                                          [[:put-docs :requests {:xt/id "durable" :status :claimed}]
                                           (:tx-op plan)]))
              row #(first (xt/q node ["SELECT * FROM gesso_live_outbox WHERE _id = ?" id]))
              tap (source/changes (:source sys))
              handle (lifecycle/start! node sys {} source-id
                                        {:worker-id "interrupted" :lease-millis 1500
                                         :max-items 1 :poll-ms 20})]
          (try
            (let [worker (deref entered 10000 nil) prior (row)]
              (is (instance? Thread worker))
              (is (= :leased (:gesso.live.outbox/status prior)))
              (is (= "interrupted" (:gesso.live.outbox/lease-owner prior)))
              (when worker (.interrupt ^Thread worker))
              (is (eventually #(= :failed (:status (lifecycle/status handle)))))
              (is (= :failed (:outcome (lifecycle/stop! handle 5000))))
              (let [f (:failure (lifecycle/status handle)) observed (lifecycle/inspect-failure! handle)]
                (is (= :delivery (:phase f)))
                (is (= :unknown (:source-acceptance f)))
                (is (= id (get-in f [:in-flight :intent-id])))
                (is (= (:gesso.live.outbox/lease-id prior) (get-in f [:in-flight :lease-id])))
                (is (= :same-lease-active (:status observed)))
                (is (= :leased (:observed-status observed))))
              (is (= prior (row)))
              (is (zero? (:accepted-count (source/stats (:source sys)))))
              (is (= 1 @calls))
              (let [read (stream/take! tap)
                    successor (lifecycle/restart-with-redelivery! handle
                                {:worker-id "recovery" :lease-millis 10000 :max-items 1 :poll-ms 20})]
                (is (= :at-least-once-invalidation (:recovery-mode successor)))
                (is (eventually #(= :dispatch-accepted (:gesso.live.outbox/status (row)))))
                (is (= "durable" (:id (deref read 5000 nil))))
                (is (= "recovery" (:gesso.live.outbox/lease-owner (row))))
                (is (not= (:gesso.live.outbox/lease-id prior) (:gesso.live.outbox/lease-id (row))))
                (is (uuid? (:gesso.live.outbox/dispatch-receipt-id (row))))
                (is (= 2 @calls))
                (is (= [{:xt/id "durable" :status :claimed}] (xt/q node "SELECT * FROM requests")))
                (is (= :drained (:successor-outcome (lifecycle/stop! handle 5000))))))
            (finally (.countDown release) (lifecycle/retire! handle 5000) (stream/close! tap)))))
      (finally (live/close! sys)))
    (is (zero? (:active-consumer-count (source/stats (:source sys)))))
    (is (zero? (:pending-consumer-put-count (source/stats (:source sys)))))))
