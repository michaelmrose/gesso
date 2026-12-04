(ns gesso.live.outbox.host-activation-failure-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.outbox.activation :as activation]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.claim-race-fixture :refer [mapping]]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.model.inductive-plan :as induction]
            [xtdb.node :as xtn])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- eventually [f]
  (loop [n 0]
    (cond (f) true
          (>= n 500) false
          :else (do (Thread/sleep 10) (recur (inc n))))))

(defn- failure [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- http-status [client listener]
  (.statusCode
   (.send client
          (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/")))
              (.timeout (Duration/ofSeconds 5))
              (.build))
          (HttpResponse$BodyHandlers/ofString))))

(defn- exercise-partial-activation-failure! [private?]
  (fixture/with-temp-dir
   (fn [root]
     (let [source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           admission (induction/build-inductive-mapped-admission! source)
           request-row {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
                        :request/location-id "l1"}
           member (fn [id] {:xt/id id :active true :revision 0 :created-at "t0" :updated-at "t0"})
           seed [[:put-docs :requests request-row]
                 [:put-docs :memberships (member "helper-1") (member "helper-2")]]
           operations {:request/claim (fixture/trusted-operation :request/claim
                                          {:published-change-topics #{:request :request-assignment}})}
           surface [:main (fixture/rendered-operation-button
                            (fixture/render-context operations) :request/claim "/operations/request/claim")]
           events (atom [])
           contexts (atom [])
           config {:xtdb-config {:log [:local {:path (str root "/log")}]
                                 :storage [:local {:path (str root "/storage")}]}
                   :source-id "v3125-activation-failure"
                   :rules-context {} :live-options {} :http-jdk {}
                   :stop-timeout-ms 1000
                   :worker-options {:worker-id "activation-failure" :poll-ms 20}
                   :assembled-publication mapping
                   :mapped-writer-policy {:admission admission :initializer seed
                                          :observe! #(swap! events conj (:kind %))}}
           render (fn [ctx] (swap! contexts conj ctx) (g/html-response surface))]
       (fixture/with-surfaced-application
         {:operations operations :route-capabilities (fixture/route-capabilities operations)
          :rendered-surfaces {:board surface}}
         (fn [{:keys [assembly]}]
           (is (some? assembly))
           (let [client (HttpClient/newHttpClient)
                 system* (atom nil)
                 entered (promise)
                 release (promise)
                 writer* (atom nil)
                 cleanup* (atom nil)
                 unexpectedly-started* (atom nil)
                 original-owner activation/new-owner
                 invoke-var #'xtdb/invoke-admitted-xtdb-api!
                 original-invoke @invoke-var
                 ops [[:put-docs :requests (assoc request-row :status :claimed)]]
                 check! (fn [system]
                          (reset! system* system)
                          (let [node (:xtdb/connectable system)
                                worker (get system managed/handle-key)]
                            (is (= [request-row] (xtdb/q node "SELECT * FROM requests")))
                            (is (eventually #(= :waiting-for-activation (:status (lifecycle/status worker)))))
                            (is (zero? (:cycles (lifecycle/status worker))))
                            (reset! writer* (future (failure #(xtdb/execute-tx! node ops))))
                            (is (true? (deref entered 10000 false))))
                          true)]
             (try
               (let [error (with-redefs-fn
                             {invoke-var (fn [api operation node entry tx-ops opts]
                                           (when (= ops tx-ops)
                                             (deliver entered true)
                                             (when-not (true? (deref release 20000 false))
                                               (throw (ex-info "Held writer timed out" {}))))
                                           (original-invoke api operation node entry tx-ops opts))
                              #'activation/new-owner
                              (fn []
                                (let [{:keys [activate! retire!] :as owner} (original-owner)]
                                  (assoc owner :activate!
                                         (fn [generation]
                                           ;; Ring is already prepared; the actual
                                           ;; activation owner must reject retirement.
                                           (let [system @system*]
                                             (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
                                             (is (= 503 (http-status client (get system host/listener-key))))
                                             (is (empty? @contexts))
                                             (is (= :open (:phase (xtdb/owned-submission-policy-state
                                                                  (:node generation) (:token generation))))))
                                           (retire!)
                                           (activate! generation)))))}
                             #(failure (fn []
                                         (let [selected (assoc config :pre-traffic-check! check!)]
                                           (if private?
                                             (let [owner (host/install-private! assembly render selected)]
                                               (is (identical? owner @system*))
                                               (is (= 503 (http-status client (get owner host/listener-key))))
                                               (host/activate-private-for-probe! owner (constantly true))
                                               (reset! unexpectedly-started* owner))
                                             (reset! unexpectedly-started*
                                                     (host/start! assembly render selected)))))))
                     data (ex-data error)
                     _ (reset! cleanup* (:cleanup/stop! data))
                     system @system*
                     node (:xtdb/connectable system)
                     worker (get system managed/handle-key)
                     token (xtdb/current-submission-policy-token node)]
                 (is (= :gesso.live.outbox/host-cleanup-blocked (:error/type data)))
                 (is (= :activation-generation-not-current (:reason (ex-data (ex-cause error)))))
                 (is (= [:owned-submission-drain-timeout]
                        (mapv #(-> % ex-data :reason) (.getSuppressed error))))
                 (is (fn? @cleanup*))
                 (is (nil? @unexpectedly-started*))
                 (is (= :stopped (:status (lifecycle/status worker))))
                 (is (zero? (:cycles (lifecycle/status worker))))
                 (is (live/closed? (:gesso.live/system system)))
                 (is ((:drained? (get system host/listener-key))))
                 (is (thrown? java.io.IOException
                              (http-status client (get system host/listener-key))))
                 (when private?
                   (is (= :private-activation-owner-not-current
                          (:reason (ex-data (failure #(host/activate-private-for-probe! system (constantly true))))))))
                 (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
                 (is (= {:phase :fenced :in-flight 1} (xtdb/owned-submission-policy-state node token)))
                 (is (= :owned-submission-fenced
                        (:reason (ex-data (failure #(xtdb/execute-tx! node ops))))))
                 (is (= [request-row] (xtdb/q node "SELECT * FROM requests")))
                 ;; Retry cleanup while the exact writer is still outstanding.
                 (is (= :owned-submission-drain-timeout
                        (:reason (ex-data (failure @cleanup*)))))
                 (let [calls (atom 0)
                       competing (with-redefs [xtn/start-node
                                               (fn [& _]
                                                 (swap! calls inc)
                                                 (throw (ex-info "Unexpected second provider acquisition" {})))]
                                   (failure #(host/start! assembly render config)))]
                   (is (= :gesso.live.outbox/checked-startup-failed (:error/type (ex-data competing))))
                   (is (= :drained (:rollback/status (ex-data competing))))
                   (is (some #{:local-provider-owner-outstanding}
                             (keep #(-> % ex-data :reason)
                                   (take-while some? (iterate ex-cause competing)))))
                   (is (zero? @calls)))
                 (is (identical? token (xtdb/current-submission-policy-token node)))
                 (is (= {:phase :fenced :in-flight 1} (xtdb/owned-submission-policy-state node token)))
                 (is (= [request-row] (xtdb/q node "SELECT * FROM requests")))
                 (deliver release true)
                 (is (= :submission-policy-refused (:reason (ex-data (deref @writer* 20000 nil)))))
                 (@cleanup*)
                 (reset! cleanup* nil)
                 (is (nil? (xtdb/current-submission-policy-token node)))
                 (is (thrown? Exception (xtdb/q node "SELECT 1")))
                 (let [started (if private?
                                 (host/install-private! assembly render (assoc config :pre-traffic-check! (constantly true)))
                                 (host/start! assembly render config))]
                   (try
                     (when private?
                       (is (= 503 (http-status client (get started host/listener-key))))
                       (is (true? (host/activate-private-for-probe! started (constantly true))))
                       (is (= :private-activation-owner-not-current
                              (:reason (ex-data (failure #(host/activate-private-for-probe! system (constantly true))))))))
                     (is (= 200 (http-status client (get started host/listener-key))))
                     (is (= 1 (count @contexts)))
                     (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
                     (is (zero? (:cycles (lifecycle/status worker))))
                     (is (eventually #(pos? (:cycles (lifecycle/status (get started managed/handle-key))))))
                     (is (= [request-row] (xtdb/q (:xtdb/connectable started) "SELECT * FROM requests")))
                     (is (= [:manifest :initializer] @events))
                     (is (not (identical? token (xtdb/current-submission-policy-token (:xtdb/connectable started)))))
                     (finally (host/stop! started)))))
               (finally
                 (deliver release true)
                 (when @writer* (deref @writer* 20000 nil))
                 (when @cleanup* (@cleanup*))
                 (when @unexpectedly-started* (host/stop! @unexpectedly-started*)))))))))))

(deftest partial-activation-failure-fences-traffic-and-retries-writer-cleanup
  (exercise-partial-activation-failure! false))

(deftest private-activation-failure-fences-traffic-and-retries-writer-cleanup
  (exercise-partial-activation-failure! true))
