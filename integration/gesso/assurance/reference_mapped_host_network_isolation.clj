(ns gesso.assurance.reference-mapped-host-network-isolation
  "Opt-in Linux deployment experiment. The outside observer supplies a
   reserved loopback port, then probes it and the fixed HTTP ingress while
   this mapped host is live."
  (:require [clojure.java.io :as io]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.claim-race-fixture :refer [mapping]]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.history-coverage :as audit]
            [gesso.live.outbox.host :as host]
            [gesso.model.inductive-plan :as induction])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.file Files StandardCopyOption]
           [java.time Duration]))

(defn- netns []
  (str (Files/readSymbolicLink (.toPath (io/file "/proc/self/ns/net")))))

(defn- publish! [dir name content]
  (let [tmp (io/file dir (str name ".tmp")) target (io/file dir name)]
    (spit tmp content)
    (Files/move (.toPath tmp) (.toPath target)
                (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE]))))

(defn- require! [condition reason]
  (when-not condition (throw (ex-info "Network isolation probe failed" {:reason reason}))))

(defn- wait-for-observer! [dir]
  (let [file (io/file dir "proceed") deadline (+ (System/nanoTime) 30000000000)]
    (loop []
      (cond (.isFile file) (require! (= "outside-refused" (slurp file)) :invalid-observer-signal)
            (>= (System/nanoTime) deadline) (require! false :observer-timeout)
            :else (do (Thread/sleep 50) (recur))))))

(defn- observe [started admission]
  (let [node (:xtdb/connectable started)
        client (HttpClient/newHttpClient)
        request (-> (HttpRequest/newBuilder
                      (URI/create (str (:base-url (get started host/listener-key)) "/")))
                    (.timeout (Duration/ofSeconds 5)) (.build))]
    {:port (.getServerPort ^xtdb.api.Xtdb node)
     :flight-port (.getFlightSqlPort ^xtdb.api.Xtdb node)
     :http (.statusCode (.send client request (HttpResponse$BodyHandlers/ofString)))
     :rows (xtdb/q node "SELECT * FROM requests")
     :steps (:steps (audit/audit! node admission 16))}))

(defn run! [dir port]
  (let [source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admission (induction/build-inductive-mapped-admission! source)
        row {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
             :request/location-id "l1"}
        member (fn [id] {:xt/id id :active true :revision 0 :created-at "t0" :updated-at "t0"})
        seed [[:put-docs :requests row]
              [:put-docs :memberships (member "helper-1") (member "helper-2")]]
        operations {:request/claim (fixture/trusted-operation :request/claim
                                       {:published-change-topics #{:request :request-assignment}})}
        surface [:main {:id "mapped-host-ingress-probe"}
                 (fixture/rendered-operation-button
                        (fixture/render-context operations) :request/claim "/operations/request/claim")]
        config {:xtdb-config {:server {:port port}
                              :indexer {:rows-per-block 1}
                              :log [:local {:path (str dir "/log")}]
                              :storage [:local {:path (str dir "/storage")}]}
                :source-id "network-isolation-probe" :rules-context {} :live-options {}
                :http-jdk {:host "127.0.0.1"} :worker-options {:worker-id "network-isolation" :poll-ms 60000}
                :assembled-publication mapping
                :mapped-writer-policy {:admission admission :initializer seed :observe! (constantly nil)}}]
    (fixture/with-surfaced-application
      {:operations operations :route-capabilities (fixture/route-capabilities operations)
       :rendered-surfaces {:board surface}}
      (fn [{:keys [assembly]}]
        (require! assembly :assembly-refused)
        (let [started (host/start! assembly (fn [_] (g/html-response surface)) config)]
          (try
            (let [before (observe started admission)]
              (require! (= {:port port :flight-port -1 :http 200 :rows [row] :steps []} before)
                        :initial-observation-mismatch)
              (let [http-port (:port (get started host/listener-key))]
                (require! (and (integer? http-port) (pos? http-port) (not= port http-port))
                          :invalid-http-ingress-target)
                (publish! dir "ready" (str (netns) "\n" http-port)))
              (wait-for-observer! dir)
              (require! (= before (observe started admission)) :outside-probe-changed-state))
            (finally (host/stop! started))))))))

(defn -main [dir port]
  (try (run! dir (Integer/parseInt port))
       (publish! dir "passed" "mapped-host-state-unchanged")
       (finally (shutdown-agents))))
