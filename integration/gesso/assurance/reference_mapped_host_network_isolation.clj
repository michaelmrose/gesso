(ns gesso.assurance.reference-mapped-host-network-isolation
  "Opt-in Linux deployment experiment. The outside observer supplies a
   reserved loopback port, then probes it and the fixed HTTP ingress while
   this mapped host is live."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.claim-race-fixture :refer [mapping]]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.history-coverage :as audit]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.physical-correspondence :as correspondence]
            [gesso.model.inductive-plan :as induction]
            [xtdb.node :as xtn])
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

(defn- retained-root! [node admission]
  (let [{:keys [source-id manifest-tx-id initialization-tx-id system-time
                initialization-fingerprint manifest-envelope initialization-envelope]}
        (correspondence/initialization-observation node admission)
        transactions (xtdb/q node "SELECT _id, committed FROM xt.txs ORDER BY _id")]
    (require! (and (= "network-isolation-probe" source-id)
                   (= :matched manifest-envelope initialization-envelope)
                   (integer? manifest-tx-id) (integer? initialization-tx-id)
                   (< manifest-tx-id initialization-tx-id) (some? system-time)
                   (string? initialization-fingerprint)
                   (= [{:xt/id manifest-tx-id :committed true}
                       {:xt/id initialization-tx-id :committed true}] transactions))
              :invalid-retained-root)
    ;; Stable scalar observations from actual activation and retained ledger.
    [source-id manifest-tx-id initialization-tx-id (str system-time)
     initialization-fingerprint transactions]))

(defn- require-incompatible-startup! [assembly handler config events]
  (let [error (try
                (let [started (host/start! assembly handler config)]
                  (host/stop! started)
                  nil)
                (catch clojure.lang.ExceptionInfo e e))]
    (require! (and (= :gesso.live.outbox/checked-startup-failed
                      (:error/type (ex-data error)))
                   (= :drained (:rollback/status (ex-data error)))
                   (some #(= :initialization-evidence-mismatch (:reason (ex-data %)))
                         (take-while some? (iterate ex-cause error)))
                   (empty? @events))
              :incompatible-initializer-not-refused)))

(defn run! [dir port mode directory-identities network-namespace standard-io]
  (let [source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admission (induction/build-inductive-mapped-admission! source)
        row {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
             :request/location-id "l1"}
        member (fn [id] {:xt/id id :active true :revision 0 :created-at "t0" :updated-at "t0"})
        seed [[:put-docs :requests row]
              [:put-docs :memberships (member "helper-1") (member "helper-2")]]
        ;; An admissible abstract constructor with a different physical seed
        ;; must not be allowed to take over the retained initialization.
        changed-seed (assoc-in seed [0 2 :created-at] "other-owner-seed")
        _ (require! (not= (:initialization-fingerprint (induction/check-mapped-initialization! admission seed))
                          (:initialization-fingerprint (induction/check-mapped-initialization! admission changed-seed)))
                    :initializer-negative-control-not-distinct)
        events (atom [])
        operations {:request/claim (fixture/trusted-operation :request/claim
                                       {:published-change-topics #{:request :request-assignment}})}
        surface [:main {:id "mapped-host-ingress-probe"}
                 (fixture/rendered-operation-button
                        (fixture/render-context operations) :request/claim "/operations/request/claim")]
        config {:xtdb-config {:server {:port port}
                              :indexer {:rows-per-block 1}
                              :log [:local {:path (str dir "/log")}]
                              :storage [:local {:path (str dir "/storage")}]}
                :local-custody {:root dir :uid 65533 :gid 65533
                                :directory-identities directory-identities
                                :network-namespace network-namespace
                                :standard-io standard-io}
                :source-id "network-isolation-probe" :rules-context {} :live-options {}
                :http-jdk {:host "127.0.0.1"} :worker-options {:worker-id "network-isolation" :poll-ms 60000}
                :assembled-publication mapping
                :mapped-writer-policy {:admission admission :initializer (if (= mode "incompatible") changed-seed seed)
                                       :observe! #(swap! events conj (:kind %))}}]
    (fixture/with-surfaced-application
      {:operations operations :route-capabilities (fixture/route-capabilities operations)
       :rendered-surfaces {:board surface}}
      (fn [{:keys [assembly]}]
        (require! assembly :assembly-refused)
        (let [handler (fn [_] (g/html-response surface))]
          (when (= mode "retained")
            (let [calls (atom 0)]
              (doseq [[candidate expected]
                      [[(assoc-in config [:local-custody :uid] 65534) :local-custody-process-mismatch]
                       [(assoc-in config [:xtdb-config :storage] [:local {:path (str dir "/log")}])
                        :local-custody-provider-mismatch]
                       [(update-in config [:local-custody :directory-identities :storage 0] bit-xor 1)
                        :local-custody-directory-identity-mismatch]]]
                (let [error (with-redefs [xtn/start-node (fn [& _] (swap! calls inc)
                                                         (throw (ex-info "Unexpected acquisition" {})))]
                              (try (host/start! assembly handler candidate) nil
                                   (catch clojure.lang.ExceptionInfo e e)))]
                  (require! (some #(= expected (:reason (ex-data %)))
                                  (take-while some? (iterate ex-cause error)))
                            :local-custody-negative-control-failed)))
              (require! (zero? @calls) :local-custody-acquired-provider)))
          (cond
            (#{"unconfined" "wrong-namespace" "extra-interface" "down-loopback" "inherited-socket" "inherited-file" "inherited-read-file" "inherited-pipe" "inherited-device" "inherited-directory" "wrong-output" "replaced-directory"} mode)
            (let [expected (case mode
                             "unconfined" :local-custody-confinement-mismatch
                             "wrong-namespace" :local-custody-network-namespace-mismatch
                             "inherited-socket" :local-custody-open-socket
                             "inherited-file" :local-custody-extra-writable-file
                             "inherited-read-file" :local-custody-extra-regular-file-authority
                             "inherited-pipe" :local-custody-extra-special-handle
                             "inherited-device" :local-custody-extra-special-handle
                             "inherited-directory" :local-custody-extra-directory-handle
                             "wrong-output" :local-custody-standard-io-mismatch
                             "replaced-directory" :local-custody-directory-identity-mismatch
                             :local-custody-network-topology-mismatch)
                  calls (atom 0)
                  error (with-redefs [xtn/start-node (fn [& _] (swap! calls inc)
                                                       (throw (ex-info "Unexpected acquisition" {})))]
                          (try (host/start! assembly handler config) nil
                               (catch clojure.lang.ExceptionInfo e e)))]
              (require! (and (zero? @calls) (empty? @events)
                             (some #(= expected (:reason (ex-data %)))
                                   (take-while some? (iterate ex-cause error))))
                        :incompatible-custody-startup-not-refused)
              (publish! dir "refused" (name expected)))
            (= mode "incompatible")
            (do (require-incompatible-startup! assembly handler config events)
                (publish! dir "refused" "initialization-evidence-mismatch"))
            :else
            (let [started (host/start! assembly handler config)]
              (try
                (let [before (observe started admission)
                      node (:xtdb/connectable started)
                      root (retained-root! node admission)
                      binding (host/read-local-store-binding! started)
                      expected-network {:uid 65533 :gid 65533 :network-namespace network-namespace
                                        :confinement :matched :topology :loopback-only
                                        :external-exclusion :not-established}]
                  (require! (= expected-network (:active-network binding)) :active-network-observation-mismatch)
                  (require! (= {:port port :flight-port -1 :http 200 :rows [row] :steps []} before)
                            :initial-observation-mismatch)
                  (require! (= (if (= mode "fresh") [:manifest :initializer] []) @events)
                            :unexpected-initialization-submission)
                  (let [http-port (:port (get started host/listener-key))]
                    (require! (and (integer? http-port) (pos? http-port) (not= port http-port))
                              :invalid-http-ingress-target)
                    (publish! dir "root-observation" (pr-str root))
                    (publish! dir "ready" (str (netns) "\n" http-port)))
                  (wait-for-observer! dir)
                  (require! (and (= before (observe started admission))
                                 (= binding (host/read-local-store-binding! started))
                                 (= root (retained-root! node admission)))
                            :outside-probe-changed-state))
                (finally (host/stop! started)))
              (publish! dir "passed" "mapped-host-state-unchanged"))))))))

(defn -main [dir port mode identities-edn standard-io-edn network-namespace]
  (try (require! (#{"unconfined" "wrong-namespace" "extra-interface" "down-loopback" "inherited-socket" "inherited-file" "inherited-read-file" "inherited-pipe" "inherited-device" "inherited-directory" "wrong-output" "fresh" "incompatible" "retained" "replaced-directory"} mode) :unknown-startup-mode)
       (run! dir (Integer/parseInt port) mode (edn/read-string identities-edn) network-namespace (edn/read-string standard-io-edn))
       (finally (shutdown-agents))))
