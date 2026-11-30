(ns gesso.assurance.example.reservation-installed-test
  "Selected installed HTTP/XTDB lifecycle; no browser execution or certificate."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.example.reservation-transition :as transition]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.choreo.identity :as identity]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.ui :as ui]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]))

(defn- read-slot! [ctx id]
  (let [{:keys [rows basis]} (frontier/q-with-basis! ctx
                              ["SELECT * FROM gesso_v1494_reservation_slots WHERE _id = ?" id])]
    (when-not (= 1 (count rows)) (throw (ex-info "Expected one slot" {})))
    {:row (first rows) :basis basis :state (physical/physical->abstract (first rows))}))

(deftest installed-reserve-release-preserves-original-frame
  (fixture/with-temp-dir
   (fn [dir]
     (let [slot "s1" calls (atom []) caps (atom nil)
           original (reservation/describe!)
           catalog (:catalog original)
           graph (dependency/build-application-dependency-graph! catalog)
           closure (dependency/check-application-dependencies! catalog graph)
           allowed? #(= "test-token" (get-in % [:headers "x-gesso-proving-csrf"]))
           executor (fn [op]
                      (fn [{:keys [ctx arguments]}]
                        (when-not (= {:slot-id slot} arguments)
                          (throw (ex-info "Unexpected slot locator" {})))
                        (swap! calls conj op)
                        (let [result (physical/execute-slot! ctx slot op :durable-outbox)
                              {:keys [state basis]} (read-slot! (:ctx result) slot)]
                          (when-not (= :committed (:commit/status result))
                            (throw (ex-info "Missing commit" {})))
                          {:resolution :confirmed :outcome op
                           :authoritative (protocol/authoritative {:presence :present :basis basis :projection state})})))
           inputs {:executors (into {} (map (fn [op] [op (executor op)])) (:operation-ids original))
                   :principal-fn #(when (allowed? %) fixture/trusted-principal)
                   :authorized? (fn [ctx id] (and (= slot id) (allowed? ctx)))
                   :query (fn [ctx id] (assoc (read-slot! ctx id) :slot-id id :csrf "test-token"
                                             :permitted-operations (:operation-ids original)))
                   :render (fn [{:keys [slot-id state] :as observed}]
                             (let [ctx (ui/with-optimistic-operation-capabilities {} @caps)]
                               (into [:section {:id (reservation/target-id slot-id)}
                                      [:span (name (:slot/status state))]]
                                     (keep #(view/operation-control ctx % observed) (:operation-ids original)))))}
           {:keys [backbone capabilities]} (reservation/prepare-backbone! inputs)
           _ (reset! caps capabilities)
           artifact (fixture/child-path dir "reservation.js")
           _ (fixture/record-artifact! backbone artifact)
           {:keys [assembly]} (reservation/prepare! (assoc inputs :artifact-path artifact))
           system (host/start! assembly (constantly {:status 404 :body "Not found"})
                               {:xtdb-config {} :source-id physical/outbox-source-id :rules-context {}
                                :worker-options {:worker-id "reservation-installed" :poll-ms 20}
                                :live-options {:rules [{:when-topic :gesso-proving-reservation
                                                        :expand (fn [_ change] [(select-keys change [:topic :id])])}]}
                                :pre-traffic-check! (fn [s]
                                                      (let [ctx {:biff.xtdb/node (:xtdb/connectable s)}]
                                                        (= :committed (:commit/status (physical/initialize-slot! ctx slot)))))
                                :http-jdk {} :assembled-operations {:authorize-request? allowed?}
                                :assembled-fragments {:resolve-id (fn [ctx _] (when (= "scope=s1" (:query-string ctx)) slot))}})
           base (:base-url (get system host/listener-key))
           client (HttpClient/newHttpClient)
           ctx {:xtdb/connectable (:xtdb/connectable system)}
           send! (fn [path body]
                   (let [b (-> (HttpRequest/newBuilder (URI/create (str base path)))
                               (.timeout (Duration/ofSeconds 15))
                               (.header "x-gesso-proving-csrf" "test-token"))]
                     (when body (.header b "content-type" "application/x-www-form-urlencoded")
                           (.POST b (HttpRequest$BodyPublishers/ofString body)))
                     (.send client (.build b) (HttpResponse$BodyHandlers/ofString))))
           fragment! #(send! (str (get-in original [:surface :fragment-route]) "?scope=s1") nil)]
       (try
         (let [initial (read-slot! ctx slot)]
           (is (= :available (get-in initial [:state :slot/status])))
           (loop [before initial ops [:slot/reserve :slot/release]]
             (when-let [op (first ops)]
               (let [fragment (fragment!)
                     command (protocol/command {:command-id (identity/command-id (str "installed-" (name op)))
                                                :execution-id (identity/execution-id (str "execution-" (name op)))
                                                :operation op :arguments {:slot-id slot} :observed-basis (:basis before)})
                     path (get-in original [:routes op :path])]
                 (is (= 200 (.statusCode fragment)))
                 (is (.contains (.body fragment) (str "hx-post=\"" path "\"")))
                 (let [response (send! path (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))}))
                       marker (xml/parse (ByteArrayInputStream. (.getBytes (.body response) StandardCharsets/UTF_8)))
                       settlement (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))
                       after (read-slot! ctx slot)]
                   (is (= 200 (.statusCode response)))
                   (is (= :confirmed (:resolution settlement)))
                   (is (= (:command-id command) (:command-id settlement)))
                   (is (= (:execution-id command) (:execution-id settlement)))
                   (is (= (:state after) (get-in settlement [:authoritative :projection])))
                   (is (= :matched-abstract-transition (:status (transition/require-transition! graph closure op (:state before) {} (:state after)))))
                   (is (= (inc (get-in before [:row :revision])) (get-in after [:row :revision])))
                   (is (= (get-in before [:row :audit-tag]) (get-in after [:row :audit-tag])))
                   (recur after (next ops))))))
           (let [final (read-slot! ctx slot)]
             (is (= (:state initial) (:state final)))
             (is (= 2 (get-in final [:row :revision])))
             (is (= 0 (get-in final [:row :claims])))
             (is (= "preserved" (get-in final [:row :audit-tag])))
             (is (= [:slot/reserve :slot/release] @calls))))
         (finally (host/stop! system)))))))
