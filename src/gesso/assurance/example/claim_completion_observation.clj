(ns gesso.assurance.example.claim-completion-observation
  "Selected HTTP/XTDB completion observations on a dedicated Claim store.
   The supplied request headers select trusted deployment access paths."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.xml :as xml]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.model.command-resolution :as resolution]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]))

(defn- require! [ok reason]
  (when-not ok (throw (ex-info "Claim completion observation failed." {:reason reason}))))

(defn- attributes [text]
  (:attrs (xml/parse (ByteArrayInputStream. (.getBytes ^String text StandardCharsets/UTF_8)))))

(defn- rows [node tables]
  (into {} (map (fn [table] [table (set (frontier/q-from! node (str "SELECT *, _system_from FROM " (name table))))])) tables))

(def ^:private protected #{:requests :request_assignments :memberships :gesso_commands :gesso_transition_evidence})

(defn exercise!
  "Perform one denied then one admitted command through the owned listener.
   Returns a reobserver of the stable selected durable projection, not an
   authority handle. The caller owns the observer's lexical lifetime."
  [system {:keys [helper reader denied] :as headers}]
  (require! (and (= #{:helper :reader :denied} (set (keys headers)))
                 (every? #(and (map? %) (seq %) (every? string? (keys %)) (every? string? (vals %))) (vals headers))) :invalid-completion-headers)
  (let [node (:xtdb/connectable system)
        base (get-in system [host/listener-key :base-url])
        original (:requirements (requirements/describe! (model/model-source)))
        {:keys [page fragment-route scope target-id]} (:claim/reader original)
        route (get-in original [:claim/route :path])
        initial-tables (conj protected :gesso_live_outbox)
        initial (rows node initial-tables)]
    (require! (and (= [{:status :open :revision 0}] (frontier/q-from! node "SELECT status, revision FROM requests WHERE _id = 'r1'"))
                   (every? empty? (map initial [:request_assignments :gesso_commands :gesso_transition_evidence :gesso_live_outbox]))) :nonfresh-completion-store)
    (with-open [client (HttpClient/newHttpClient)]
      (let [request (fn [path hs] (let [b (-> (HttpRequest/newBuilder (URI/create (str base path))) (.timeout (Duration/ofSeconds 20)))]
                                    (doseq [[k v] hs] (.header b k v)) b))
            send! #(.send client (.build %) (HttpResponse$BodyHandlers/ofString))
            view (send! (request page helper))
            attrs (attributes (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" (.body view)))
            action (edn/read-string (:data-gesso-live-optimistic attrs))
            command (fn [] (protocol/command (assoc (select-keys action [:operation :arguments :observed-basis])
                                              :command-id (identity/command-id (str (random-uuid)))
                                              :execution-id (identity/execution-id (str (random-uuid))))))
            post! (fn [hs cmd] (send! (-> (request route hs)
                                           (.header "content-type" "application/x-www-form-urlencoded")
                                           (.POST (HttpRequest$BodyPublishers/ofString
                                                   (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire cmd))}))))))
            _ (require! (and (= 200 (.statusCode view)) (= route (:hx-post attrs))
                              (= (:claim/browser-control original) (merge {:id (:id attrs)} (select-keys action [:operation :arguments :target-id])))) :completion-control-mismatch)
            prior (coverage/observe-local-processed-retained-replay-inputs! node)
            refused (post! denied (command))
            after-refusal (coverage/observe-local-processed-retained-replay-inputs! node)
            _ (require! (and (= 403 (.statusCode refused)) (= :observed (:status prior))
                              (= prior after-refusal) (= initial (rows node initial-tables))) :completion-refusal-mismatch)
            cmd (command)
            accepted (post! helper cmd)
            settlement (protocol/wire->settlement (edn/read-string (:data-gesso-live-optimistic-settlement (attributes (.body accepted)))))
            journal (first (frontier/q-from! node "SELECT * FROM gesso_commands"))
            binding (assoc (select-keys cmd [:command-id :operation :arguments]) :principal (identity/principal "helper-1"))
            projection {:status :claimed :helper "helper-1"}
            fragment (send! (request (str fragment-route "?scope=" scope) reader))
            durable (rows node protected)]
        (require! (and (= 200 (.statusCode accepted) (.statusCode fragment))
                       (= (select-keys cmd [:command-id :execution-id]) (select-keys settlement [:command-id :execution-id]))
                       (= :confirmed (:resolution settlement)) (= :request/claimed (:outcome settlement))
                       (= projection (get-in settlement [:authoritative :projection]))
                       (= 1 (count (:gesso_commands durable)) (count (:request_assignments durable)) (count (:requests durable)))
                       (= (resolution/record-id binding) (:xt/id journal))
                       (= (resolution/command-record binding {:outcome :request/claimed :helper "helper-1"} "t1") journal)
                       (= [{:status :claimed :revision 1}] (frontier/q-from! node "SELECT status, revision FROM requests WHERE _id = 'r1'"))
                       (= [{:request-id "r1" :helper "helper-1"}] (frontier/q-from! node "SELECT request_id, helper FROM request_assignments"))
                       (= (get initial :memberships) (get durable :memberships))
                       (str/includes? (.body fragment) (str "id=\"" target-id "\""))
                       (str/includes? (.body fragment) "data-field=\"status\">claimed<")
                       (str/includes? (.body fragment) "data-field=\"helper\">helper-1<")
                       (not (str/includes? (.body fragment) "id=\"claim-request\""))) :completion-behavior-mismatch)
        (fn []
          (require! (= durable (rows node protected)) :completion-projection-changed)
          {:positive {:http-status 200 :fragment-status 200 :projection projection :journal-count 1 :assignment-count 1}
           :negative {:http-status 403 :observed-boundary :boundary/http-admission
                      :protected-rows-unchanged? true :retained-history-unchanged? true}})))))
