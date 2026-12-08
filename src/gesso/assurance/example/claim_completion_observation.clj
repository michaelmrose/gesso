(ns gesso.assurance.example.claim-completion-observation
  "Selected HTTP/XTDB completion observations on a dedicated Claim store.
   The supplied request headers select trusted deployment access paths."
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.edn :as edn]
            [clojure.xml :as xml]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.model.command-resolution :as resolution]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration Instant]))

(defn- require! [ok reason]
  (when-not ok (throw (ex-info "Claim completion observation failed." {:reason reason}))))

(defn- element [text]
  (xml/parse (ByteArrayInputStream. (.getBytes ^String text StandardCharsets/UTF_8))))

(defn- attributes [text]
  (:attrs (element text)))

(defn- reader-fragment-matches? [target status helper body]
  ;; The selected reader has exactly the declared fields and local controls. Substring
  ;; matches could accept a foreign root, duplicate fields or extra controls.
  (try
    (= (reader-observation/expected-fragment target status helper)
       (element body))
    (catch Exception _ false)))

(defn- reader-progression-basis
  "Require one exact response carrier and recheck its provider-specific
   advances. Matching HTML alone cannot establish a qualifying read."
  [target minimum wires]
  (try
    (when (= 1 (count wires))
      (let [witness (progression-http/decode-response-witness (first wires))
            basis (:basis witness)]
        (when (and (progression-http/response-witness-matches? witness target minimum)
                   (xtdb/xtdb-basis? basis)
                   (= (set (:advances witness))
                      (into #{} (keep #(xtdb/progression-witness % basis))
                            (progression/required-bases minimum))))
          basis)))
    (catch Exception _ nil)))

(defn- require-reader-progression! [target minimum response]
  (let [basis (reader-progression-basis
               target minimum (.allValues (.headers response) progression-http/response-header-name))]
    (require! (some? basis) :completion-reader-progression-mismatch)
    basis))

(defn- claimed-rows-match? [before requests assignments]
  (and (= 1 (count before))
       (= [(assoc (first before) :status :claimed :revision 1 :updated-at "t1")] requests)
       (= [{:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
            :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}]
          assignments)))

(defn- rows [node tables]
  ;; Await the submitted frontier, then use one provider snapshot and one
  ;; valid-time clock for every table in this observation. A later review
  ;; captures a fresh cut; it must not reread the original snapshot.
  (let [await (frontier/query-options! node)
        snapshot (xtdb/q-from node "SHOW SNAPSHOT_TOKEN" await)
        token (:snapshot-token (first snapshot))]
    (require! (and (= 1 (count snapshot)) (string? token) (seq token))
              :completion-snapshot-unavailable)
    (let [opts (assoc await :snapshot-token token :current-time (Instant/now))]
      (into {} (map (fn [table]
                     [table (set (xtdb/q-from node (str "SELECT *, _system_from FROM " (name table)) opts))])) tables))))

(defn- documents [sample table]
  (mapv #(dissoc % :xt/system-from) (get sample table)))

(def ^:private protected #{:requests :request_assignments :memberships :gesso_commands :gesso_transition_evidence})

(defn exercise!
  "Perform one denied then one admitted command through the owned listener.
   Returns a reobserver of the stable selected durable projection, not an
   authority handle. The caller owns the observer's lexical lifetime.
   Operational review may retain the exact observed wire identities/bases.
   before-submission! marks the boundary before the first potentially
   effectful POST; it does not imply that the request reached the server."
  ([system headers] (exercise! system headers false))
  ([system headers retain-witness?] (exercise! system headers retain-witness? (constantly nil)))
  ([system {:keys [helper reader denied] :as headers} retain-witness? before-submission!]
  (require! (and (= #{:helper :reader :denied} (set (keys headers)))
                 (every? #(and (map? %) (seq %) (every? string? (keys %)) (every? string? (vals %))) (vals headers))
                 (= 3 (count (set (vals headers))))) :invalid-completion-headers)
  (let [node (:xtdb/connectable system)
        base (get-in system [host/listener-key :base-url])
        original (:requirements (requirements/describe! (model/model-source)))
        {:keys [page fragment-route scope target-id]} (:claim/reader original)
        route (get-in original [:claim/route :path])
        initial-tables (conj protected :gesso_live_outbox)
        initial (rows node initial-tables)
        before (documents initial :requests)]
    (require! (and (= 1 (count before))
                   (= [{:xt/id "r1" :status :open :revision 0}] (mapv #(select-keys % [:xt/id :status :revision]) before))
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
            fragment-path (str fragment-route "?scope=" scope)
            initial-reader (send! (request fragment-path reader))
            _ (require! (and (= 200 (.statusCode initial-reader))
                              (reader-fragment-matches? target-id "open" "unassigned" (.body initial-reader)))
                         :completion-reader-precondition-mismatch)
            initial-basis (require-reader-progression! target-id nil initial-reader)
            prior (coverage/observe-local-processed-retained-clocked-inputs! node)
            denied-command (command)
            _ (before-submission!)
            refused (post! denied denied-command)
            after-refusal (coverage/observe-local-processed-retained-clocked-inputs! node)
            _ (require! (and (= 403 (.statusCode refused)) (= :observed (:status prior))
                              (= prior after-refusal) (= initial (rows node initial-tables))) :completion-refusal-mismatch)
            cmd (command)
            accepted (post! helper cmd)
            settlement (protocol/wire->settlement (edn/read-string (:data-gesso-live-optimistic-settlement (attributes (.body accepted)))))
            binding (assoc (select-keys cmd [:command-id :operation :arguments]) :principal (identity/principal "helper-1"))
            projection {:status :claimed :helper "helper-1"}
            settlement-basis (get-in settlement [:authoritative :basis])
            _ (require! (xtdb/xtdb-basis? settlement-basis) :completion-settlement-basis-mismatch)
            minimum (progression/requirement-from-bases [initial-basis settlement-basis])
            fragment (send! (.header (request fragment-path reader)
                                     progression-http/request-header-name
                                     (progression-http/encode-request-progression minimum)))
            reader-basis (require-reader-progression! target-id minimum fragment)
            durable (rows node protected)
            journal (first (documents durable :gesso_commands))]
        (require! (and (= 200 (.statusCode accepted) (.statusCode fragment))
                       (= (select-keys cmd [:command-id :execution-id]) (select-keys settlement [:command-id :execution-id]))
                       (= :confirmed (:resolution settlement)) (= :request/claimed (:outcome settlement))
                       (= projection (get-in settlement [:authoritative :projection]))
                       (= 1 (count (:gesso_commands durable)) (count (:request_assignments durable)) (count (:requests durable)))
                       (= (resolution/record-id binding) (:xt/id journal))
                       (= (resolution/command-record binding {:outcome :request/claimed :helper "helper-1"} "t1") journal)
                       (claimed-rows-match? before (documents durable :requests)
                                            (documents durable :request_assignments))
                       (= (get initial :memberships) (get durable :memberships))
                       (reader-fragment-matches? target-id "claimed" "helper-1" (.body fragment))) :completion-behavior-mismatch)
        (fn []
          (require! (= durable (rows node protected)) :completion-projection-changed)
          (cond-> {:positive {:http-status 200 :fragment-status 200 :projection projection :journal-count 1 :assignment-count 1}
                   :negative {:http-status 403 :observed-boundary :boundary/http-admission
                              :protected-rows-unchanged? true :retained-history-unchanged? true}}
            retain-witness? (assoc :witness {:denied-command (protocol/command->wire denied-command)
                                           :admitted-command (protocol/command->wire cmd)
                                           :settlement (protocol/settlement->wire settlement)
                                           :journal-id (:xt/id journal)
                                           :reader-target target-id
                                           :initial-reader-basis initial-basis
                                           :final-reader-basis reader-basis}))))))))
