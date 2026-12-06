(ns downstream.note
  "Independent loopback authoring example; the atom and request gate are
   trusted callbacks, not durable model assurance."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.xml :as xml]
            [gesso.choreo.identity :as identity]
            [gesso.http :as http]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as preflight]
            [gesso.live.browser.build :as build]
            [gesso.live.optimistic.choreo :as choreo]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.ui :as ui]
            [ring.adapter.jetty9 :as jetty]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(def operation :note/close)
(def operation-options {:name :note/close-optimistic :operation operation})
(def route "/notes/close")
(def target-id "note-n1")
(def initial {:status :open :revision 0})
(defn basis [state] {:revision (:revision state)})

(defn browser-declaration []
  {:name :downstream/note-browser :browser-role :browser
   :plans {operation (choreo/command-plan operation-options :browser)}
   :required-plan-keys #{operation} :optimistic? true :optimistic-htmx? true})

(defn view [caps state malformed?]
  [:section {:id target-id}
   [:span (name (:status state))]
   (when (= :open (:status state))
     (if malformed?
       [:button {:hx-post route} "Close note"]
       (ui/post-button (ui/with-optimistic-operation-capabilities {} caps)
                       {:to route :label "Close note" :swap "none"
                        :choreo/op operation
                        :optimistic-binding {:arguments {:note-id "n1"}
                                             :observed-basis (basis state)
                                             :target-id target-id}})))])

(defn prepare! [artifact state token malformed?]
  (let [allowed? #(= token (get-in % [:headers "x-demo-token"]))
        execute! (fn [{:keys [arguments ctx]}]
                   (locking state
                     (let [before @state]
                       (if (and (allowed? ctx) (= {:note-id "n1"} arguments)
                                (= :open (:status before)))
                         (let [after (swap! state #(-> % (assoc :status :closed) (update :revision inc)))]
                           {:resolution :confirmed :outcome :note/closed
                            :authoritative (protocol/authoritative
                                            {:presence :present :basis (basis after) :projection after})})
                         {:resolution :rejected :reason :not-admitted}))))
        prepared (authoring/prepare-backbone!
                  {:name :downstream/note :operation-ids #{operation}
                   :browser-declaration (browser-declaration)
                   :operation-options {operation (assoc operation-options :execute! execute!
                                                        :published-change-topics #{})}
                   :routes {operation {:method :post :path route :transport :htmx}}
                   :principal-fn #(when (allowed? %) (identity/principal "local-editor"))
                   :fragment :note :fragment-route "/notes/fragment" :stream-route "/notes/events"
                   :live-declaration (fn [caps]
                                       {:response http/html-response
                                        :scopes {:note {:topic :note/changed :id-key :id :public? true}}
                                        :graph {:note/changed [{:scope :note :id-key :id}]}
                                        :fragments {:note {:scope :note :id-fn (constantly target-id)
                                                           :query (fn [_ _] @state)
                                                           :render #(view caps % malformed?)
                                                           :swap :outerHTML}}})})
        assembly (authoring/require-authored-application!
                  :downstream/note prepared
                  {:artifact-path artifact
                   :render-surfaces (fn [caps] {:open (view caps initial malformed?)})})]
    (assoc prepared :assembly assembly :allowed? allowed?)))

(defn- require! [condition message]
  (when-not condition (throw (ex-info message {}))))

(defn- parse-html [body]
  ;; The simple demonstration emits XML-compatible HTML (no void inputs).
  (xml/parse (ByteArrayInputStream. (.getBytes ^String body StandardCharsets/UTF_8))))

(defn exercise! [artifact malformed?]
  (let [state (atom initial) token (str (random-uuid))
        ;; Preflight before acquiring any listener or command transport.
        {:keys [assembly capabilities allowed?]} (prepare! artifact state token malformed?)
        render #(view capabilities @state false)
        artifact-text (slurp artifact :encoding "UTF-8")
        fallback (fn [req]
                   (case [(:request-method req) (:uri req)]
                     [:get "/note"] (http/html-response (render))
                     [:get "/note.js"] {:status 200 :headers {"content-type" "text/javascript"}
                                        :body artifact-text}
                     {:status 404 :headers {} :body "Not found"}))
        handler (preflight/wrap-application-handler assembly
                  (transport/wrap-handler assembly fallback {:authorize-request? allowed?}))
        listener (jetty/run-jetty handler {:host "127.0.0.1" :port 0 :join? false})]
    (try
      (let [port (.getLocalPort (first (.getConnectors listener)))
            client (HttpClient/newHttpClient)
            request #(-> (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port %)))
                         (.timeout (Duration/ofSeconds 5)))
            send! #(.send client % (HttpResponse$BodyHandlers/ofString))
            before (send! (.build (request "/note")))
            nodes (tree-seq map? :content (parse-html (.body before)))
            action-node (first (filter #(get-in % [:attrs ui/optimistic-action-attr]) nodes))
            action (edn/read-string (get-in action-node [:attrs ui/optimistic-action-attr]))
            asset (send! (.build (request "/note.js")))
            _ (require! (and (= 200 (.statusCode asset)) (= artifact-text (.body asset)))
                        "Wrong served browser artifact")
            _ (require! (= route (get-in action-node [:attrs :hx-post])) "Wrong rendered route")
            _ (require! (= {:operation operation :arguments {:note-id "n1"}
                            :observed-basis (basis initial) :target-id target-id}
                           (select-keys action [:operation :arguments :observed-basis :target-id]))
                        "Wrong rendered action binding")
            command (protocol/command (assoc (select-keys action [:operation :arguments :observed-basis])
                                             :command-id (identity/command-id (str (random-uuid)))
                                             :execution-id (identity/execution-id (str (random-uuid)))))
            body (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))})
            post! (fn [credential]
                    (send! (-> (request route)
                               (.header "content-type" "application/x-www-form-urlencoded")
                               (.header "x-demo-token" credential)
                               (.POST (HttpRequest$BodyPublishers/ofString body)) .build)))
            denied (post! "wrong")]
        (require! (and (= 200 (.statusCode before)) (str/includes? (.body before) "Close note")
                       (str/includes? (.body before) "data-gesso-live-optimistic")) "Missing authored control")
        (require! (and (= 403 (.statusCode denied)) (= initial @state)) "Unauthorized mutation")
        (let [response (post! token)
              settlement (-> (.body response) parse-html :attrs ui/optimistic-settlement-attr
                             edn/read-string protocol/wire->settlement)
              after (send! (.build (request "/note")))]
          (require! (and (= 200 (.statusCode response))
                         (= :confirmed (:resolution settlement))
                         (= :note/closed (:outcome settlement))
                         (= (select-keys command [:command-id :execution-id])
                            (select-keys settlement [:command-id :execution-id]))
                         (= @state (get-in settlement [:authoritative :projection]))
                         (= {:status :closed :revision 1} @state)
                         (= 200 (.statusCode after)) (str/includes? (.body after) ">closed<")
                         (not (str/includes? (.body after) "Close note"))) "Command did not close note")
          (prn {:status :http-action-observed :before 200 :denied 403 :command 200 :after 200
                :state @state :release-authority :none})))
      (finally (.stop listener)))))

(defn -main [& [mode artifact & extra]]
  (try
    (when (or (seq extra) (not (seq artifact)))
      (throw (ex-info "Usage: build|check|exercise|broken ARTIFACT" {})))
    (case mode
      "build" (prn (build/build-application-artifact!
                    (browser-declaration) artifact
                    {:realization-options-var 'downstream.note-browser/realization-options}))
      "check" (prn (preflight/explain (:assembly (prepare! artifact (atom initial) "sample" false))))
      "exercise" (exercise! artifact false)
      "broken" (try (exercise! artifact true)
                    (catch clojure.lang.ExceptionInfo e
                      (binding [*out* *err*]
                        (prn {:error/kind (:error/kind (ex-data e))
                              :errors (mapv #(select-keys % [:kind :surface :render-path :path :candidate-operations])
                                            (get-in (ex-data e) [:preflight :errors]))}))
                      (throw e)))
      (throw (ex-info "Unknown mode" {:mode mode})))
    (finally (shutdown-agents))))
