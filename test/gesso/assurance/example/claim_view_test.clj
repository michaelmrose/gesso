(ns gesso.assurance.example.claim-view-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.example.claim-choreo :as choreo]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-view :as view]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.http :as http]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.optimistic.capability :as capability]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.http-jdk :as jdk]
            [gesso.live.ui :as ui]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.nio.charset StandardCharsets]))

(defn- parse-element [markup]
  (xml/parse (ByteArrayInputStream. (.getBytes ^String markup StandardCharsets/UTF_8))))

(defn- button-attrs [body]
  (some-> (re-find #"<button\b[^>]*>.*?</button>" body) parse-element :attrs))

(defn- command-form [action command-id execution-id]
  ;; Reproduce the bridge's protocol-v3 command fields from the serialized
  ;; annotation. This is a transport-boundary test, not a browser observer.
  (let [command (protocol/command (assoc (select-keys action [:operation :arguments :observed-basis])
                                         :command-id command-id :execution-id execution-id))]
    (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))})))

(deftest declared-control-to-canonical-htmx-request
  (let [source (model/model-source)
        construction (choreo/derive! source)
        operation :request/claim
        observed (atom []) gates (atom [])
        expected-basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
        authorized {:may-claim? true :open? true :basis expected-basis :csrf "authorized-csrf"}
        ops {operation (fixture/trusted-operation operation
                         {:published-change-topics #{:request :request-assignment}
                          :execute! (fn [invocation]
                                      (swap! observed conj invocation)
                                      {:resolution :rejected :reason :test-only})})}
        generated (get-in construction [:command-plans :browser])
        ctx (ui/with-optimistic-operation-capabilities
             {:anti-forgery-token "render-token"}
             (capability/operation-capabilities {operation generated}))
        control (view/claim-control source ctx authorized)
        markup (:body (http/html-response control))
        attrs (button-attrs markup)
        action (edn/read-string (:data-gesso-live-optimistic attrs))
        cmd-id (identity/command-id "rendered-claim")
        exec-id (identity/execution-id "rendered-execution")
        headers (json/read-str (:hx-headers attrs))]
    (is (= generated (fixture/browser-plan (get ops operation))))
    (is (= "claim-request" (:id attrs)))
    (is (= "/operations/request/claim" (:hx-post attrs)))
    (is (= "none" (:hx-swap attrs)))
    (is (= {"x-gesso-proving-csrf" "authorized-csrf"} headers))
    (is (= {:operation :request/claim :plan-key :request/claim :arguments {:request-id "r1"}
            :target-id "request-list-l1" :observed-basis expected-basis} action))
    (doseq [v [(assoc authorized :may-claim? false) (assoc authorized :open? false)
               (assoc authorized :csrf nil) (assoc authorized :csrf " ")
               (assoc authorized :may-claim? :yes)]]
      (is (nil? (view/claim-control source ctx v))))
    (is (thrown? clojure.lang.ExceptionInfo (view/claim-control source ctx (assoc authorized :basis nil))))
    (is (thrown? clojure.lang.ExceptionInfo (view/claim-control source {} authorized)))
    (fixture/with-surfaced-application
      {:operations ops :route-capabilities (fixture/route-capabilities ops)
       :rendered-surfaces {:board [:main control]}}
      (fn [{:keys [assembly report]}]
        (is (some? assembly) (pr-str (select-keys report [:errors :status])))
        (when assembly
          (let [handler (transport/wrap-handler assembly
                          (fn [request]
                            (if (and (= :get (:request-method request)) (= "/claim-observer" (:uri request)))
                              (http/html-response [:main (view/claim-control source ctx
                                                           (assoc authorized :may-claim? (= "helper" (get-in request [:headers "x-fixture-view"]))))])
                              {:status 404}))
                          {:authorize-request? (fn [request]
                                                 (swap! gates conj request)
                                                 (= "authorized-csrf" (get-in request [:headers "x-gesso-proving-csrf"])))})
                listener (jdk/start! handler {})]
            (try
              (with-open [client (HttpClient/newHttpClient)]
                (let [send! (fn [builder] (.send client (.build builder) (HttpResponse$BodyHandlers/ofString)))
                      builder (fn [path] (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) path)))
                                              (.timeout (Duration/ofSeconds 10))))
                      helper (send! (.header (builder "/claim-observer") "x-fixture-view" "helper"))
                      reader (send! (.header (builder "/claim-observer") "x-fixture-view" "reader"))
                      served (button-attrs (.body helper))
                      binding (edn/read-string (:data-gesso-live-optimistic served))
                      served-headers (json/read-str (:hx-headers served))
                      submit! (fn [csrf]
                                (send! (-> (builder (:hx-post served))
                                           (.header "content-type" "application/x-www-form-urlencoded")
                                           (.header "x-gesso-proving-csrf" csrf)
                                           (.POST (HttpRequest$BodyPublishers/ofString
                                                   (command-form binding cmd-id exec-id))))))]
                  (is (= 200 (.statusCode helper) (.statusCode reader)))
                  (is (= attrs served))
                  (is (= action binding))
                  (is (= headers served-headers))
                  (is (nil? (button-attrs (.body reader))))
                  (is (not (str/includes? (.body reader) "authorized-csrf")))
                  (is (= 403 (.statusCode (submit! "wrong"))))
                  (is (empty? @observed))
                  (let [response (submit! (get served-headers "x-gesso-proving-csrf"))
                        invocation (first @observed)
                        settlement (-> (.body response) parse-element :attrs
                                       :data-gesso-live-optimistic-settlement edn/read-string protocol/wire->settlement)]
                    (is (= 200 (.statusCode response)))
                    (is (= "none" (.orElse (.firstValue (.headers response) "HX-Reswap") "")))
                    (is (= 1 (count @observed)))
                    (is (= 2 (count @gates)))
                    (is (= {:command-id cmd-id :execution-id exec-id :operation :request/claim
                            :arguments {:request-id "r1"} :observed-basis expected-basis
                            :principal fixture/trusted-principal}
                           (select-keys invocation [:command-id :execution-id :operation :arguments :observed-basis :principal])))
                    (is (= (:hx-post served) (get-in invocation [:ctx :uri])))
                    (is (not (contains? (:command invocation) :target-id)))
                    (is (= :rejected (:resolution settlement)))
                    (is (= cmd-id (:command-id settlement)))
                    (is (= exec-id (:execution-id settlement))))))
              (finally ((:stop! listener))))))))))

(deftest wrong-claim-target-refused-before-rendering
  (let [source (model/model-source)
        original requirements/surface-declaration
        observed {:may-claim? true :open? true :csrf "csrf"
                  :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}}
        calls (atom [])
        error (with-redefs [requirements/surface-declaration (assoc-in original [:control :target-id] "request-list-l2")
                            ui/post-button (fn [& args] (swap! calls conj args))]
                (try (view/claim-control source {} observed)
                     nil
                     (catch clojure.lang.ExceptionInfo e e)))]
    (is (= {:error/type ::view/invalid-control :reason :wrong-target
            :operation :request/claim :declared-target "request-list-l1"
            :observed-target "request-list-l2" :source-path [:control :target-id]
            :refusing-boundary :boundary/claim-view}
           (ex-data error)))
    (is (some-> error ex-message (str/includes? "request-list-l1")))
    (is (some-> error ex-message (str/includes? "request-list-l2")))
    (is (empty? @calls))))
