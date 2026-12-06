(ns gesso.live.outbox.claim-http-fixture
  "HTTP fixture shared by physical Claim and optional Chromium observation.
   Does not load a browser driver."
  (:require [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.xml :as xml]
            [clojure.test :refer [is]]
            [gesso.core :as g]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-view :as view]
            [gesso.live.core :as live]
            [gesso.live.ui :as ui]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec]
            [gesso.choreo.identity :as identity])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(defn claim-action [ctx basis csrf]
  (view/claim-control (model/model-source) ctx
                      {:may-claim? true :open? true :basis basis :csrf csrf}))

(defn with-claim-control [node ctx capabilities {:keys [basis open? csrf]}]
  (let [control (view/claim-control (model/model-source)
                  (ui/with-optimistic-operation-capabilities ctx capabilities)
                  {:may-claim? (some? csrf) :open? open? :basis basis :csrf csrf})]
    (cond-> node control (conj control))))

(defn shell-handler
  "Serve the selected compiled Claim artifact for the browser race. HTTP-only
   readiness may use the generic runtime, which cannot submit Claim."
  [compiled capabilities authorized? csrf-for initial-state claim-artifact]
  (let [assets {"/claim-assets/htmx.js" (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"))
                "/claim-assets/sse.js" (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"))
                "/claim-assets/runtime.js" (slurp (or claim-artifact "resources/public/js/gesso-live.js"))}
        assets (cond-> assets
                 (nil? claim-artifact)
                 (assoc "/claim-assets/bootstrap.js" "gesso.live.browser.runtime.init_BANG_();"))]
    (fn [ctx]
      (cond
        (and (= :get (:request-method ctx)) (contains? assets (:uri ctx)))
        {:status 200 :headers {"content-type" "text/javascript; charset=utf-8"
                               "cache-control" "no-store"} :body (get assets (:uri ctx))}
        (and (= :get (:request-method ctx)) (= "/claim-observer" (:uri ctx)))
        (if (authorized? ctx)
          (let [{:keys [node basis open?]} (initial-state ctx)
                csrf (when open? (csrf-for ctx))
                node (with-claim-control node ctx capabilities
                                         {:basis basis :open? open? :csrf csrf})
                panel (live/model-fragment-panel compiled :request-list "l1"
                         {:fragment-url "/fragments/request-list?scope=l1"
                          :stream-url "/streams/request-list?scope=l1"
                          :event "live-update"})
                panel (cond-> panel
                        claim-artifact
                        (assoc-in [1 (keyword progression-http/initial-document-attribute)]
                                  (progression-http/encode-initial-document "request-list-l1" basis)))]
            (assoc-in (g/html-response [:html [:head [:meta {:charset "utf-8"}]
                                     [:title "Claim observer"] [:link {:rel "icon" :href "data:,"}]]
                              [:body (assoc panel 3 node)
                               [:script {:src "/claim-assets/htmx.js"}]
                               [:script {:src "/claim-assets/sse.js"}]
                               (ui/live-script {:src "/claim-assets/runtime.js"})
                               (when-not claim-artifact
                                 [:script {:src "/claim-assets/bootstrap.js" :defer true}])]])
                      [:headers "cache-control"] "no-store"))
          {:status 403 :headers {"content-type" "text/plain"} :body "Denied"})
        :else {:status 404 :headers {"content-type" "text/plain"} :body "Not found"}))))

(defn- rendered-action [body]
  (when-let [button (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" body)]
    (:attrs (xml/parse (ByteArrayInputStream. (.getBytes ^String button StandardCharsets/UTF_8))))))

(defn verify-helper-pages!
  "Exercise the exact serialized page and replaceable fragment for each
   session; no browser claim here. An open fragment must retain the action."
  [fragment! headers-for credentials observed-basis]
  (doseq [who ["a" "b"]
          path ["/claim-observer" "/fragments/request-list?scope=l1"]]
    (let [response (fragment! path (headers-for who))
          body (.body response)
          attrs (rendered-action body)
          action (some-> (:data-gesso-live-optimistic attrs) edn/read-string)
          label (str who " " path)]
      (is (= 200 (.statusCode response)) label)
      (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") "")) label)
      (is (= "/operations/request/claim" (:hx-post attrs)) label)
      (is (= "none" (:hx-swap attrs)) label)
      (is (= {"x-gesso-proving-csrf" (get-in credentials [who :csrf-token])}
             (some-> (:hx-headers attrs) json/read-str)) label)
      (is (= {:operation :request/claim :plan-key :request/claim
              :arguments {:request-id "r1"} :target-id "request-list-l1"
              :observed-basis @observed-basis} action) label)
      (is (not (str/includes? body (get-in credentials [who :session-id]))) label)))
  (doseq [path ["/claim-observer" "/fragments/request-list?scope=l1"]]
    (let [reader (fragment! path (headers-for "reader"))]
      (is (= 200 (.statusCode reader)) path)
      (is (nil? (rendered-action (.body reader))) path)
      (is (not (str/includes? (.body reader) (get-in credentials ["reader" :csrf-token]))) path))))

(defn verify-no-claim-action! [fragment! headers]
  (doseq [path ["/claim-observer" "/fragments/request-list?scope=l1"]]
    (let [response (fragment! path headers)]
      (is (= 200 (.statusCode response)) path)
      (is (nil? (rendered-action (.body response))) path))))

(defn decode-claim-post [body]
  (protocol/wire->command
   (edn/read-string (get (codec/form-decode body) transport/command-parameter))))

(defn matching-exchange? [action command settlement]
  (and (identity/command-id? (:command-id command))
       (identity/execution-id? (:execution-id command))
       (= :request/claim (:operation action))
       (= {:request-id "r1"} (:arguments action))
       (some? (:observed-basis action))
       (= (select-keys action [:operation :arguments :observed-basis])
          (select-keys command [:operation :arguments :observed-basis]))
       (= (select-keys command [:command-id :execution-id])
          (select-keys settlement [:command-id :execution-id]))))

(defn http-race! [invoke]
  (let [a (future (invoke "a" "claim-a" "attempt-a"))
        b (future (invoke "b" "claim-b" "attempt-b"))
        results [(deref a 40000 ::timeout) (deref b 40000 ::timeout)]]
    (when (some #{::timeout} results)
      (future-cancel a) (future-cancel b)
      (throw (ex-info "Claim race timed out" {})))
    results))

(defn race-actors [browser? results]
  (mapv (fn [[who fixed-id helper] result]
          [who (if browser? (identity/raw-value (get-in result [:command :command-id])) fixed-id) helper])
        [["a" "claim-a" "helper-1"] ["b" "claim-b" "helper-2"]] results))
