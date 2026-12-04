(ns gesso.live.outbox.claim-browser-fixture
  "Opt-in Chromium observer of the assembled multi-record Claim fixture.
   Uses the production Live runtime and pinned HTMX/SSE assets; no synthetic
   invalidation, direct refresh trigger, or manual fragment fetch."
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
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec]
            [gesso.choreo.identity :as identity]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.microsoft.playwright BrowserContext Page Request Response]
           [com.microsoft.playwright.options Cookie SameSiteAttribute]
           [java.util.function BooleanSupplier Consumer]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(defn claim-action [ctx basis csrf]
  (view/claim-control (model/model-source) ctx
                      {:may-claim? true :open? true :basis basis :csrf csrf}))

(defn with-claim-control [node ctx capabilities {:keys [basis open? csrf]}]
  (let [control (view/claim-control (model/model-source)
                  (ui/with-optimistic-operation-capabilities ctx capabilities)
                  {:may-claim? (some? csrf) :open? open? :basis basis :csrf csrf})]
    (cond-> node control (conj control))))

(defn shell-handler [compiled capabilities authorized? csrf-for initial-state]
  (let [assets {"/claim-assets/htmx.js" (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"))
                "/claim-assets/sse.js" (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"))
                "/claim-assets/runtime.js" (slurp (or (System/getProperty "gesso.claim.browser.runtime")
                                                      "resources/public/js/gesso-live.js"))
                "/claim-assets/bootstrap.js" "gesso.live.browser.runtime.init_BANG_();"}]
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
                          :event "live-update"})]
            (assoc-in (g/html-response [:html [:head [:meta {:charset "utf-8"}]
                                     [:title "Claim observer"] [:link {:rel "icon" :href "data:,"}]]
                              [:body (assoc panel 3 node)
                               [:script {:src "/claim-assets/htmx.js"}]
                               [:script {:src "/claim-assets/sse.js"}]
                               (ui/live-script {:src "/claim-assets/runtime.js"})
                               [:script {:src "/claim-assets/bootstrap.js" :defer true}]]])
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

(defn- open-context! [harness base issued subscribed?]
  (let [context (chromium/new-context! harness)]
    (try
      (.addCookies ^BrowserContext (:context context)
                   [(doto (Cookie. "gesso-proving-session" (:session-id issued))
                      (.setUrl (str base "/")) (.setHttpOnly true)
                      (.setSameSite SameSiteAttribute/STRICT))])
      (let [page (chromium/new-page! context)]
        (chromium/navigate! page (str base "/claim-observer"))
        (chromium/wait-for-js! page "() => !!window.htmx && !!window.gessoLive && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'open'")
        (.waitForCondition ^Page page (reify BooleanSupplier (getAsBoolean [_] (boolean (subscribed?)))))
        (is (= "unassigned" (chromium/evaluate page "() => document.querySelector('#request-list-l1 [data-field=helper]').textContent")))
        (is (true? (chromium/evaluate page "() => !document.cookie.includes('gesso-proving-session')")))
        (chromium/evaluate page "() => { window.claimRoot = document.querySelector('[data-gesso-live-fragment]'); window.claimTarget = document.getElementById('request-list-l1'); }")
        {:context context :page page})
      (catch Throwable e (chromium/close-context! context) (throw e)))))

(defn open! [base issued subscribed?]
  (let [harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try (assoc (open-context! harness base issued subscribed?) :harness harness)
         (catch Throwable e (chromium/stop! harness) (throw e)))))

(defn verify! [{:keys [page context]} helper]
  (chromium/wait-for-js! page "helper => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === helper" helper)
  (is (true? (chromium/evaluate page "() => window.claimRoot === document.querySelector('[data-gesso-live-fragment]') && window.claimTarget !== document.getElementById('request-list-l1')")))
  (is (true? (chromium/assert-clean! context))))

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

(defn- capture-claim! [{:keys [page]} base]
  (let [posts (atom []) responses (atom [])
        claim? (fn [^Request request]
                 (and (= (str base "/operations/request/claim") (.url request))
                      (= "POST" (.method request))))]
    (.onRequest ^Page page (reify Consumer
                            (accept [_ request]
                              (when (claim? request) (swap! posts conj request)))))
    (.onResponse ^Page page (reify Consumer
                             (accept [_ response]
                               (when (claim? (.request ^Response response))
                                 (swap! responses conj response)))))
    {:posts posts :responses responses}))

(defn- click-helper! [{:keys [page]} who csrf]
  (try
    (chromium/wait-for-js! page "() => document.querySelectorAll('#request-list-l1 #claim-request').length === 1")
    (let [button (.locator ^Page page "#request-list-l1 #claim-request")
          action (edn/read-string (.getAttribute button "data-gesso-live-optimistic"))]
      (is (= "/operations/request/claim" (.getAttribute button "hx-post")) who)
      (is (= "none" (.getAttribute button "hx-swap")) who)
      (is (= {"x-gesso-proving-csrf" csrf}
             (json/read-str (.getAttribute button "hx-headers"))) who)
      (is (= "request-list-l1" (:target-id action)) who)
      (.click button)
      action)
    (catch Exception cause
      (throw (ex-info "Helper Claim control could not be exercised."
                      {:helper who :stage :claim-click} cause)))))

(defn- response-result [^Response response action csrf]
  (let [request (.request response)
        command (decode-claim-post (.postData request))
        marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
        settlement (protocol/wire->settlement
                    (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
    (is (= csrf (.headerValue request "x-gesso-proving-csrf")))
    (is (matching-exchange? action command settlement))
    {:status (.status response) :command command :settlement settlement}))

(defn compete!
  "Click two genuine managed actions on the Playwright owner thread. The server
   fixture's construction barrier forces contention. No test-built command,
   programmatic form submission or synthetic settlement is used."
  [{:keys [harness page] :as reader} base credentials subscribed-count?]
  (let [opened (atom [])
        reader-capture (capture-claim! reader base)]
    (try
      (is (zero? (.count (.locator ^Page page "#claim-request"))) "reader before race")
      (doseq [[who n] [["a" 4] ["b" 5]]]
        (swap! opened conj (open-context! harness base (get credentials who)
                                          #(subscribed-count? n))))
      (let [[a b] @opened
            captures (mapv #(capture-claim! % base) [a b])
            tokens (mapv #(get-in credentials [% :csrf-token]) ["a" "b"])
            actions (mapv click-helper! [a b] ["a" "b"] tokens)]
        (.waitForCondition ^Page (:page a)
                           (reify BooleanSupplier
                             (getAsBoolean [_] (every? #(seq @(:responses %)) captures))))
        (let [results (mapv (fn [capture action csrf]
                              (response-result (first @(:responses capture)) action csrf))
                            captures actions tokens)
              settlements (mapv :settlement results)
              helper (some #(when (= :confirmed (:resolution %))
                              (get-in % [:authoritative :projection :helper])) settlements)]
          (is (= [200 200] (mapv :status results)))
          (is (= #{[:confirmed :request/claimed] [:rejected :request/not-claimable]}
                 (set (map (juxt :resolution :outcome) settlements))))
          (is (= 2 (count (set (map (comp :command-id :command) results)))))
          (is (= 2 (count (set (map (comp :execution-id :command) results)))))
          (when-not helper (throw (ex-info "No confirmed browser Claim" {})))
          (doseq [{:keys [page] :as context} [a b reader]]
            (verify! context helper)
            (chromium/wait-for-js! page "() => !document.getElementById('claim-request')")
            (chromium/wait-for-js! page "() => window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0"))
          (doseq [[capture result] (map vector captures results)]
            (is (= [1 1] (mapv #(count @(get capture %)) [:posts :responses])))
            (is (= (:command result) (decode-claim-post (.postData ^Request (first @(:posts capture)))))))
          (is (= [0 0] (mapv #(count @(get reader-capture %)) [:posts :responses])))
          results))
      (finally (doseq [{:keys [context]} (reverse @opened)] (chromium/close-context! context))))))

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
          [who (if browser? (identity/raw-value (get-in result [:settlement :command-id])) fixed-id) helper])
        [["a" "claim-a" "helper-1"] ["b" "claim-b" "helper-2"]] results))

(defn close! [{:keys [context harness]}]
  (try (chromium/close-context! context) (finally (chromium/stop! harness))))
