(ns gesso.assurance.example.reservation-browser-observation
  "Explicit fresh-build Reservation browser gate; no HTTP substitution."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :as t]
            [clojure.xml :as xml]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-installed-test :as installed]
            [gesso.assurance.operational-reservation-browser-inventory :as contract]
            [gesso.choreo.identity :as identity]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec])
  (:import [com.microsoft.playwright BrowserContext Page Request Response]
           [com.microsoft.playwright.options Cookie SameSiteAttribute RequestOptions]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.util Arrays]
           [java.util.function BooleanSupplier Consumer]))

(defn- snapshot [page]
  (json/read-str
   (chromium/evaluate page "() => JSON.stringify({status:document.querySelector('#reservation-slot-s1 span').textContent, targets:document.querySelectorAll('#reservation-slot-s1').length, controls:Array.from(document.querySelectorAll('#reservation-slot-s1 button[hx-post]')).map(b=>b.getAttribute('hx-post')), active:window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length})")
   :key-fn keyword))

(defn- wait-status! [page status]
  (chromium/wait-for-js! page (str "() => document.querySelector('#reservation-slot-s1 span')?.textContent === '" status "' && window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0")))

(defn- expected-assets [artifact]
  {"/reservation-assets/htmx.js"
   (.getBytes (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js")) StandardCharsets/UTF_8)
   "/reservation-assets/sse.js"
   (.getBytes (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js")) StandardCharsets/UTF_8)
   "/reservation-assets/runtime.js" (Files/readAllBytes (.toPath (io/file artifact)))})

(defn- open-page! [context base expected role issued]
  (.addCookies ^BrowserContext (:context context)
               [(doto (Cookie. "gesso-proving-session" (:session-id issued))
                  (.setUrl (str base "/")) (.setHttpOnly true) (.setSameSite SameSiteAttribute/STRICT))])
  (let [^Page page (chromium/new-page! context) assets (atom {})]
    (.onResponse page (reify Consumer
                        (accept [_ response]
                          (let [url (.url ^Response response)]
                            (when (.startsWith url (str base "/reservation-assets/"))
                              (swap! assets update (subs url (count base)) (fnil conj []) response))))))
    (let [response (.navigate page (str base "/reservation-observer"))]
      (chromium/wait-for-js! page "() => !!window.htmx && !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true")
      (wait-status! page "available")
      {:page page :facts {:role role :status (.status ^Response response)
                         :assets (into {} (map (fn [[path responses]]
                                                [path (mapv (fn [^Response asset]
                                                              {:status (.status asset)
                                                               :matches? (and (contains? expected path)
                                                                              (Arrays/equals ^bytes (get expected path) ^bytes (.body asset)))})
                                                            responses)])) @assets)
                         :snapshot (snapshot page)}})))

(defn- click! [^Page writer reader base credential op status]
  (let [url (str base (get-in (reservation/describe!) [:routes op :path]))
        requests (atom []) responses (atom [])
        button (.locator writer (str "#" (name op) "-reservation-slot-s1"))
        action (edn/read-string (.getAttribute button "data-gesso-live-optimistic"))
        request-listener (reify Consumer (accept [_ r] (when (and (= url (.url ^Request r)) (= "POST" (.method ^Request r))) (swap! requests conj r))))
        response-listener (reify Consumer (accept [_ r] (when (and (= url (.url ^Response r)) (= "POST" (.method (.request ^Response r)))) (swap! responses conj r))))]
    (.onRequest writer request-listener)
    (.onResponse writer response-listener)
    (try
      (.click button)
      (.waitForCondition writer (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @responses)))))
      (let [^Response response (first @responses)
            ^Request request (.request response)
            command (protocol/wire->command (edn/read-string (get (codec/form-decode (.postData request)) transport/command-parameter)))
            marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
            settlement (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
        (wait-status! writer status)
        (wait-status! reader status)
        {:command command :action action :settlement settlement :http-status (.status response)
         :csrf-matches? (= (:csrf-token credential) (.headerValue request "x-gesso-proving-csrf"))
         :posts (count @requests) :responses (count @responses) :writer (snapshot writer) :reader (snapshot reader)})
      (finally (.offRequest writer request-listener) (.offResponse writer response-listener)))))

(defn- attempt-reader-write! [^Page reader base credential original]
  ;; Page-associated APIRequestContext shares the reader's real browser cookie.
  ;; Supply the reader's own CSRF token, not a writer cookie or fake control.
  (let [command (protocol/command (assoc (select-keys original [:arguments :observed-basis])
                                        :operation :slot/release :command-id (identity/command-id (random-uuid))
                                        :execution-id (identity/execution-id (random-uuid))))
        path (get-in (reservation/describe!) [:routes :slot/release :path])
        response (.post (.request reader) (str base path)
                        (doto (RequestOptions/create)
                          (.setHeader "content-type" "application/x-www-form-urlencoded")
                          (.setHeader "x-gesso-proving-csrf" (:csrf-token credential))
                          (.setData (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))}))))]
    (try {:command command :action original :status (.status response) :body (.text response)
          :cache-control (get (.headers response) "cache-control") :reader (snapshot reader)}
         (finally (.dispose response)))))

(defn- reader-scope! [^Page reader base subscriptions reader-events!]
  ;; The page-associated API client shares the reader's authenticated cookie.
  (let [{:keys [fragment-route stream-route]} reservation/surface
        request! (fn [path scope allowed?]
                   (let [query (str "scope=" scope)
                         response (.get (.request reader) (str base path "?" query))]
                     (try
                       (merge {:path path :query query :status (.status response)}
                              (if allowed?
                                {:cache-control (get (.headers response) "cache-control")
                                 :fragment (xml/parse (ByteArrayInputStream. (.body response)))}
                                {:body (.text response)}))
                       (finally (.dispose response)))))
        before (snapshot reader) subscribed (subscriptions)
        start (count (reader-events!))
        allowed (request! fragment-route "s1" true)
        denied [(request! fragment-route "other" false) (request! stream-route "other" false)]
        foreign (->> (drop start (reader-events!))
                     (filterv #(and (#{:authorize :query} (first %)) (= "other" (nth % 2 nil)))))]
    {:allowed allowed :denied denied :foreign-events foreign
     :subscriptions [subscribed (subscriptions)] :before before :after (snapshot reader)}))

(defn- observe! [{:keys [base artifact writer reader subscriptions admissions! cut! writer-report! reader-events! writer-samples!]}]
  (let [expected (expected-assets artifact)
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})
        contexts (atom [])
        context! #(let [ctx (chromium/new-context! harness)] (swap! contexts conj ctx) ctx)]
    (try
      (let [w (open-page! (context!) base expected :writer writer)
            r (open-page! (context!) base expected :reader reader)
            wp (:page w) rp (:page r)
            _ (.waitForCondition ^Page wp (reify BooleanSupplier (getAsBoolean [_] (= 2 (subscriptions)))))
            subscribed (subscriptions)
            before (cut!)
            reserve (click! wp rp base writer :slot/reserve "reserved")
            after-reserve (cut!)
            reader-scope (reader-scope! rp base subscriptions reader-events!)
            release-action (edn/read-string (.getAttribute (.locator ^Page wp "#release-reservation-slot-s1") "data-gesso-live-optimistic"))
            denied (attempt-reader-write! rp base reader release-action)
            after-denial (cut!)
            release (click! wp rp base writer :slot/release "available")
            after-release (cut!)]
        (doseq [ctx @contexts] (chromium/assert-clean! ctx))
        {:pages [(:facts w) (:facts r)] :subscriptions subscribed
         :cuts [before after-reserve after-denial after-release]
         :transitions [reserve release] :denied denied :admissions (admissions!) :writer-report (writer-report!)
         :reader-scope reader-scope :writer-samples (writer-samples!)})
      (finally (try (doseq [ctx (reverse @contexts)] (chromium/close-context! ctx))
                    (finally (chromium/stop! harness)))))))

(defn execute! [path built]
  (let [verify! #(build/verify-generated-artifact! (entrypoint/compile-browser-assembly! (reservation/browser-declaration)) path)
        _ (when-not (= built (verify!)) (throw (ex-info "Reservation artifact changed before execution." {})))
        counts (ref t/*initial-report-counters*) facts (atom nil)]
    (binding [t/*report-counters* counts installed/*browser-artifact* path
              installed/*browser-observe!* #(reset! facts (observe! %))]
      (t/test-vars [#'installed/installed-reserve-release-preserves-original-frame]))
    (prn {:reservation-browser-counts @counts})
    (contract/compare! built (verify!) (assoc @facts :receipt built :passed? (and (= 1 (:test @counts)) (zero? (+ (:fail @counts) (:error @counts))))))))

(defn build-and-execute!
  ([] (:report (build-and-execute! (constantly nil))))
  ([require-inputs!]
   (fixture/with-temp-dir
    (fn [dir]
      (require-inputs!)
      (let [path (fixture/child-path dir "reservation.js")
            built (build/build-application-artifact! (reservation/browser-declaration) path
                    {:realization-options-var 'gesso.assurance.example.reservation-browser/realization-options})]
        (require-inputs!)
        (let [report (execute! path built)
              verified (build/verify-generated-artifact! (entrypoint/compile-browser-assembly! (reservation/browser-declaration)) path)]
          (require-inputs!)
          {:report report :built built :verified verified}))))))

(defn -main [& args]
  (try
    (if (seq args)
      (let [[path] args]
        (prn (execute! path (build/verify-generated-artifact! (entrypoint/compile-browser-assembly! (reservation/browser-declaration)) path))))
      (prn (build-and-execute!)))
    (finally (shutdown-agents))))
