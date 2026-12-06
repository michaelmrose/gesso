(ns gesso.live.outbox.claim-browser-fixture
  "Opt-in Chromium observer of the assembled multi-record Claim fixture.
   Uses the production Live runtime and pinned HTMX/SSE assets; no synthetic
   invalidation, direct refresh trigger, or manual fragment fetch."
  (:require [clojure.edn :as edn]
            [clojure.data.json :as json]
            [clojure.xml :as xml]
            [clojure.test :refer [is]]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.claim-http-fixture :as http]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.microsoft.playwright BrowserContext Page Request Response]
           [com.microsoft.playwright.options Cookie SameSiteAttribute]
           [java.util.function BooleanSupplier Consumer]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(defn- open-context! [harness base issued subscribed?]
  (let [context (chromium/new-context! harness)]
    (try
      (.addCookies ^BrowserContext (:context context)
                   [(doto (Cookie. "gesso-proving-session" (:session-id issued))
                      (.setUrl (str base "/")) (.setHttpOnly true)
                      (.setSameSite SameSiteAttribute/STRICT))])
      (let [page (chromium/new-page! context)]
        (chromium/navigate! page (str base "/claim-observer"))
        (chromium/wait-for-js! page "() => !!window.htmx && !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'open'")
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
        body (.postData request)
        _ (when-not (seq body)
            (throw (ex-info "Physical Claim POST has no managed command body."
                            {:status (.status response) :reason :missing-command-body})))
        command (http/decode-claim-post body)
        marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
        settlement (protocol/wire->settlement
                    (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
    (is (= csrf (.headerValue request "x-gesso-proving-csrf")))
    (is (http/matching-exchange? action command settlement))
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
            (is (= (:command result) (http/decode-claim-post (.postData ^Request (first @(:posts capture)))))))
          (is (= [0 0] (mapv #(count @(get reader-capture %)) [:posts :responses])))
          results))
      (finally (doseq [{:keys [context]} (reverse @opened)] (chromium/close-context! context))))))

(defn close! [{:keys [context harness]}]
  (try (chromium/close-context! context) (finally (chromium/stop! harness))))
