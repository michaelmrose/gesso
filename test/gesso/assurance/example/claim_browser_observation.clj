(ns gesso.assurance.example.claim-browser-observation
  "Explicit Chromium lane for the source-owned Claim host. Never substitute
   HTTP-only observations when Chromium fails to load the application."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :as t :refer [is]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec]
            [clojure.xml :as xml])
  (:import [com.microsoft.playwright BrowserContext Page Response]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.util Arrays]
           [java.util.function Consumer BooleanSupplier]))

(defn- capture-claim! [^Page page base]
  (let [responses (atom [])]
    (.onResponse page (reify Consumer
                        (accept [_ response]
                          (when (and (= (str base "/operations/request/claim") (.url ^Response response))
                                     (= "POST" (.method (.request ^Response response))))
                            (swap! responses conj response)))))
    responses))

(defn- finish-claim! [^Page page responses expected-action expected-resolution]
    (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @responses)))))
    (let [^Response response (first @responses)
          encoded (get (codec/form-decode (.postData (.request response))) transport/command-parameter)
          command (protocol/wire->command (edn/read-string encoded))
          marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
          settled (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
      (is (= 200 (.status response)))
      (is (= (select-keys expected-action [:operation :arguments :observed-basis])
             (select-keys command [:operation :arguments :observed-basis])))
      (is (= (:command-id command) (:command-id settled)))
      (is (= (:execution-id command) (:execution-id settled)))
      (is (= expected-resolution (:resolution settled)))
      (chromium/wait-for-js! page "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'helper-1' && !document.getElementById('claim-request')")
      (chromium/wait-for-js! page "() => window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0")
      (is (= 1 (count @responses)))
      {:command command :settlement settled}))

(defn- click-claim! [^Page page base expected-action]
  (let [responses (capture-claim! page base)]
    (.click (.locator page "#claim-request"))
    (finish-claim! page responses expected-action :confirmed)))

(defn- pending-claim! [^Page page base expected-action check-held! release!]
  (let [responses (capture-claim! page base)
        pending-js "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'pending' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'unassigned' && window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 1"]
    (try
      (.click (.locator page "#claim-request"))
      (chromium/wait-for-js! page pending-js)
      (is (empty? @responses))
      ;; The server independently observes the unchanged physical state
      ;; while the actual browser execution is visibly provisional.
      (check-held!)
      (is (true? (chromium/evaluate page pending-js)))
      (is (empty? @responses))
      (finally (release!)))
    (finish-claim! page responses expected-action :confirmed)))

(defn- observe-page! [harness base bytes expected-action principal eligible? & [act!]]
  (let [context (chromium/new-context! harness)
        responses (atom [])]
    (try
      ;; The installed fixture's trusted resolver uses these headers. The
      ;; separate contexts are not evidence of production authentication.
      (.setExtraHTTPHeaders ^BrowserContext (:context context)
                            {"fixture-principal" principal "fixture-gate" "yes"})
      (let [page (chromium/new-page! context)]
        (.onResponse ^Page page
                     (reify Consumer
                       (accept [_ response]
                         (when (= (str base "/claim-assets/runtime.js") (.url ^Response response))
                           (swap! responses conj response)))))
        (let [response (.navigate ^Page page (str base "/claim-observer"))]
          (is (= 200 (.status ^Response response))))
        (chromium/wait-for-js! page "() => !!window.htmx && !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'open'")
        (is (= 1 (count @responses)))
        (when-let [^Response response (first @responses)]
          (is (= 200 (.status response)))
          (is (Arrays/equals ^bytes bytes ^bytes (.body response))))
        (is (= "unassigned" (chromium/evaluate page "() => document.querySelector('#request-list-l1 [data-field=helper]').textContent")))
        (is (= (if eligible? 1 0) (.count (.locator ^Page page "#claim-request"))))
        (if eligible?
          (let [button (.locator ^Page page "#claim-request")]
            (is (.isVisible button))
            (is (.isEnabled button))
            (is (= "/operations/request/claim" (.getAttribute button "hx-post")))
            (is (= expected-action (edn/read-string (.getAttribute button "data-gesso-live-optimistic")))))
          (do
            (is (zero? (.count (.locator ^Page page "[data-gesso-live-optimistic]"))))
            (is (not (.contains (.content ^Page page) "boot-csrf")))))
        (let [result (when act! (act! page))]
          (is (true? (chromium/assert-clean! context)))
          result))
      (finally (chromium/close-context! context)))))

(defn observe! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true)
      (observe-page! harness base bytes expected-action "reader" false)
      (finally (chromium/stop! harness)))))

(defn submit! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true #(click-claim! % base expected-action))
      (finally (chromium/stop! harness)))))

(defn pending! [base artifact-path expected-action check-held! release!]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true
                     #(pending-claim! % base expected-action check-held! release!))
      (finally (release!) (chromium/stop! harness)))))

(defn compete! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true
        (fn [^Page a]
          (observe-page! harness base bytes expected-action "helper-2" true
            (fn [^Page b]
              (let [ra (capture-claim! a base) rb (capture-claim! b base)]
                ;; Both pages are live before either command. The server
                ;; barrier holds the stale preparation until the winner commits.
                (.click (.locator b "#claim-request"))
                (.click (.locator a "#claim-request"))
                [(finish-claim! a ra expected-action :confirmed)
                 (finish-claim! b rb expected-action :rejected)])))))
      (finally (chromium/stop! harness)))))

(defn -main [& [artifact-path mode]]
  (when-not (contains? #{nil "submit" "compete" "pending"} mode)
    (throw (ex-info "Unknown browser qualification mode." {:mode mode})))
  (when-not (and artifact-path (.isFile (io/file artifact-path)))
    (throw (ex-info "Supply the actual compiled Claim browser artifact and its adjacent receipt." {})))
  (let [counts (ref t/*initial-report-counters*)]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-browser-observer* (when (nil? mode) observe!)
              recovery/*source-owned-claim-browser-submit* (when (= "submit" mode) submit!)
              recovery/*source-owned-claim-compete* (when (= "compete" mode) compete!)
              recovery/*source-owned-claim-pending* (when (= "pending" mode) pending!)]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (t/do-report (assoc @counts :type :summary))
    (shutdown-agents)
    (System/exit (if (zero? (+ (:fail @counts) (:error @counts))) 0 1))))
