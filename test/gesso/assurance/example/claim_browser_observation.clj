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

(defn- click-claim! [^Page page base expected-action]
  (let [responses (atom [])]
    (.onResponse page (reify Consumer
                        (accept [_ response]
                          (when (and (= (str base "/operations/request/claim") (.url ^Response response))
                                     (= "POST" (.method (.request ^Response response))))
                            (swap! responses conj response)))))
    ;; Do not manufacture IDs or invoke a transport helper. The actual HTMX
    ;; bridge must construct and submit this command from the clicked element.
    (.click (.locator page "#claim-request"))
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
      (is (= :confirmed (:resolution settled)))
      (chromium/wait-for-js! page "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'helper-1' && !document.getElementById('claim-request')")
      (chromium/wait-for-js! page "() => window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0")
      (is (= 1 (count @responses)))
      {:command command :settlement settled})))

(defn- observe-page! [harness base bytes expected-action principal eligible? & [submit?]]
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
        (let [result (when submit? (click-claim! page base expected-action))]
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
      (observe-page! harness base bytes expected-action "helper-1" true true)
      (finally (chromium/stop! harness)))))

(defn -main [& [artifact-path mode]]
  (when-not (contains? #{nil "submit"} mode)
    (throw (ex-info "Unknown browser qualification mode." {:mode mode})))
  (when-not (and artifact-path (.isFile (io/file artifact-path)))
    (throw (ex-info "Supply the actual compiled Claim browser artifact and its adjacent receipt." {})))
  (let [counts (ref t/*initial-report-counters*)]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-browser-observer* (when-not (= "submit" mode) observe!)
              recovery/*source-owned-claim-browser-submit* (when (= "submit" mode) submit!)]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (t/do-report (assoc @counts :type :summary))
    (shutdown-agents)
    (System/exit (if (zero? (+ (:fail @counts) (:error @counts))) 0 1))))
