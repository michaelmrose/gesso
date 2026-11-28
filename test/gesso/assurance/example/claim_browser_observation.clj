(ns gesso.assurance.example.claim-browser-observation
  "Explicit Chromium lane for the source-owned Claim host. Never substitute
   HTTP-only observations when Chromium fails to load the application."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :as t :refer [is]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.microsoft.playwright BrowserContext Page Response]
           [java.nio.file Files]
           [java.util Arrays]
           [java.util.function Consumer]))

(defn- observe-page! [harness base bytes expected-action principal eligible?]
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
        (is (true? (chromium/assert-clean! context))))
      (finally (chromium/close-context! context)))))

(defn observe! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true)
      (observe-page! harness base bytes expected-action "reader" false)
      (finally (chromium/stop! harness)))))

(defn -main [& [artifact-path]]
  (when-not (and artifact-path (.isFile (io/file artifact-path)))
    (throw (ex-info "Supply the actual compiled Claim browser artifact and its adjacent receipt." {})))
  (let [counts (ref t/*initial-report-counters*)]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-browser-observer* observe!]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (t/do-report (assoc @counts :type :summary))
    (shutdown-agents)
    (System/exit (if (zero? (+ (:fail @counts) (:error @counts))) 0 1))))
