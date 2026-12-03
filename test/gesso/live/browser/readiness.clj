(ns gesso.live.browser.readiness
  "Fail-closed loopback navigation probe shared by real-browser test gates."
  (:require [clojure.string :as str]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.util IdentityHashMap]))

(def ^:private probe-path "/__gesso_outbox_browser_probe")
(def ^:private probe-html
  "<!doctype html><html><body><p id=\"gesso-browser-probe\">ready</p></body></html>")

(defn navigation-failure-reason
  "Classify a real Playwright navigation failure; never infer app success.

   Inspect the cause chain because Playwright and Gesso's Chromium wrapper
   may add contextual exceptions. Only the browser's explicit policy error
   is classified as an administrative navigation block; all other failures
   remain independent errors that must be diagnosed, not skipped."
  [error]
  (let [seen (IdentityHashMap.)]
    (loop [^Throwable cause error]
      (if (or (nil? cause) (.containsKey seen cause))
        :navigation-failed
        (let [message (.getMessage cause)]
          (.put seen cause true)
          (if (and (string? message)
                   (str/includes? message "ERR_BLOCKED_BY_ADMINISTRATOR"))
            :managed-navigation-block
            (recur (.getCause cause))))))))

(defn- start-probe-server! []
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        response (.getBytes probe-html StandardCharsets/UTF_8)]
    (.createContext
     server probe-path
     (reify HttpHandler
       (handle [_ exchange]
         (try
           (.set (.getResponseHeaders exchange) "content-type"
                 "text/html; charset=utf-8")
           (.sendResponseHeaders exchange 200 (alength response))
           (with-open [body (.getResponseBody exchange)]
             (.write body response))
           (finally (.close exchange))))))
    (.start server)
    {:url (str "http://127.0.0.1:" (.getPort (.getAddress server)) probe-path)
     :stop! #(.stop server 0)}))

(defn preflight!
  "Navigate real Chromium to an isolated loopback page and read its DOM.

   The probe does not use Gesso application code or pretend to establish
   convergence. A managed browser block, failure to launch, and unexpected
   probe content all fail closed. The caller retains no browser resources."
  [{:keys [launch-options error-type]}]
  (let [server (start-probe-server!)
        browser* (atom nil)
        context* (atom nil)
        failure* (atom nil)]
    (try
      (let [harness (chromium/start! launch-options)
            _ (reset! browser* harness)
            context (chromium/new-context! harness)
            _ (reset! context* context)
            page (chromium/new-page! context)]
        (try
          (chromium/navigate! page (:url server))
          (catch Throwable cause
            (throw (ex-info
                    "Chromium could not open the local Gesso test origin."
                    {:error/type error-type
                     :reason (navigation-failure-reason cause)}
                    cause))))
        (when-not (= "ready"
                     (chromium/evaluate
                      page "() => document.getElementById('gesso-browser-probe')?.textContent"))
          (throw (ex-info "Unexpected local browser probe content."
                          {:error/type error-type :reason :probe-document-mismatch})))
        {:status :environment-ready
         :browser-executable (str (:chromium-executable harness))
         :browser-convergence-verified? false})
      (catch Throwable cause
        (reset! failure* cause)
        (throw cause))
      (finally
        ;; Cleanup must never erase the original navigation diagnostic.
        ;; A cleanup-only failure also refuses readiness.
        (doseq [cleanup [(fn [] (when-let [context @context*]
                                  (chromium/close-context! context)))
                         (fn [] (when-let [harness @browser*]
                                  (chromium/stop! harness)))
                         (:stop! server)]]
          (try
            (cleanup)
            (catch Throwable cause
              (if-let [^Throwable primary @failure*]
                (when-not (identical? primary cause)
                  (.addSuppressed primary cause))
                (reset! failure* cause)))))
        (when-let [failure @failure*]
          (throw failure))))))
