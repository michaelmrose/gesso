(ns gesso.live.browser.chromium-ownership-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.microsoft.playwright Browser BrowserContext Tracing]
           [java.lang.reflect InvocationHandler Proxy]))

(defn- interface-double [^Class interface dispatch]
  (Proxy/newProxyInstance
   (.getClassLoader interface) (into-array Class [interface])
   (reify InvocationHandler
     (invoke [_ _ method args]
       (if-let [f (get dispatch (.getName method))]
         (apply f (seq args))
         (throw (ex-info "Unexpected Playwright invocation"
                         {:method (.getName method)})))))))

(defn- thrown-by [f]
  (try (f) nil (catch Throwable error error)))

(deftest context-initialization-failure-reclaims-unpublished-context-test
  (let [calls (atom [])
        failure (ex-info "diagnostic installation failed" {})
        context (interface-double
                 BrowserContext
                 {"setDefaultTimeout" (fn [_] (swap! calls conj :timeout) nil)
                  "setDefaultNavigationTimeout" (fn [_] (swap! calls conj :navigation) nil)
                  "addInitScript" (fn [_] (swap! calls conj :init) (throw failure))
                  "close" (fn [] (swap! calls conj :close) nil)})
        browser (interface-double Browser {"newContext" (constantly context)})]
    (is (identical? failure (thrown-by #(chromium/new-context! {:browser browser}))))
    (is (= [:timeout :navigation :init :close] @calls))))

(deftest failed-trace-stop-still-closes-context-test
  (let [calls (atom [])
        trace-error (ex-info "trace stop failed" {})
        close-error (ex-info "context close failed" {})
        tracing (interface-double Tracing {"stop" (fn [] (swap! calls conj :stop) (throw trace-error))})
        context (interface-double BrowserContext
                                  {"tracing" (constantly tracing)
                                   "close" (fn [] (swap! calls conj :close) (throw close-error))})
        state (atom {:trace-active? true})
        error (thrown-by #(chromium/close-context! {:context context :state state}))]
    (is (identical? trace-error error))
    (is (= [:stop :close] @calls))
    (is (false? (:trace-active? @state)))
    (is (= [close-error] (vec (.getSuppressed ^Throwable error))))))

(deftest successful-context-transfers-ownership-until-explicit-close-test
  (let [calls (atom [])
        record (fn [label] (fn [& _] (swap! calls conj label) nil))
        tracing (interface-double Tracing {"stop" (record :stop)})
        context (interface-double
                 BrowserContext
                 {"setDefaultTimeout" (record :timeout)
                  "setDefaultNavigationTimeout" (record :navigation)
                  "addInitScript" (record :init)
                  "onConsoleMessage" (record :console)
                  "onWebError" (record :web-error)
                  "onRequestFailed" (record :request-failed)
                  "onPage" (record :page)
                  "tracing" (constantly tracing)
                  "close" (record :close)})
        browser (interface-double Browser {"newContext" (constantly context)})
        owner (chromium/new-context! {:browser browser})]
    (is (identical? context (:context owner)))
    (is (= [:timeout :navigation :init :console :web-error :request-failed :page] @calls))
    (swap! (:state owner) assoc :trace-active? true)
    (is (nil? (chromium/close-context! owner)))
    (is (= [:timeout :navigation :init :console :web-error :request-failed :page :stop :close] @calls))
    (is (false? (:trace-active? @(:state owner))))))
