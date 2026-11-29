(ns gesso.live.browser.chromium-ownership-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.browser.chromium :as chromium])
  (:import [com.microsoft.playwright Browser BrowserContext JSHandle Page Playwright Tracing]
           [java.lang.ref WeakReference]
           [java.lang.reflect InvocationHandler Proxy]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute]))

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

(deftest page-instrumentation-failure-reclaims-unpublished-page-test
  (let [calls (atom [])
        failure (ex-info "page crash listener failed" {})
        close-error (ex-info "page close failed" {})
        page (interface-double Page
                               {"hashCode" (constantly (int 17))
                                "onCrash" (fn [_] (swap! calls conj :crash) (throw failure))
                                "close" (fn [] (swap! calls conj :close) (throw close-error))})
        context (interface-double BrowserContext {"newPage" (constantly page)})
        state (atom {:instrumented-pages []})
        error (thrown-by #(chromium/new-page! {:context context :state state}))]
    (is (identical? failure error))
    (is (= [:crash :close] @calls))
    (is (= [close-error] (vec (.getSuppressed ^Throwable error))))))

(deftest successful-page-transfers-ownership-test
  (let [calls (atom [])
        page (interface-double Page
                               {"hashCode" (constantly (int 19))
                                "onCrash" (fn [_] (swap! calls conj :crash) nil)
                                "close" (fn [] (swap! calls conj :close) nil)})
        context (interface-double BrowserContext {"newPage" (constantly page)})
        state (atom {:instrumented-pages []})]
    (is (identical? page (chromium/new-page! {:context context :state state})))
    (is (= [:crash] @calls))
    (.close ^Page page)
    (is (= [:crash :close] @calls))))

(deftest successful-waits-release-returned-js-handles-test
  (let [calls (atom [])
        handles (atom 0)
        page (interface-double
              Page
              {"waitForFunction" (fn [& args]
                                   (let [id (swap! handles inc)]
                                     (swap! calls conj [:wait id (vec args)])
                                     (interface-double
                                      JSHandle
                                      {"dispose" (fn [] (swap! calls conj [:dispose id]) nil)})))})]
    (is (identical? page (chromium/wait-for-js! page "() => true")))
    (is (identical? page (chromium/wait-for-js! page "x => x" "value")))
    (is (= [[:wait 1 ["() => true"]] [:dispose 1]
            [:wait 2 ["x => x" "value"]] [:dispose 2]] @calls))))

(deftest wait-handle-disposal-failure-is-not-silenced-test
  (let [failure (ex-info "handle disposal failed" {})
        handle (interface-double JSHandle {"dispose" (fn [] (throw failure))})
        page (interface-double Page {"waitForFunction" (constantly handle)})]
    (is (identical? failure (thrown-by #(chromium/wait-for-js! page "true"))))
    (is (identical? failure (thrown-by #(chromium/wait-for-js! page "x => x" true))))))

(deftest failed-crash-listener-installation-remains-retryable-test
  (let [attempts (atom 0)
        listener (atom nil)
        failure (ex-info "first crash listener installation failed" {})
        page (interface-double
              Page
              {"hashCode" (constantly (int 23))
               "onCrash" (fn [callback]
                           (if (= 1 (swap! attempts inc))
                             (throw failure)
                             (reset! listener callback))
                           nil)
               "url" (constantly "http://example.invalid/crashed")})
        state (atom {:instrumented-pages [] :page-crashes []})
        instrument! (ns-resolve 'gesso.live.browser.chromium 'instrument-page!)]
    (is (identical? failure (thrown-by #(instrument! state page))))
    (is (empty? (:instrumented-pages @state)))
    (is (identical? page (instrument! state page)))
    (is (identical? page (instrument! state page)))
    (is (= 2 @attempts) "Retry once; successful installation is idempotent")
    (when-let [callback @listener]
      (.accept ^java.util.function.Consumer callback page))
    (is (= [{:kind :page-crash :page-url "http://example.invalid/crashed"}]
           (chromium/browser-errors {:state state})))))

(deftest instrumentation-tracks-exact-weak-page-identities-test
  (let [calls (atom [])
        page (fn [label]
               (interface-double Page
                                 {"hashCode" (constantly (int 31))
                                  "equals" (constantly false)
                                  "onCrash" (fn [_] (swap! calls conj label) nil)}))
        a (page :a)
        b (page :b)
        cleared (doto (WeakReference. (Object.)) .clear)
        state (atom {:instrumented-pages [cleared]})
        instrument! (ns-resolve 'gesso.live.browser.chromium 'instrument-page!)]
    (instrument! state a)
    (instrument! state b)
    (instrument! state a)
    (instrument! state b)
    (is (= [:a :b] @calls))
    (let [refs (:instrumented-pages @state)]
      (is (= 2 (count refs)))
      (is (every? #(instance? WeakReference %) refs))
      (when (every? #(instance? WeakReference %) refs)
        (is (identical? a (.get ^WeakReference (first refs))))
        (is (identical? b (.get ^WeakReference (second refs))))))
    (is (not (contains? (chromium/diagnostics {:state state}) :instrumented-pages)))))

(deftest stop-reports-all-resource-cleanup-failures-test
  (let [calls (atom [])
        browser-error (ex-info "browser close failed" {})
        playwright-error (ex-info "driver close failed" {})
        browser (interface-double Browser
                                  {"close" (fn [] (swap! calls conj :browser) (throw browser-error))})
        playwright (interface-double Playwright
                                     {"close" (fn [] (swap! calls conj :playwright) (throw playwright-error))})
        error (thrown-by #(chromium/stop! {:browser browser :playwright playwright}))]
    (is (= [:browser :playwright] @calls))
    (is (= :cleanup-failed (:error/kind (ex-data error))))
    (is (= [:browser :playwright] (:resources (ex-data error))))
    (is (identical? browser-error (ex-cause error)))
    (is (= [playwright-error] (vec (.getSuppressed ^Throwable error))))))

(deftest stop-preserves-single-failure-and-success-test
  (let [calls (atom [])
        failure (ex-info "driver close failed" {})
        browser (interface-double Browser {"close" (fn [] (swap! calls conj :browser) nil)})
        playwright (interface-double Playwright
                                     {"close" (fn [] (swap! calls conj :playwright) (throw failure))})
        error (thrown-by #(chromium/stop! {:browser browser :playwright playwright}))]
    (is (= [:browser :playwright] @calls))
    (is (= [:playwright] (:resources (ex-data error))))
    (is (identical? failure (ex-cause error)))
    (is (empty? (.getSuppressed ^Throwable error)))
    (is (nil? (chromium/stop! {:browser browser})))
    (is (= [:browser :playwright :browser] @calls))))

(deftest timeout-diagnostics-belong-to-exact-page-identity-test
  (let [timeout (com.microsoft.playwright.TimeoutError. "predicate timed out")
        page (fn [url]
               (interface-double Page
                                 {"hashCode" (constantly (int 41))
                                  "equals" (constantly true)
                                  "onCrash" (constantly nil)
                                  "url" (constantly url)
                                  "evaluate" (constantly {})
                                  "waitForFunction" (fn [& _] (throw timeout))}))
        a (page "http://example.invalid/a")
        b (page "http://example.invalid/b")
        a-state (atom {:instrumented-pages [] :page-crashes [{:page-url "a"}]})
        b-state (atom {:instrumented-pages [] :page-crashes [{:page-url "b"}]})
        instrument! (ns-resolve 'gesso.live.browser.chromium 'instrument-page!)]
    (instrument! a-state a)
    (instrument! b-state b)
    (doseq [[p state url] [[a a-state "http://example.invalid/a"]
                           [b b-state "http://example.invalid/b"]]]
      (let [error (thrown-by #(chromium/wait-for-js! p "false"))]
        (is (identical? timeout (ex-cause error)))
        (is (= :wait-for-js-timeout (:error/kind (ex-data error))))
        (is (= url (get-in (ex-data error) [:page :url])))
        (is (= (:page-crashes @state)
               (get-in (ex-data error) [:diagnostics :page-crashes])))))))

(deftest linux-browser-temp-root-is-short-private-and-owned-test
  (when (= "Linux" (System/getProperty "os.name"))
    (let [start-var (ns-resolve 'gesso.live.browser.chromium 'start-in-root!)
          env-fn (ns-resolve 'gesso.live.browser.chromium 'browser-env)
          inherited (str "/tmp/" (apply str (repeat 120 "x")))
          observed (atom [])
          launch (fn [_ root]
                   (swap! observed conj root)
                   {:temp-root root})
          a (with-redefs-fn {start-var launch} #(chromium/start!))
          b (with-redefs-fn {start-var launch} #(chromium/start!))
          ^Path outside (Files/createTempFile "gs-outside-" ".txt"
                                              (make-array FileAttribute 0))
          no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]
      (try
        (is (= [(:temp-root a) (:temp-root b)] @observed))
        (is (not= (:temp-root a) (:temp-root b)))
        (doseq [^Path root @observed]
          (let [env (env-fn {"TMPDIR" inherited "TMP" inherited "TEMP" inherited
                             "PATH" "unchanged"} root)]
            (is (= "/tmp" (str (.getParent root))))
            (is (< (count (.getBytes (str root "/org.chromium.Chromium.XXXXXX/SingletonSocket")
                                     java.nio.charset.StandardCharsets/UTF_8)) 108))
            (is (= #{java.nio.file.attribute.PosixFilePermission/OWNER_READ
                     java.nio.file.attribute.PosixFilePermission/OWNER_WRITE
                     java.nio.file.attribute.PosixFilePermission/OWNER_EXECUTE}
                   (set (Files/getPosixFilePermissions root no-follow))))
            (is (= (repeat 3 (str root)) (map env ["TMPDIR" "TMP" "TEMP"])))
            (is (= "unchanged" (get env "PATH")))))
        (Files/createSymbolicLink (.resolve ^Path (:temp-root a) "profile-link") outside
                                  (make-array FileAttribute 0))
        (is (nil? (chromium/stop! a)))
        (is (not (Files/exists (:temp-root a) no-follow)))
        (is (Files/exists (:temp-root b) no-follow))
        (is (Files/exists outside no-follow))
        (finally
          (chromium/stop! a)
          (chromium/stop! b)
          (Files/deleteIfExists outside)))
      (is (not (Files/exists (:temp-root b) no-follow))))))

(deftest linux-browser-start-failure-reclaims-temp-root-test
  (when (= "Linux" (System/getProperty "os.name"))
    (let [start-var (ns-resolve 'gesso.live.browser.chromium 'start-in-root!)
          observed (atom nil)
          failure (ex-info "launch failed" {})
          launch (fn [_ root]
                   (reset! observed root)
                   (throw failure))]
      (is (identical? failure
                      (with-redefs-fn {start-var launch}
                        #(thrown-by chromium/start!))))
      (is (some? @observed))
      (is (not (Files/exists @observed (make-array LinkOption 0)))))))

(deftest linux-browser-stop-reclaims-temp-root-after-close-error-test
  (when (= "Linux" (System/getProperty "os.name"))
    (let [root ((ns-resolve 'gesso.live.browser.chromium 'short-temp-root!))
          failure (ex-info "close failed" {})
          browser (interface-double Browser {"close" #(throw failure)})]
      (try
        (let [error (thrown-by #(chromium/stop! {:browser browser :temp-root root}))]
          (is (= [:browser] (:resources (ex-data error))))
          (is (identical? failure (ex-cause error)))
          (is (not (Files/exists root (make-array LinkOption 0)))))
        (finally (chromium/stop! {:temp-root root}))))))
