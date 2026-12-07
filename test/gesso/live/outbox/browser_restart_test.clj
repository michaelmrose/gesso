(ns gesso.live.outbox.browser-restart-test
  "v2122: Verify denied SSE subscriptions across a physical host restart.

   The replacement host binds the SAME port, reopens the SAME local XTDB
   log/storage, and provides a newly owned Live source/worker. The browser
   reconnects both EventSource streams and delivers progression-correlated
   HTTP/HTMX refreshes to each unchanged page. The per-tab configRequest
   observer checks outgoing headers separately and associates each header
   with an actual successful HTTP response and authoritative HTML. The child
   server independently logs the test-only tab marker and exact received
   progression for every fragment read. Physical denial probes reject missing,
   lookalike, duplicate and query-only session credentials before and after
   recovery, without increasing active SSE interest. This covers process death,
   not an entire machine, disk, or network partition."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression.http]
            [manifold.stream :as stream])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net InetSocketAddress ServerSocket URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.file Files Path]
           [java.nio.charset StandardCharsets]
           [java.time Duration]
           [java.util.concurrent TimeUnit]))

(def ^:private panel "v2109-browser-panel")

;; Allow cold JVM loading and persistent XTDB leader startup under parallel
;; Ygg load. This is only the readiness budget, not a browser or SSE wait.
(def ^:private child-startup-timeout-ms 240000)

(defn- capture-dom-js [tab-id]
  (str "() => { window.__v2121={"
       "tab:" (pr-str tab-id) ","
       "root:document.querySelector('[data-gesso-live-fragment]'),"
       "listener:document.querySelector('[data-gesso-live-invalidation]'),"
       "href:location.href,headers:[],responses:[]};"
       "document.addEventListener('htmx:configRequest',function(event){"
       "const detail=event.detail;"
       "if(detail && detail.elt && "
       "detail.elt.hasAttribute('data-gesso-live-fragment')){"
       "detail.headers['X-Gesso-Test-Tab']=window.__v2121.tab;"
       "window.__v2121.headers.push(detail.headers && detail.headers["
       (pr-str progression.http/request-header-name)
       "]);}});"
       "document.addEventListener('htmx:afterRequest',function(event){"
       "const detail=event.detail;"
       "if(detail && detail.elt && "
       "detail.elt.hasAttribute('data-gesso-live-fragment')){"
       "window.__v2121.responses.push({"
       "header:detail.requestConfig && detail.requestConfig.headers && "
       "detail.requestConfig.headers["
       (pr-str progression.http/request-header-name)
       "],tab:detail.requestConfig && detail.requestConfig.headers && "
       "detail.requestConfig.headers['X-Gesso-Test-Tab'],"
       "status:detail.xhr && detail.xhr.status,"
       "successful:detail.successful === true,"
       "body:detail.xhr && detail.xhr.responseText"
       "});}});"
       "return !!window.__v2121.root && !!window.__v2121.listener; }"))

(def ^:private stable-dom-js
  "() => window.__v2121.root === document.querySelector('[data-gesso-live-fragment]') && window.__v2121.listener === document.querySelector('[data-gesso-live-invalidation]') && window.__v2121.href === location.href")

(defn- wait-for-page-header! [page expected from-index]
  (chromium/wait-for-js!
   page (str "() => window.__v2121.headers.slice(" from-index
             ").includes(" (pr-str expected) ")")))

(defn- wait-for-page-response! [page expected status from-index]
  (chromium/wait-for-js!
   page (str "() => window.__v2121.responses.slice(" from-index
             ").some(response => response.header === " (pr-str expected)
             " && response.tab === window.__v2121.tab"
             " && response.status === 200 && response.successful"
             " && typeof response.body === 'string'"
             " && response.body.includes("
             (pr-str (str "data-authoritative-status=\"" (name status) "\""))
             "))")))

(defn- wait-for-status! [page status]
  (chromium/wait-for-js!
   page (str "() => document.getElementById('" panel
             "')?.getAttribute('data-authoritative-status') === '"
             (name status) "'")))

(defn- independent-tab-fragment-reads? [fragments status progression tab-ids]
  (every? (fn [tab]
            (some (fn [{observed :status header :header received :tab}]
                    (and (= status observed)
                         (= progression header)
                         (= tab received)))
                  fragments))
          tab-ids))

(defn- eventual! [f timeout-ms]
  (let [deadline (+ (System/nanoTime) (* 1000000 timeout-ms))]
    (loop []
      (if-let [value (f)]
        value
        (when (< (System/nanoTime) deadline)
          (Thread/sleep 100)
          (recur))))))

(defn- random-loopback-port []
  (with-open [socket (ServerSocket.)]
    (.bind socket (InetSocketAddress. "127.0.0.1" 0))
    (.getLocalPort socket)))

(defn- http! [^HttpClient client base path]
  (let [req (-> (HttpRequest/newBuilder (URI/create (str base path)))
                (.timeout (Duration/ofSeconds 20))
                .GET .build)
        resp (.send client req (HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "Child HTTP request failed"
                      {:path path :status (.statusCode resp)
                       :body (.body resp)})))
    (if (= path "/control/stop")
      (do
        (when-not (= "stopping" (.body resp))
          (throw (ex-info "Incomplete child shutdown response" {:body (.body resp)})))
        {:status :stopping})
      (edn/read-string (.body resp)))))

(def ^:private denied-session-probes
  ;; No probe presents the one exact authorized session cookie. The test-only
  ;; callback must not authorize a substring, duplicate, or query parameter.
  [{:label :missing-cookie :path "/live/events"}
   {:label :longer-value :path "/live/events"
    :cookie "v2109-test-session=10"}
   {:label :lookalike-name :path "/live/events"
    :cookie "not-v2109-test-session=1"}
   {:label :duplicate-name :path "/live/events"
    :cookie "v2109-test-session=1; v2109-test-session=0"}
   {:label :query-only :path "/live/events?v2109-test-session=1"}])

(defn- probe-sse-denial! [^HttpClient client base {:keys [label path cookie]}]
  (let [builder (-> (HttpRequest/newBuilder (URI/create (str base path)))
                    (.timeout (Duration/ofSeconds 10)))
        _ (when cookie (.header builder "Cookie" cookie))
        response (.send client (.build (.GET builder))
                        (HttpResponse$BodyHandlers/ofString))]
    (is (= 403 (.statusCode response))
        (str "Denied SSE probe must return HTTP 403: " label))
    (is (= "Forbidden" (.body response))
        (str "Denied SSE probe must not become an SSE stream: " label))))

(defn- verify-denials-with-two-interests! [^HttpClient client base]
  (is (= 2 (:active (http! client base "/control/status")))
      "Both authorized SSE connections must be present beforehand")
  (doseq [probe denied-session-probes]
    (probe-sse-denial! client base probe))
  (is (= 2 (:active (http! client base "/control/status")))
      "Denied HTTP attempts must not acquire a Live SSE interest"))

(defn- stop-child! [child]
  (when-let [^Process p (:process child)]
    (when (.isAlive p)
      (.destroyForcibly p)
      (when-not (.waitFor p 15 TimeUnit/SECONDS)
        (throw (ex-info "Child JVM did not terminate after forced shutdown"
                        {:pid (.pid p)}))))))

(defn- await-child! [^Process proc ^Path ready ^Path log phase]
  ;; Startup owns the process until a ready handle is returned to the caller.
  (try
    (let [running? (eventual!
                    #(or (and (Files/exists ready
                                             (make-array java.nio.file.LinkOption 0))
                              (.isAlive proc))
                         (when-not (.isAlive proc)
                           (throw (ex-info "Child JVM terminated before HTTP readiness"
                                           {:phase phase
                                            :exit (.exitValue proc)
                                            :log (slurp (.toFile log))}))))
                    child-startup-timeout-ms)]
      (when-not running?
        (throw (ex-info "Child JVM startup timeout" {:phase phase
                                                      :timeout-ms child-startup-timeout-ms
                                                      :log (slurp (.toFile log))})))
      {:process proc :log log :phase phase})
    (catch Throwable failure
      (try
        (stop-child! {:process proc})
        (catch Throwable cleanup-error
          (when-not (identical? failure cleanup-error)
            (.addSuppressed failure cleanup-error))))
      (throw failure))))

(defn- start-child! [^Path root port phase]
  (let [java (str (System/getProperty "java.home") "/bin/java")
        ready (.resolve root (str phase ".ready.edn"))
        log (.resolve root (str phase ".log"))
        cmd [java "-Xmx1536m"
             "--add-opens=java.base/java.nio=ALL-UNNAMED"
             "--enable-native-access=ALL-UNNAMED"
             "-Dio.netty.tryReflectionSetAccessible=true"
             "-Dio.netty.noUnsafe=false"
             "-cp" (System/getProperty "java.class.path")
             "clojure.main" "-m"
             "gesso.live.outbox.browser-restart-child"
             phase (str root) (str port) (str ready)]
        pb (ProcessBuilder. (into-array String cmd))]
    (.redirectErrorStream pb true)
    (.redirectOutput pb (.toFile log))
    (await-child! (.start pb) ready log phase)))

(defn- delete-root! [^Path root]
  (doseq [f (reverse (file-seq (.toFile root)))]
    (io/delete-file f true)))

(defn- run-cleanups! [steps]
  ;; A failed browser close must not leave child JVMs or HTTP clients alive.
  (when-let [failure
             (reduce (fn [first-error step]
                       (try
                         (step)
                         first-error
                         (catch Throwable error
                           (if first-error
                             (do
                               (when-not (identical? first-error error)
                                 (.addSuppressed ^Throwable first-error error))
                               first-error)
                             error))))
                     nil steps)]
    (throw failure)))

(deftest cleanup-attempts-all-owners-after-failure-test
  (let [observed (atom [])
        first-error (ex-info "context close failed" {})
        second-error (ex-info "child cleanup failed" {})
        caught (try
                 (run-cleanups! [(fn [] (swap! observed conj :context) (throw first-error))
                                 (fn [] (swap! observed conj :browser))
                                 (fn [] (swap! observed conj :child) (throw second-error))
                                 (fn [] (swap! observed conj :client))
                                 (fn [] (swap! observed conj :storage))])
                 nil
                 (catch Throwable error error))]
    (is (identical? first-error caught))
    (is (= [:context :browser :child :client :storage] @observed))
    (is (= [second-error] (vec (.getSuppressed ^Throwable caught))))))

(deftest readiness-failure-reclaims-unpublished-child-test
  (let [root (Files/createTempDirectory
              "gesso-child-readiness-failure-"
              (make-array java.nio.file.attribute.FileAttribute 0))
        log (.resolve root "child.log")
        ready (.resolve root "child.ready.edn")
        java (str (System/getProperty "java.home") "/bin/java")
        pb (ProcessBuilder.
            (into-array String [java "-cp" (System/getProperty "java.class.path")
                                "clojure.main" "-e" "(Thread/sleep 120000)"]))
        failure (InterruptedException. "readiness polling interrupted")]
    (.redirectErrorStream pb true)
    (.redirectOutput pb (.toFile log))
    (let [proc (.start pb)]
      (try
        (is (.isAlive proc))
        (let [caught (with-redefs [eventual! (fn [_ timeout-ms]
                                               (is (= 240000 timeout-ms))
                                               (throw failure))]
                       (try (await-child! proc ready log "interrupted")
                            nil
                            (catch Throwable error error)))]
          (is (identical? failure caught))
          (is (not (.isAlive proc))
              "A child not returned to its caller must be reclaimed by startup"))
        (finally
          (run-cleanups! [#(stop-child! {:process proc})
                          #(delete-root! root)]))))))

(defn- open-http-interest! [^HttpClient client base]
  ;; Keep the body open across the subsequent mutation, but require
  ;; response headers before publishing the first invalidation.
  (let [request (-> (HttpRequest/newBuilder (URI/create (str base "/live/events")))
                    (.header "Cookie" "v2109-test-session=1") .GET .build)]
    (.sendAsync client request (HttpResponse$BodyHandlers/ofInputStream))))

(defn- observe-http-invalidation! [response-future]
  (let [response (.get ^java.util.concurrent.CompletableFuture response-future
                       15 TimeUnit/SECONDS)]
    (with-open [body (.body response)
                reader (BufferedReader.
                        (InputStreamReader. body StandardCharsets/UTF_8))]
      (is (= 200 (.statusCode response)))
      (let [task (future
                   (loop [lines []]
                     (let [line (.readLine reader)]
                       (cond
                         (nil? line) (throw (ex-info "SSE ended before invalidation" {}))
                         (empty? line) (if (some #(str/starts-with? % "data: ") lines)
                                         lines (recur []))
                         :else (recur (conj lines line))))))
            lines (try (deref task 10000 ::timeout)
                       (finally (future-cancel task)))]
        (when (= ::timeout lines)
          (throw (ex-info "SSE invalidation timed out" {})))
        (is (some #{"event: live-update"} lines))
        (let [data (first (filter #(str/starts-with? % "data: ") lines))
              payload (edn/read-string (subs data 6))
              requirement (progression/wire->requirement (:progression payload))]
          (is (= "v2109-browser-request" (get-in payload [:invalidation :id])))
          (is (= :request (get-in payload [:invalidation :topic])))
          (is (some? requirement))
          (is (= requirement (progression/wire->requirement
                              (get-in payload [:invalidation :progression]))))
          (progression.http/encode-request-progression requirement))))))

(defn- verify-http-phase! [^HttpClient client base path status tab-ids]
  (let [interests (mapv (fn [_] (open-http-interest! client base)) tab-ids)]
    (try
      (is (true? (eventual! #(= 2 (:active (http! client base "/control/status")))
                            10000)))
      (doseq [interest interests]
        (is (= 200 (.statusCode (.get ^java.util.concurrent.CompletableFuture interest
                                     10 TimeUnit/SECONDS)))
            "Quiet SSE headers must arrive before the mutation"))
      (verify-denials-with-two-interests! client base)
      (let [mutation (http! client base path)]
        (is (= status (:status mutation)))
        (doseq [[interest tab-id] (map vector interests tab-ids)]
          (let [header (observe-http-invalidation! interest)
                request (-> (HttpRequest/newBuilder (URI/create (str base "/fragment")))
                            (.timeout (Duration/ofSeconds 20))
                            (.header progression.http/request-header-name header)
                            (.header "X-Gesso-Test-Tab" tab-id) .GET .build)
                response (.send client request (HttpResponse$BodyHandlers/ofString))]
            (is (= (:expected-header mutation) header))
            (is (= 200 (.statusCode response)))
            (is (str/includes? (.body response)
                               (str "data-authoritative-status=\"" (name status) "\"")))))
        (let [observed (http! client base "/control/status")]
          (is (= status (:domain observed)))
          (is (independent-tab-fragment-reads? (:fragments observed) status
                                               (:expected-header mutation) tab-ids)))
        mutation)
      (finally
        ;; Also cancel unresolved responses if admission or mutation failed.
        (doseq [interest interests]
          (if (and (.isDone interest) (not (.isCompletedExceptionally interest)))
            (.close ^java.io.InputStream (.body (.getNow interest nil)))
            (.cancel interest true)))))))

(deftest quiet-restart-child-stream-flushes-headers-before-first-frame-test
  (let [start-http! (requiring-resolve 'gesso.live.outbox.browser-restart-child/start-http!)
        port (random-loopback-port)
        base (str "http://127.0.0.1:" port)
        body (stream/stream 1)
        server (start-http! port (fn [_] {:status 200
                                          :headers {"content-type" "text/event-stream"}
                                          :body body}) (fn [] nil))
        client (HttpClient/newHttpClient)
        response (open-http-interest! client base)]
    (try
      (let [received (.get ^java.util.concurrent.CompletableFuture response
                           5 TimeUnit/SECONDS)]
        (with-open [in (.body received)]
          (is (= 200 (.statusCode received)))
          (is (not (stream/closed? body))
              "The producer is still quiet and open when headers arrive")))
      (finally
        (run-cleanups! [#(stream/close! body)
                        #(.cancel response true)
                        #((:stop! server))
                        #(.shutdownNow ^HttpClient client)])))))

(deftest loopback-writers-preserve-quiet-source-only-response-test
  ;; Exercise each real loopback writer, including the exact restart child.
  (doseq [[label start] [[:restart (fn [handler]
                                    (let [port (random-loopback-port)
                                          server ((requiring-resolve 'gesso.live.outbox.browser-restart-child/start-http!)
                                                  port handler (fn [] nil))]
                                      {:base (str "http://127.0.0.1:" port)
                                       :close! (:stop! server)}))]
                         [:integration (fn [handler]
                                         (let [server ((requiring-resolve 'gesso.live.outbox.browser-integration/start-loopback!) handler)]
                                           {:base (:url server) :close! (:close! server)}))]
                         [:http (fn [handler]
                                  ((requiring-resolve 'gesso.live.outbox.http-test/start-http!) handler))]]]
    (let [body (stream/stream 1)
          server (start (fn [_] {:status 200
                                 :headers {"content-type" "text/event-stream"}
                                 :body (stream/source-only body)}))
          client (HttpClient/newHttpClient)
          request (-> (HttpRequest/newBuilder (URI/create (str (:base server) "/live/events")))
                      (.timeout (Duration/ofSeconds 10)) .GET .build)
          pending (.sendAsync client request (HttpResponse$BodyHandlers/ofString))
          frame "event: live-update\ndata: after-idle\n\n"]
      (try
        (is (true? (eventual! #(pos? (:pending-takes (stream/description body))) 5000))
            (str label " starts a pending take"))
        (Thread/sleep 750)
        (is (not (stream/closed? body)) (str label " remains open after polling"))
        (is (= 1 (:pending-takes (stream/description body))) (str label " retains one take"))
        (is (true? (deref (stream/put! body frame) 2000 false)) (str label " accepts frame"))
        (stream/close! body)
        (let [response (.get pending 5 TimeUnit/SECONDS)]
          (is (= 200 (.statusCode response)) (str label " status"))
          (is (= frame (.body response)) (str label " delivers frame")))
        (finally
          (run-cleanups! [#(stream/close! body)
                          #(.cancel pending true)
                          #((:close! server))
                          #(.shutdownNow client)]))))))

(deftest http-sse-reopens-persistent-xtdb-after-host-kill-test
  ;; Independently qualify the exact child used by the strict browser test.
  ;; These are JDK HTTP clients, not browser tabs or automatic reconnection.
  (let [root (Files/createTempDirectory
              "gesso-http-restart-"
              (make-array java.nio.file.attribute.FileAttribute 0))
        port (random-loopback-port)
        base (str "http://127.0.0.1:" port)
        client (HttpClient/newHttpClient)
        child* (atom nil)
        tab-ids (mapv (fn [_] (str (random-uuid))) (range 2))]
    (try
      (let [initial (start-child! root port "initial")
            _ (reset! child* initial)
            first-status (http! client base "/control/status")
            _ (is (= :pending (:domain first-status)))
            claim (verify-http-phase! client base "/control/claim" :claimed tab-ids)
            process ^Process (:process initial)]
        (.destroyForcibly process)
        (is (.waitFor process 20 TimeUnit/SECONDS))
        (is (not= 0 (.exitValue process)))
        (let [reopened (start-child! root port "reopened")
              _ (reset! child* reopened)
              recovered (http! client base "/control/status")]
          (is (not= (:pid first-status) (:pid recovered)))
          (is (= :claimed (:domain recovered)))
          (let [done (verify-http-phase! client base "/control/done" :done tab-ids)]
            (is (not= (:expected-header claim) (:expected-header done))))
          (is (= {:status :stopping} (http! client base "/control/stop")))
          (let [process ^Process (:process reopened)]
            (is (.waitFor process 30 TimeUnit/SECONDS))
            (is (= 0 (.exitValue process))
                (slurp (.toFile (:log reopened)))))))
      (finally
        (run-cleanups! [#(stop-child! @child*)
                        #(.shutdownNow ^HttpClient client)
                        #(delete-root! root)])))))

(deftest browser-survives-physical-host-jvm-kill-and-reopens-persistent-xtdb-test
  (let [root (Files/createTempDirectory
              "gesso-v2122-denied-sse-restart-"
              (make-array java.nio.file.attribute.FileAttribute 0))
        port (random-loopback-port)
        base (str "http://127.0.0.1:" port)
        client (HttpClient/newHttpClient)
        initial* (atom nil)
        reopened* (atom nil)
        harness* (atom nil)
        context* (atom nil)]
    (try
      (let [first-child (start-child! root port "initial")
            _ (reset! initial* first-child)
            first-status (http! client base "/control/status")
            harness (chromium/start! {:args ["--no-sandbox"
                                             "--disable-dev-shm-usage"]})
            _ (reset! harness* harness)
            ctx (chromium/new-context! harness)
            _ (reset! context* ctx)
            ;; Separate physical tabs share the same authorized browser session,
            ;; but each owns its own EventSource, HTMX root, and pending state.
            tabs [(chromium/new-page! ctx) (chromium/new-page! ctx)]
            tab-ids (mapv (fn [_] (str (random-uuid))) tabs)]
        (is (= :pending (:domain first-status)))
        (is (= 2 (count (set tab-ids))))
        (doseq [[page tab-id] (map vector tabs tab-ids)]
          (chromium/navigate! page (str base "/"))
          (chromium/wait-for-js!
           page "() => window.__v2109 && window.__v2109.runtime === true && window.__v2109.opens >= 1")
          (wait-for-status! page :pending)
          ;; Keep the precise original nodes and URL in each page. A reload
          ;; or silently remounted root in either tab invalidates the evidence.
          (is (true? (chromium/evaluate page (capture-dom-js tab-id)))))
        (is (true?
             (eventual!
              #(= 2 (:active (http! client base "/control/status")))
              10000))
            "Both independent EventSource subscriptions must be active")
        (verify-denials-with-two-interests! client base)
        (let [claim (http! client base "/control/claim")]
          (is (= :claimed (:status claim)))
          (is (string? (:expected-header claim)))
          (doseq [page tabs]
            (wait-for-status! page :claimed)
            (wait-for-page-header! page (:expected-header claim) 0)
            (wait-for-page-response! page (:expected-header claim) :claimed 0))
          (is (true?
               (eventual!
                #(independent-tab-fragment-reads?
                  (:fragments (http! client base "/control/status"))
                  :claimed (:expected-header claim) tab-ids)
                10000))
              "Both distinct tab IDs must be received with exact claim progression")
          (let [old-pid (:pid first-status)
                old-opens (mapv #(long (chromium/evaluate
                                        % "() => window.__v2109.opens")) tabs)]
            ;; Kill the ENTIRE child JVM. No orderly Biff/Live/XTDB close.
            ;; Both pages stay open in Chromium throughout the interruption.
            (.destroyForcibly ^Process (:process first-child))
            (is (.waitFor ^Process (:process first-child)
                          20 TimeUnit/SECONDS))
            (is (not= 0 (.exitValue ^Process (:process first-child))))
            (let [second-child (start-child! root port "reopened")
                  _ (reset! reopened* second-child)
                  recovered (http! client base "/control/status")]
              (is (not= old-pid (:pid recovered)))
              (is (= :claimed (:domain recovered))
                  "The replacement JVM must reopen the persisted XTDB change")
              (doseq [[page opens] (map vector tabs old-opens)]
                (chromium/wait-for-js!
                 page (str "() => window.__v2109.opens > " opens))
                (is (true? (chromium/evaluate page stable-dom-js))))
              (is (true?
                   (eventual!
                    #(= 2 (:active (http! client base "/control/status")))
                    10000))
                  "Both EventSource sessions must reconnect to the new JVM")
              (verify-denials-with-two-interests! client base)
              ;; Clear only diagnostics caused by the intentionally lost host,
              ;; after BOTH independent EventSource connections are reopened.
              (chromium/clear-diagnostics! ctx)
              (let [baselines (mapv #(long (chromium/evaluate
                                           % "() => window.__v2109.refreshes")) tabs)
                    header-baselines (mapv #(long (chromium/evaluate
                                                  % "() => window.__v2121.headers.length")) tabs)
                    response-baselines (mapv #(long (chromium/evaluate
                                                    % "() => window.__v2121.responses.length")) tabs)
                    done (http! client base "/control/done")]
                (is (= :done (:status done)))
                (is (string? (:expected-header done)))
                (is (not= (:expected-header claim) (:expected-header done))
                    "The post-restart write must advance the source requirement")
                (doseq [[page baseline header-baseline response-baseline]
                        (map vector tabs baselines header-baselines
                             response-baselines)]
                  (wait-for-status! page :done)
                  (wait-for-page-header! page (:expected-header done)
                                         header-baseline)
                  (wait-for-page-response! page (:expected-header done)
                                           :done response-baseline)
                  (is (> (long (chromium/evaluate
                                page "() => window.__v2109.refreshes"))
                         baseline))
                  (is (true? (chromium/evaluate page stable-dom-js))))
                (is (true?
                     (eventual!
                      #(independent-tab-fragment-reads?
                        (:fragments (http! client base "/control/status"))
                        :done (:expected-header done) tab-ids)
                      10000))
                    "Both distinct tab IDs must be received with new source progression")
                (is (= :done (:domain (http! client base "/control/status"))))
                (is (true? (chromium/assert-clean! ctx))))))))
      (finally
        (run-cleanups!
         [(fn [] (when-let [ctx @context*] (chromium/close-context! ctx)))
          (fn [] (when-let [harness @harness*] (chromium/stop! harness)))
          (fn []
            (when @reopened*
              (try (http! client base "/control/stop")
                   (catch Throwable _ nil))
              (let [^Process proc (:process @reopened*)]
                (is (.waitFor proc 30 TimeUnit/SECONDS)
                    "Replacement host must shut down normally")
                (when-not (.isAlive proc)
                  (is (zero? (.exitValue proc))
                      (str "Replacement host shutdown log: "
                           (slurp (.toFile (:log @reopened*)))))))))
          #(stop-child! @initial*)
          #(stop-child! @reopened*)
          #(.shutdownNow ^HttpClient client)
          #(delete-root! root)])))))
