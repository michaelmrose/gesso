(ns gesso.live.outbox.physical-slow-reader-test
  "Finite loopback pressure on the actual blocking JDK listener, not a
   production throughput claim or a universal socket write deadline."
  (:require [clojure.test :refer [deftest is]]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.core :as live]
            [gesso.live.dispatch :as dispatch]
            [gesso.live.outbox.host :as host]
            [gesso.live.source :as source])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net InetSocketAddress Socket URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]))

(def ^:private frame-size (* 2 1024 1024))
(def ^:private observation-ms 10000)

(defn- await! [sample! pred]
  (let [deadline (+ (System/nanoTime) (* observation-ms 1000000))]
    (loop []
      (sample!)
      (cond (pred) true
            (>= (System/nanoTime) deadline) false
            :else (do (Thread/sleep 25) (recur))))))

(defn- slow-socket! [^Socket socket port]
  (.setReceiveBufferSize socket 4096)
  (.setSoTimeout socket 5000)
  (.connect socket (InetSocketAddress. "127.0.0.1" (int port)) 5000)
  (let [out (.getOutputStream socket)
        in (.getInputStream socket)]
    (.write out (.getBytes (str "GET /pressure-events HTTP/1.1\r\n"
                               "Host: 127.0.0.1:" port "\r\n"
                               "Authorization: slow\r\n\r\n") StandardCharsets/US_ASCII))
    (.flush out)
    ;; Consume precisely the HTTP headers, with no buffered body read.
    (loop [header ""]
      (when (>= (count header) 8192)
        (throw (ex-info "Unexpected response header size" {})))
      (if (.endsWith header "\r\n\r\n")
        header
        (let [b (.read in)]
          (when (neg? b) (throw (ex-info "Socket closed before headers" {})))
          (recur (str header (char b))))))))

(deftest stalled-physical-reader-retires-source-and-releases-listener-after-abort
  (let [comment (.repeat "x" frame-size)
        expected-line (str ": " comment)
        timed-out (atom 0)
        ops (fixture/standard-operations)
        surface [:main (fixture/rendered-operation-button (fixture/render-context ops)
                              :request/claim "/operations/request/claim")]
        config {:xtdb-config {} :source-id "gesso/physical-pressure" :rules-context {}
                :http-jdk {:threads 4 :drain-timeout-ms 5000}
                :worker-options {:worker-id "physical-pressure" :poll-ms 20 :max-items 1}
                :live-options {:rules [{:when-topic :request
                                       :expand (fn [_ c] [(select-keys c [:topic :id :change/kind])])}]
                               :source-options {:coalesce-window-ms 0 :max-active-consumers 2
                                                :max-pending-puts-per-consumer 2}
                               :dispatch-options {:threads 1 :queue-size 2 :on-overflow :throw}}
                :authorized-sse {:path "/pressure-events" :max-connections 2
                                 :max-pending-authorizations 2
                                 :authorize-subscription
                                 (fn [req] (when (#{"slow" "healthy"} (get-in req [:headers "authorization"]))
                                             {:topic :request :id "pressure"}))
                                 :sse-options {:keepalive-ms 100 :keepalive-comment comment
                                               :frame-write-timeout-ms 1500
                                               :debug-fn #(when (= :gesso.live.sse/frame-write-timed-out (:event %))
                                                            (swap! timed-out inc))}}}]
    (fixture/with-surfaced-application
      {:request-board surface}
      (fn [{:keys [assembly]}]
        (let [started (host/start! assembly (fn [_] (g/html-response surface)) config)
              sys (:gesso.live/system started) src (:source sys) dispatcher (:dispatcher sys)
              route (get started host/sse-status-key) listener (get started host/listener-key)
              samples (atom []) reads (atom 0)
              sample! (fn [] (swap! samples conj
                              {:occupied ((:occupied-count route))
                               :consumers (:active-consumer-count (source/stats src))
                               :pending (:pending-consumer-put-count (source/stats src))
                               :queue (:queue-size (dispatch/stats dispatcher))
                               :writers ((:active-count listener))}))
              request! (fn [client] (.send ^HttpClient client
                              (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/pressure-events")))
                                  (.header "authorization" "healthy") (.timeout (Duration/ofSeconds 5)) .build)
                              (HttpResponse$BodyHandlers/ofInputStream)))]
          (try
            (with-open [client (HttpClient/newHttpClient) slow (Socket.)]
              (let [response (request! client)]
                (is (= 200 (.statusCode response)))
                (with-open [body (.body response)
                            reader (BufferedReader. (InputStreamReader. body StandardCharsets/UTF_8))]
                  (let [reading (future
                                  (try
                                    (loop []
                                      (when-let [line (.readLine reader)]
                                        (when (= expected-line line) (swap! reads inc))
                                        (recur)))
                                    (catch java.io.IOException _ nil)))]
                    (try
                      (is (await! sample! #(pos? @reads)))
                      (is (.startsWith (slow-socket! slow (:port listener)) "HTTP/1.1 200"))
                      (is (await! sample! #(= 2 ((:occupied-count route)))))
                      (is (await! sample! #(and (pos? @timed-out)
                                                 (= 1 ((:occupied-count route)))
                                                 (= 1 (:active-consumer-count (source/stats src))))))
                      ;; Logical retirement does not establish physical write completion.
                      (sample!)
                      (let [before @reads]
                        (is (await! sample! #(> @reads before))))
                      (is (not (.isClosed slow)))
                      (is (= 1 @timed-out))
                      (let [cut {:route ((:occupied-count route))
                                 :source (:active-consumer-count (source/stats src))
                                 :listener ((:active-count listener))}]
                        (prn :before-socket-abort cut)
                        (is (= {:route 1 :source 1 :listener 2} cut)))
                      (.close slow)
                      (is (await! sample! #(= 1 ((:active-count listener)))))
                      (is (= 1 ((:occupied-count route))))
                      (let [replacement (request! client)]
                        (with-open [replacement-body (.body replacement)]
                          (is (= 200 (.statusCode replacement)))
                          (is (await! sample! #(= 2 ((:occupied-count route)))))))
                      (finally (.close body) (deref reading 5000 ::timeout)))))))
            (is (await! sample! #(and (zero? ((:active-count listener)))
                                       (zero? ((:occupied-count route)))
                                       (zero? (:active-consumer-count (source/stats src))))))
            (let [high (apply merge-with max @samples)]
              (prn :physical-pressure {:samples (count @samples) :high-water high
                                       :frame-bytes (+ frame-size 4) :healthy-frames @reads
                                       :write-timeouts @timed-out})
              (is (= 2 (:occupied high) (:consumers high)))
              (is (<= (:pending high) 4))
              (is (<= (:queue high) 2))
              (is (<= (:writers high) 4)))
            (finally (host/stop! started)))
          (is ((:drained? listener)))
          (is ((:drained? route)))
          (is (live/closed? sys))
          (is (dispatch/closed? dispatcher))
          (is (zero? (:queue-size (dispatch/stats dispatcher))))
          (is (zero? (:pending-consumer-put-count (source/stats src)))))))))
