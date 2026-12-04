(ns gesso.live.outbox.restart-transport-fixture
  "Finite physical HTTP controls shared by the envelope and restart probes."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [gesso.live.dispatch :as dispatch]
            [gesso.live.outbox.host :as host]
            [gesso.live.progression :as progression]
            [gesso.live.source :as source])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net InetSocketAddress Socket URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]))

(def frame-size (* 2 1024 1024))
(def comment-text (.repeat "x" frame-size))

(defn slow-socket! [^Socket socket port]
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

(defn require! [pred message details]
  (when-not pred (throw (ex-info message details))))

(defn config [subject timeouts]
  {:http-jdk {:threads 4 :drain-timeout-ms 5000}
   :authorized-sse {:path "/pressure-events" :max-connections 2
                    :max-pending-authorizations 2
                    :authorize-subscription
                    (fn [req] (when (#{"slow" "healthy"} (get-in req [:headers "authorization"]))
                                {:topic :request :id subject}))
                    :sse-options {:keepalive-ms 100 :keepalive-comment comment-text
                                  :frame-write-timeout-ms 1500
                                  :debug-fn #(when (= :gesso.live.sse/frame-write-timed-out (:event %))
                                               (swap! timeouts inc))}}})

(defn sample! [started samples]
  (let [sys (:gesso.live/system started)
        stats (source/stats (:source sys))
        route (get started host/sse-status-key)
        listener (get started host/listener-key)
        cut {:route ((:occupied-count route))
             :source (:active-consumer-count stats)
             :authorization ((:pending-authorization-count route))
             :pending (:pending-consumer-put-count stats)
             :queue (:queue-size (dispatch/stats (:dispatcher sys)))
             :listener ((:active-count listener))}]
    (require! (and (<= (:route cut) 2) (<= (:source cut) 2)
                   (<= (:authorization cut) 2) (<= (:pending cut) 4) (<= (:queue cut) 2) (<= (:listener cut) 4))
              "Restart exceeded selected sampled bounds" cut)
    (swap! samples conj cut)
    cut))

(defn await! [started samples pred]
  (let [deadline (+ (System/nanoTime) 10000000000)]
    (loop []
      (let [cut (sample! started samples)]
        (cond (pred cut) cut
              (>= (System/nanoTime) deadline)
              (throw (ex-info "Restart transport observation timed out" cut))
              :else (do (Thread/sleep 25) (recur)))))))

(defn request! [client started authorization]
  (let [listener (get started host/listener-key)]
    (.send ^HttpClient client
           (cond-> (-> (HttpRequest/newBuilder
                        (URI/create (str (:base-url listener) "/pressure-events")))
                       (.timeout (Duration/ofSeconds 5)))
             authorization (.header "authorization" authorization)
             true (.build))
           (HttpResponse$BodyHandlers/ofInputStream))))

(defn with-reader! [started samples f]
  (with-open [client (HttpClient/newHttpClient)]
    (let [denial (request! client started nil)]
      (with-open [body (.body denial)]
        (require! (= 403 (.statusCode denial)) "Unauthorized reader admitted" {})))
    (require! (zero? (:route (sample! started samples))) "Denied reader occupied route" {})
    (let [response (request! client started "healthy")]
      (require! (= 200 (.statusCode response)) "Authorized reader refused" {})
      (with-open [body (.body response)]
        (let [reader (BufferedReader. (InputStreamReader. body StandardCharsets/UTF_8))
              frames (atom 0) event (promise)
              reading (future
                        (try
                          (loop [lines []]
                            (when-let [line (.readLine reader)]
                              (if (str/blank? line)
                                (do
                                  (when (= [(str ": " comment-text)] lines) (swap! frames inc))
                                  (when (= "event: live-update" (first lines))
                                    (require! (and (= 2 (count lines))
                                                   (str/starts-with? (second lines) "data: "))
                                              "Invalidation frame incomplete" {})
                                    (let [payload (edn/read-string (subs (second lines) 6))]
                                      (require! (some? (progression/wire->requirement (:progression payload)))
                                                "Missing wire progression" {})
                                      (deliver event (assoc (:invalidation payload) :progression (:progression payload)))))
                                  (recur []))
                                (recur (conj lines line)))))
                          (catch Throwable e (deliver event {:failure (str e)}))))
              close! (fn [] (.close body)
                       (require! (not= ::timeout (deref reading 5000 ::timeout))
                                 "HTTP reader did not stop" {}))]
          (try
            (await! started samples #(and (= 1 (:route %)) (pos? @frames)))
            (f {:frames frames :event event :close! close!})
            (finally (close!))))))))

(defn cleanup! [started samples]
  (await! started samples #(every? zero? (vals %))))

(defn high-water [samples]
  (apply merge-with max @samples))
