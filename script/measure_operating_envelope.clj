(require '[clojure.test :as t]
         '[gesso.live.outbox.bounded-backlog-test :as backlog]
         '[gesso.live.outbox.resource-pressure-test :as pressure]
         '[gesso.live.outbox.http-test :as http]
         '[gesso.live.outbox.physical-slow-reader-test :as physical]
         '[gesso.live.outbox.http-jdk-test :as jdk])
(let [vars [#'backlog/bounded-backlog-drains-across-slow-consumer-retirement-and-rejoin
            #'pressure/bounded-async-pressure-preserves-commit-and-authorization
            #'pressure/interrupted-durable-worker-requires-explicit-lease-recovery
            #'http/real-http-client-disconnect-releases-sse-capacity-test
            #'http/real-http-sse-active-capacity-returns-503-without-eviction-test
            #'http/real-http-sse-pending-authorization-capacity-returns-503-test
            #'http/stalled-sse-keepalive-retires-route-slot-and-source-interest-test
            #'http/sustained-scheduled-source-release-pressure-remains-bounded-test
            #'physical/stalled-physical-reader-retires-source-and-releases-listener-after-abort
            #'jdk/physical-jdk-executor-queue-bounded-and-cleared-test]
      results (mapv (fn [v]
                      (let [counters (ref t/*initial-report-counters*)
                            start (System/nanoTime)]
                        (println "BEGIN" (str v)) (flush)
                        (binding [t/*report-counters* counters] (t/test-vars [v]))
                        (let [r (assoc @counters :var (str v) :elapsed-ms (quot (- (System/nanoTime) start) 1000000))]
                          (println "RESULT" (pr-str r)) (flush) r))) vars)
      totals (apply merge-with + (map #(select-keys % [:test :pass :fail :error]) results))]
  (println "TOTAL" (pr-str totals)) (flush)
  (shutdown-agents)
  (System/exit (if (every? #(and (= 1 (:test %)) (pos? (:pass %)) (zero? (+ (:fail %) (:error %)))) results) 0 1)))
