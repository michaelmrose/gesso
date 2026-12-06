(ns gesso.assurance.operational-envelope
  "Finite reviewed reference workload, not a production SLA or total resource bound."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def reference-tests
  {"gesso.live.outbox.bounded-backlog-test"
   #{"bounded-backlog-drains-across-slow-consumer-retirement-and-rejoin"}
   "gesso.live.outbox.resource-pressure-test"
   #{"bounded-async-pressure-preserves-commit-and-authorization"
     "interrupted-durable-worker-requires-explicit-lease-recovery"}
   "gesso.live.outbox.http-test"
   #{"real-http-client-disconnect-releases-sse-capacity-test"
     "real-http-sse-active-capacity-returns-503-without-eviction-test"
     "real-http-sse-pending-authorization-capacity-returns-503-test"
     "stalled-sse-keepalive-retires-route-slot-and-source-interest-test"
     "sustained-scheduled-source-release-pressure-remains-bounded-test"}
   "gesso.live.outbox.physical-slow-reader-test"
   #{"stalled-physical-reader-retires-source-and-releases-listener-after-abort"}
   "gesso.live.outbox.http-jdk-test"
   #{"physical-jdk-executor-queue-bounded-and-cleared-test"}})

(def reference-test-ids (readers/test-ids reference-tests))
(def aleph-test-ids
  (readers/test-ids
   {"gesso.live.outbox.http-aleph-integration-test"
    #{"real-aleph-http1-final-write-enables-owned-drain-test"
      "real-aleph-stream-writer-requires-separate-producer-quiescence-test"
      "real-aleph-http1-bounded-in-flight-readmission-test"}}))

(def limits {:wall-ms 180000 :peak-rss-kib 3145728 :heap-mib 1800})

(defn reference-matches? [binding report]
  (and (= #{:scope :run-fingerprint :limits :elapsed-ms :peak-rss-kib :exit-code
            :java-feature :os :timezone :tests} (set (keys report)))
       (= :reviewed-reference-envelope-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= limits (:limits report)) (= 25 (:java-feature report)) (= "Linux" (:os report))
       (= "America/Los_Angeles" (:timezone report)) (= 0 (:exit-code report))
       (integer? (:elapsed-ms report)) (<= 1 (:elapsed-ms report) (:wall-ms limits))
       (integer? (:peak-rss-kib report)) (<= 1 (:peak-rss-kib report) (:peak-rss-kib limits))
       (readers/complete-tests? reference-test-ids (:tests report))))

(defn aleph-matches? [binding report]
  (and (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-aleph-envelope-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? aleph-test-ids (:tests report))))
