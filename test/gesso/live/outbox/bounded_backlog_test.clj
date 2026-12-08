(ns gesso.live.outbox.bounded-backlog-test
  "Bounded physical outbox workload with source-consumer fault/rejoin.
   Source acceptance and fresh reads are not browser adoption."
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.core :as live]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.cycle :as cycle]
            [gesso.live.outbox.discovery :as discovery]
            [gesso.live.source :as source]
            [manifold.stream :as s]
            [xtdb.api :as xt]
            [gesso.live.outbox.physical-fixture :as physical]))

(deftest bounded-backlog-drains-across-slow-consumer-retirement-and-rejoin
  (let [source-id "gesso/test-bounded-backlog"
        ids (mapv (fn [n] (java.util.UUID/fromString
                            (format "00000000-0000-0000-0000-%012d" n)))
                  (range 1 10))
        request-id #(str "request-" %)
        system (live/create {:rules [{:when-topic :request
                                     :expand (fn [_ change]
                                               [(select-keys change [:topic :id :change/kind])])}]
                             :source-options {:coalesce-window-ms 0
                                              :max-active-consumers 2
                                              :max-pending-puts-per-consumer 2
                                              :max-recorded-errors 8}
                             :dispatch-options {:threads 1 :queue-size 8 :on-overflow :throw}})
        src (:source system)]
    (try
      (with-open [node (physical/start-model-node! {:requests ["_id" "status"]})]
        (let [plan (outbox/prepare! {:intent-ids ids :source-id source-id
                                     :operation :request/claim :purpose :gesso.live/refresh}
                                    (mapv (fn [id] {:topic :request :id (request-id id)
                                                    :change/kind :updated}) ids))
              requests (mapv (fn [id] {:xt/id (request-id id) :status :claimed}) ids)
              rows! #(xt/q node "SELECT * FROM gesso_live_outbox")
              counts! #(frequencies (map :gesso.live.outbox/status (rows!)))
              run! (fn [budget]
                     (cycle/process-cycle! node system {} source-id
                                           {:worker-id "bounded-worker" :max-items budget}))
              check! (fn [result expected]
                       (is (= :cycle-completed (:status result)))
                       (is (= (count expected) (:processed result) (:dispatch-accepted result)))
                       (is (= expected (mapv :intent-id (:results result)))))
              slow (source/changes src)
              healthy (source/changes src)]
          (xt/execute-tx node (into (vec (:guard-ops plan))
                                    [(into [:put-docs :requests] requests) (:tx-op plan)]))
          (is (= {:pending 9} (counts!)))
          (is (= 2 (:active-consumer-count (source/stats src))))
          ;; The healthy reader takes before each synchronous dispatch; the
          ;; other never reads, so it must retire at the third invalidation.
          (doseq [i (range 3)]
            (let [read (s/take! healthy)
                  id (nth ids i)
                  result (run! 1)]
              (check! result [id])
              (is (= (request-id id) (:id (deref read 1500 ::timeout))))
              (is (= {:pending (- 8 i) :dispatch-accepted (inc i)} (counts!)))
              (is (= (if (< i 2) (inc i) 0)
                     (:pending-consumer-put-count (source/stats src))))))
          (is (s/closed? slow))
          (is (not (s/closed? healthy)))
          (is (= 1 (:active-consumer-count (source/stats src))))
          (is (= 1 (:slow-consumer-retire-count (source/stats src))))
          (is (= [2] (mapv :pending-puts (filter #(= :slow-consumer-retired (:kind %))
                                                 (source/errors src)))))
          (s/close! healthy)
          (is (zero? (:active-consumer-count (source/stats src))))
          ;; No reader receives these notices. Durable acknowledgment is
          ;; source acceptance, not a per-reader delivery receipt.
          (check! (run! 3) (subvec ids 3 6))
          (is (= {:pending 3 :dispatch-accepted 6} (counts!)))
          (let [rejoined (source/changes src)]
            (try
              (is (= 1 (:active-consumer-count (source/stats src))))
              ;; Acquire the complete current state rather than depending
              ;; on missed invalidations or a replay cursor.
              (is (= (set requests) (set (xt/q node "SELECT * FROM requests"))))
              (let [reads (mapv (fn [_] (s/take! rejoined)) (range 3))]
                (check! (run! 3) (subvec ids 6 9))
                (is (= (mapv request-id (subvec ids 6 9))
                       (mapv (fn [read] (:id (deref read 1500 ::timeout))) reads))))
              (is (= {:dispatch-accepted 9} (counts!)))
              (is (= 9 (count (set (map :gesso.live.outbox/dispatch-receipt-id (rows!))))))
              (is (every? uuid? (map :gesso.live.outbox/dispatch-receipt-id (rows!))))
              (is (empty? (:candidates (discovery/discover-eligible! node {:source-id source-id}))))
              (is (zero? (:processed (run! 3))))
              (is (= 9 (:accepted-count (source/stats src))))
              (is (= 1 (:slow-consumer-retire-count (source/stats src))))
              (is (zero? (:pending-consumer-put-count (source/stats src))))
              (finally (s/close! rejoined))))
          (is (zero? (:active-consumer-count (source/stats src))))
          (is (zero? (:pending-consumer-put-count (source/stats src))))))
      (finally (live/close! system)))))
