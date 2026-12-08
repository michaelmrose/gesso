(ns gesso.assurance.reference-equal-time-visibility-test
  "XTDB 2.2.1 clock refusal and increasing-time visibility characterization.
   Not an independent replay qualification."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-temporal :as temporal]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Clock Duration Instant ZoneOffset ZonedDateTime)))

(def ^:private t (Instant/parse "2025-01-01T00:00:00Z"))
(defn- put [id v] [:put-docs :probe {:xt/id id :value v}])
(defn- guard [id v]
  ["ASSERT EXISTS (SELECT 1 FROM \"probe\" WHERE _id = ? AND \"value\" = ?)" id v])
(defn- count-guard [id n]
  ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\" WHERE _id = ?)" n id])

(def ^:dynamic *completed-time* nil)
(def ^:private fixed-clock (Clock/fixed (.minusSeconds t 10) ZoneOffset/UTC))
(def ^:private memory-config {:log [:in-memory {:instant-src fixed-clock}]})

(defn- attempt!
  "Schedule increasing explicit times at or after the given floor, or
   deliberately request the previous completed time for a clock refusal."
  [node time ops outcome & [failed-index]]
  (let [previous @*completed-time*
        minimum (.plusNanos ^Instant previous 1000)
        rejected? (= :clock-rejected outcome)
        requested (if rejected? previous (if (.isAfter ^Instant time minimum) time minimum))
        assigned (if rejected? minimum requested)
        id (:tx-id (xt/submit-tx node ops {:system-time requested}))]
    (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
    (let [rows (xt/q node ["SELECT committed, error, system_time FROM xt.txs FOR VALID_TIME ALL FOR SYSTEM_TIME ALL WHERE _id = ?" id])
          {:keys [committed error system-time]} (first rows)
          data (ex-data error)]
      (is (= 1 (count rows)))
      (is (= (true? outcome) committed) (pr-str ops))
      (is (= assigned (if (instance? ZonedDateTime system-time) (.toInstant ^ZonedDateTime system-time) system-time)))
      (cond
        (true? outcome) (is (nil? error))
        rejected? (do (is (= :invalid-system-time (:xtdb.error/code data)))
                      (is (nil? (:tx-op-idx data))))
        :else (do (is (= :xtdb/assert-failed (:xtdb.error/code data)))
                  (when (some? failed-index)
                    (is (= failed-index (:tx-op-idx data)) (pr-str ops))))))
    (reset! *completed-time* assigned)
    id))

(defn- initialize! [node]
  (reset! *completed-time* (.minusSeconds t 3))
  (attempt! node (.minusSeconds t 2) [["CREATE TABLE probe (_id, value)"]] true))

(defn- values-at [node time]
  (into {} (map (juxt :xt/id :value))
        (xt/q node ["SELECT _id, value FROM probe FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ?" time time])))

(defn- seed! [node]
  (initialize! node)
  (attempt! node (.minusSeconds t 1) [(put "old" 1)] true)
  (attempt! node t [(put "same" 1)] true))

(defn- characterize! [node]
  (is (= {"old" 1 "same" 1} (values-at node t)))
  ;; Equal explicit time rejects before evaluating even a failing assertion.
  (attempt! node t [(put "same" 9) ["ASSERT FALSE"]] :clock-rejected)
  (is (= {"old" 1 "same" 1} (values-at node @*completed-time*)))
  ;; Strictly increasing system times expose the transaction's own writes.
  (attempt! node t [(guard "same" 1)] true)
  (attempt! node t [(put "new" 2) (guard "new" 2)] true)
  (attempt! node t [(put "old" 2) (guard "old" 2)] true)
  (is (= {"old" 2 "same" 1 "new" 2} (values-at node @*completed-time*)))
  (attempt! node t [(put "same" 2) (guard "same" 1)] false 1)
  (is (= 1 (get (values-at node @*completed-time*) "same")))
  (attempt! node t [(put "same" 2) (guard "same" 2)] true)
  (is (= 2 (get (values-at node @*completed-time*) "same")))
  (attempt! node t [(put "same" 3) (count-guard "same" 2)] false 1)
  (attempt! node t [(put "same" 3) (count-guard "same" 1)] true)
  (is (= 3 (get (values-at node @*completed-time*) "same")))
  (attempt! node t [(guard "same" 3)] true)
  (attempt! node (.plusSeconds t 1) [(put "same" 4) (guard "same" 4)] true))

(deftest equal-time-assertion-visibility-characterization
  (let [root (Files/createTempDirectory "gesso-equal-time-visibility-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log") :instant-src fixed-clock}]
                :storage [:local {:path (str root "/storage")}]}]
    ;; The historical equal-time replay remains a separate diagnostic.
    (is (= :unsupported-equal-time-assertion
           (:reason (temporal/replay-equal-time [{:system-time t :ops [(put "same" 1)]}
                                                 {:system-time t :ops [(put "same" 2) (guard "same" 2)]}]))))
    (binding [*completed-time* (atom nil)]
      (try
        (with-open [node (xtn/start-node memory-config)]
          (seed! node)
          (characterize! node))
        (let [id (with-open [node (xtn/start-node config)] (seed! node))
              end (with-open [node (xtn/start-node config)]
                    (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                    (characterize! node))]
          (with-open [node (xtn/start-node config)]
            (.awaitSourceBlocking (db/primary-db node) end (Duration/ofSeconds 15))
            (is (= {"old" 1 "same" 1} (values-at node t)))
            (is (= {"old" 2 "same" 4 "new" 2} (values-at node (.plusSeconds t 1))))))
        (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true)))))))

(def ^:private interval-cases
  ;; Prior interval, tentative interval, expected value at an admitted
  ;; increasing system time. Bounds are seconds relative to t, half-open.
  [[[-10 10] [-5 5] 2]
   [[-5 5] [-10 10] 2]
   [[-10 0] [0 5] 2]
   [[0 10] [-5 0] 1]
   [[1 10] [-5 5] 2]
   [[-5 5] [1 10] 1]
   [[-10 -5] [1 10] nil]
   [[0 10] [0 5] 2]
   [[-5 5] [0 10] 2]
   [[0 10] [-5 5] 2]])

(defn- interval-id [i] (str "interval-" i))

(defn- bounded-put [id v [from to]]
  [:put-docs {:into :probe :valid-from (.plusSeconds t from) :valid-to (.plusSeconds t to)}
   {:xt/id id :value v}])

(defn- interval-guard [id v]
  (if (nil? v) (count-guard id 0) (guard id v)))

(defn- covers? [[from to] point] (and (<= from point) (< point to)))

(defn- expected-interval-values [point committed?]
  (into {} (keep-indexed
            (fn [i [prior replacement _]]
              (when-let [v (cond
                             (and committed? (covers? replacement point)) 2
                             (covers? prior point) 1)]
                [(interval-id i) v])) interval-cases)))

(defn- check-interval-snapshots! [node committed?]
  (doseq [point [-11 -10 -6 -5 -1 0 1 4 5 9 10 11]]
    (let [valid-time (.plusSeconds t point)
          rows (xt/q node ["SELECT _id, value FROM probe FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ?" valid-time @*completed-time*])
          expected (expected-interval-values point committed?)]
      (is (= (count expected) (count rows)) (str "valid point " point))
      (is (= expected (into {} (map (juxt :xt/id :value)) rows))
          (str "valid point " point " committed replacements? " committed?)))))

(defn- seed-intervals! [node]
  (initialize! node)
  (last (mapv (fn [i [prior]]
                (attempt! node t [(bounded-put (interval-id i) 1 prior)] true))
              (range) interval-cases)))

(defn- characterize-intervals! [node]
  (check-interval-snapshots! node false)
  ;; Every opposite guard must abort, preserving the complete seeded
  ;; interval state; successful guards must commit the actual new rows.
  (doseq [[i [_ replacement visible]] (map-indexed vector interval-cases)]
    (let [id (interval-id i)
          opposite (if (= visible 2) 1 2)]
      (attempt! node t [(bounded-put id 2 replacement) (interval-guard id visible)] :clock-rejected)
      (attempt! node t [(bounded-put id 2 replacement) (guard id opposite)] false 1)))
  (check-interval-snapshots! node false)
  (let [end (last (mapv (fn [i [_ replacement visible]]
                          (let [id (interval-id i)]
                            (attempt! node t [(bounded-put id 2 replacement)
                                              (interval-guard id visible)] true)))
                        (range) interval-cases))]
    (check-interval-snapshots! node true)
    end))

(deftest equal-time-assertion-visibility-at-valid-time-boundaries
  (let [root (Files/createTempDirectory "gesso-equal-time-intervals-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log") :instant-src fixed-clock}]
                :storage [:local {:path (str root "/storage")}]}]
    (binding [*completed-time* (atom nil)]
      (try
        (with-open [node (xtn/start-node memory-config)]
          (seed-intervals! node)
          (characterize-intervals! node))
        (let [id (with-open [node (xtn/start-node config)] (seed-intervals! node))
              end (with-open [node (xtn/start-node config)]
                    (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                    (characterize-intervals! node))]
          (with-open [node (xtn/start-node config)]
            (.awaitSourceBlocking (db/primary-db node) end (Duration/ofSeconds 15))
            (check-interval-snapshots! node true)))
        (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true)))))))

(def ^:private multi-write-cases
  ;; Prior [system offset, value, interval], tentative [value, interval],
  ;; expected observations after the first and second admitted writes.
  [[[[0 1 [-10 10]] [0 2 [-5 5]]] [[3 [-2 2]] [4 [-1 1]]] [3 4]]
   [[[0 1 [-10 0]] [0 2 [1 10]]] [[3 [-2 2]] [4 [-1 1]]] [3 4]]
   [[[-1 1 [-10 10]] [0 2 [1 10]]] [[3 [-2 2]] [4 [-1 1]]] [3 4]]
   [[] [[3 [-2 2]] [4 [-1 1]]] [3 4]]
   [[] [[3 [-2 2]] [4 [1 5]]] [3 3]]
   [[[0 1 [-10 10]] [0 2 [1 10]]] [[3 [-2 2]] [4 [1 5]]] [3 3]]
   [[[0 1 [-10 -5]] [0 2 [5 10]]] [[3 [-5 0]] [4 [1 5]]] [nil nil]]])

(defn- multi-id [i] (str "multi-" i))

(defn- multi-values [point committed?]
  (into {} (keep-indexed
            (fn [i [priors writes _]]
              (let [rows (concat (map #(subvec % 1) priors) (when committed? writes))]
                (when-let [[v _] (last (filter #(covers? (second %) point) rows))]
                  [(multi-id i) v]))) multi-write-cases)))

(defn- check-multi-snapshots! [node committed?]
  (doseq [point [-11 -10 -6 -5 -3 -2 -1 0 1 2 4 5 9 10 11]]
    (let [rows (xt/q node ["SELECT _id, value FROM probe FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ?"
                           (.plusSeconds t point) @*completed-time*])
          expected (multi-values point committed?)]
      (is (= (count expected) (count rows)) (str "point " point))
      (is (= expected (into {} (map (juxt :xt/id :value)) rows))
          (str "point " point " committed? " committed?)))))

(defn- seed-multi! [node]
  (initialize! node)
  (last (for [offset [-1 0]
              [i [priors]] (map-indexed vector multi-write-cases)
              [s v bounds] priors :when (= offset s)]
          (attempt! node (.plusSeconds t s) [(bounded-put (multi-id i) v bounds)] true))))

(defn- characterize-multi! [node]
  (check-multi-snapshots! node false)
  (doseq [[i [_ [[a ab] [b bb]] [first-visible last-visible]]] (map-indexed vector multi-write-cases)]
    (let [id (multi-id i)]
      (attempt! node t [(bounded-put id a ab) (interval-guard id first-visible)
                        (bounded-put id b bb) (interval-guard id last-visible)] :clock-rejected)))
  (check-multi-snapshots! node false)
  (doseq [[i [_ [[a ab] [b bb]] [first-visible last-visible]]] (map-indexed vector multi-write-cases)
          opposite (remove #(= last-visible %) [nil 1 2 3 4])]
    (let [id (multi-id i)]
      (attempt! node t [(bounded-put id a ab) (interval-guard id first-visible)
                        (bounded-put id b bb) (interval-guard id opposite)] false 3)))
  (check-multi-snapshots! node false)
  (let [end (last (mapv (fn [[i [_ [[a ab] [b bb]] [first-visible last-visible]]]]
                          (let [id (multi-id i)]
                            (attempt! node t [(bounded-put id a ab) (interval-guard id first-visible)
                                              (bounded-put id b bb) (interval-guard id last-visible)
                                              (count-guard id (if (nil? last-visible) 0 1))] true)))
                        (map-indexed vector multi-write-cases)))]
    (check-multi-snapshots! node true)
    end))

(deftest equal-time-assertion-visibility-with-multiple-segments-and-writes
  (let [root (Files/createTempDirectory "gesso-equal-time-multi-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log") :instant-src fixed-clock}]
                :storage [:local {:path (str root "/storage")}]}
        run! (fn [node] (seed-multi! node) (characterize-multi! node))]
    (binding [*completed-time* (atom nil)]
      (try
        (with-open [node (xtn/start-node memory-config)] (run! node))
        (let [id (with-open [node (xtn/start-node config)] (seed-multi! node))
              end (with-open [node (xtn/start-node config)]
                    (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                    (characterize-multi! node))]
          (with-open [node (xtn/start-node config)]
            (.awaitSourceBlocking (db/primary-db node) end (Duration/ofSeconds 15))
            (check-multi-snapshots! node true)))
        (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true)))))))
