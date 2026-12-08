(ns gesso.assurance.reference-clocked-221-replay-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-clock :as clock]
            [gesso.assurance.reference-replay-input :as input]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-arrow-operations :as arrow]
            [gesso.assurance.reference-temporal :as temporal]
            [gesso.assurance.reference-schema :as schema]
            [gesso.live.outbox.schema :as owned-schema]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.acquisition :as acquisition]
            [gesso.live.outbox.acknowledgment :as acknowledgment]
            [gesso.assurance.reference-provider :as reference]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.model.tx :as tx]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.mapped-frame :as frame]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.io RandomAccessFile)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Clock Duration Instant ZoneOffset ZoneId)))

(defn- samples! [node]
  (with-open [f (RandomAccessFile. (.toFile (#'coverage/local-log-path (.getSourceLog (db/primary-db node)))) "r")]
    (let [framing (#'coverage/local-frames f)
          frames (:frames framing)]
      (is (= :framed (:status framing)))
      (into {} (map (fn [[id micros _] body] [id [micros body]])
                    frames (#'coverage/read-local-payloads! f frames))))))

(defn- check-whole-clocked-inputs! [node ids inputs]
  (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)]
    (is (= :observed (:status sample)) (pr-str (dissoc sample :clocked-replay-inputs :payload-fingerprint)))
    (is (= ids (:transaction-ids sample) (:operation-message-ids sample)))
    (is (= inputs (:clocked-replay-inputs sample)))
    (is (= coverage/processed-retained-clocked-inputs-profile (:processed-retained-clocked-inputs-profile sample)))
    (is (= :matched (:payload-correspondence sample) (:operation-correspondence sample)))
    (is (= (:processed-message-id sample) (:last-message-id sample)))
    (is (= [:none :not-issued] ((juxt :authority :certificate) sample)))
    (is (= (:payload-fingerprint (coverage/observe-local-processed-retained-history-bound! node))
           (:payload-fingerprint sample)))
    (is (= :retained-replay-provider-not-migrated
           (:reason (coverage/observe-local-processed-retained-replay-inputs! node))))
    (let [prediction (temporal/replay-clocked inputs)
          tables (set (keys (:declared-schema prediction)))
          report (reference/compare-local-processed-retained-clocked-execution! node tables)]
      (is (= :matched (:status report)) (pr-str report))
      (is (= (count ids) (:transaction-count report)))
      (is (= {:ledger true :retained-envelopes true :selected-history true :outcome-kind true} (:checks report)))
      (is (= [:none :not-issued :not-established] ((juxt :authority :certificate :provider-refinement) report)))
      (is (not-any? #(contains? report %) [:history :rectangles :clocked-replay-inputs :payload-fingerprint])))))

(defn- check-history! [node ids t]
  ;; Selected suffix only: schema is independently created empty, earlier
  ;; than the first explicit time. This is not whole-log qualification.
  (let [samples (samples! node)
        inputs (reduce (fn [rs id]
                         (let [[micros body] (get samples id)]
                           (conj rs (input/decode-clocked-replay-input id body micros
                                      (get-in (peek rs) [:transaction :system-time]))))) [] ids)
        prediction (temporal/replay-clocked inputs)
        history (:history prediction)
        expected-times (mapv #(.plusNanos ^Instant t (* 1000 %)) (range 5))]
    (is (every? #(= :decoded (:status %)) inputs) (pr-str inputs))
    (is (every? #(= input/clocked-input-profile (:profile %)) inputs))
    (is (every? #(= clock/clock-221-profile (get-in % [:clock :profile])) inputs))
    (is (= :predicted (:status prediction)) (pr-str prediction))
    (is (= temporal/clocked-profile (:profile prediction)))
    (is (= [:none :not-issued] ((juxt :authority :certificate) prediction)))
    (is (= [t t (.minusSeconds t 1) nil nil] (mapv :requested-system-time history)))
    (is (= expected-times (mapv :system-time history)))
    (is (= [true false false false true] (mapv :committed? history)))
    (is (= [:execute :reject-before-execution :reject-before-execution :execute :execute]
           (mapv :clock-decision history)))
    (is (= [nil :invalid-system-time :invalid-system-time nil nil] (mapv :rejection history)))
    (is (= [nil nil nil 1 nil] (mapv :failed-assertion-index history)))
    (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
           (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
    (is (= [{:committed? true} {:committed? false :error-code :invalid-system-time}
            {:committed? false :error-code :invalid-system-time}
            {:committed? false :error-code :xtdb/assert-failed :failed-assertion-index 1}
            {:committed? true}]
           (#'reference/read-clocked-outcomes! node ids)))
    (is (= (#'reference/canonical-rectangles (:rectangles prediction))
           (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{:probe}))))
    (is (= {"a" {:xt/id "a" :value 1} "d" {:xt/id "d" :value 5}}
           (:probe (temporal/visible-at prediction (peek expected-times) (peek expected-times)))))
    (let [execute! @#'temporal/execute-transaction! calls (atom [])]
      (with-redefs-fn {#'temporal/execute-transaction!
                       (fn [prior time groups] (swap! calls conj time) (execute! prior time groups))}
        #(is (= prediction (temporal/replay-clocked inputs))))
      (is (= (mapv expected-times [0 3 4]) @calls)))
    (doseq [bad [(assoc-in inputs [1 :profile] :xtdb-2.2.1/selected-retained-clocked-replay-input-v4)
                 (assoc-in inputs [1 :clock :profile] clock/clock-profile)
                 (assoc-in inputs [1 :clock :decision] :execute)
                 (assoc-in inputs [1 :transaction :system-time] t)
                 (assoc-in inputs [1 :transaction :ops] [[:unknown]])
                 (update-in inputs [1 :transaction :ops] conj ["ASSERT CURRENT_TIMESTAMP <= ?" t])]]
      (let [r (temporal/replay-clocked bad)]
        (is (= :unsupported (:status r)))
        (is (not-any? #(contains? r %) [:history :rectangles]))))
    (let [id (nth ids 4) [micros body] (get samples id)
          decode! #(input/decode-clocked-replay-input id body micros (nth expected-times 3))
          arrow! arrow/decode-bounded-operations]
      (with-redefs [arrow/decode-bounded-operations
                    (fn [bytes] (assoc-in (arrow! bytes) [:operations 0 :query] "ASSERT $1 = $2"))]
        (is (= :unsupported-replay-operation (:reason (decode!))))))
    (let [all-ids (:transaction-ids (coverage/observe-local-processed-retained-history-bound! node))
          all-inputs (reduce (fn [rs id]
                               (let [[micros body] (get samples id)]
                                 (conj rs (input/decode-clocked-replay-input id body micros
                                            (get-in (peek rs) [:transaction :system-time]))))) [] all-ids)]
      (check-whole-clocked-inputs! node all-ids all-inputs)
      (is (= inputs (subvec all-inputs 1))))))

(deftest retained-221-clocked-suffix-across-restart
  (let [root (Files/createTempDirectory "gesso-clocked-221-" (make-array FileAttribute 0))
        frame (Instant/parse "2026-01-01T00:00:00Z")
        t (.plusSeconds frame 86400)
        config {:log [:local {:path (str root "/log") :instant-src (Clock/fixed frame ZoneOffset/UTC)}]
                :storage [:local {:path (str root "/storage")}]}
        put (fn [id v] [:put-docs :probe {:xt/id id :value v}])]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (xt/execute-tx node [["CREATE TABLE \"public\".\"probe\" (\"_id\", \"value\")"]] {:system-time frame})
                  (let [ids (mapv (fn [[ops time]]
                                    (let [id (:tx-id (xt/submit-tx node ops (cond-> {} time (assoc :system-time time))))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id))
                                  [[[(put "a" 1)] t]
                                   [[(put "a" 2) ["ASSERT FALSE"]] t]
                                   [[(put "c" 3)] (.minusSeconds t 1)]
                                   [[(put "a" 4) ["ASSERT FALSE"]] nil]
                                   [[["ASSERT ? = ?" 42 42] (put "d" 5)] nil]])]
                    (check-history! node ids t)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check-history! node ids t)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(defn- check-schema-prefix! [node ids]
  (let [samples (samples! node)
        inputs (reduce (fn [rs id]
                         (let [[micros body] (get samples id)]
                           (conj rs (input/decode-clocked-replay-input id body micros
                                      (get-in (peek rs) [:transaction :system-time]))))) [] ids)
        prediction (temporal/replay-clocked inputs)
        history (:history prediction)
        declared (into {:probe ["_id" "value"] :other ["_id"]}
                       (map (fn [[table cols]] [(keyword table) cols]))
                       (owned-schema/infrastructure-table-columns))
        observed (reduce (fn [m {:keys [table-name column-name]}]
                           (update m (keyword table-name) (fnil conj #{}) column-name))
                         {} (xt/q node ["SELECT table_name, column_name FROM information_schema.columns WHERE table_schema = 'public'"]))]
    (is (every? #(= :decoded (:status %)) inputs) (pr-str inputs))
    (is (= :predicted (:status prediction)) (pr-str prediction))
    (is (= declared (:declared-schema prediction)))
    (is (= [true false true true false] (mapv :committed? history)))
    (is (= [nil :invalid-system-time nil nil nil] (mapv :rejection history)))
    (is (= [nil nil nil nil 1] (mapv :failed-assertion-index history)))
    (is (= (set (keys declared)) (set (keys observed))))
    (doseq [[table columns] declared]
      (is (every? (get observed table) columns)))
    (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
           (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
    (is (= (#'reference/canonical-rectangles (:rectangles prediction))
           (#'reference/canonical-rectangles (#'reference/read-rectangles! node (set (keys declared))))))
    (doseq [bad [(assoc-in inputs [2 :transaction :ops] (owned-schema/infrastructure-declaration-ops))
                 (assoc-in inputs [4 :transaction :ops] [["CREATE TABLE \"public\".\"later\" (\"_id\")"]])
                 (assoc-in inputs [3 :transaction :ops] [[:put-docs :rejected {:xt/id "a"}]])
                 (update-in inputs [2 :transaction :ops] conj ["ASSERT TRUE"])
                 (assoc-in inputs [2 :transaction :ops] [["CREATE TABLE \"public\".\"x\" (\"_id\", \"_id\")"]])
                 (assoc-in inputs [2 :transaction :ops] [["DROP TABLE probe"]])]]
      (let [r (temporal/replay-clocked bad)]
        (is (= :unsupported (:status r)) (pr-str r))
        (is (not-any? #(contains? r %) [:history :rectangles :declared-schema]))))
    (check-whole-clocked-inputs! node ids inputs)
    (let [tables (set (keys declared))
          compare! #(reference/compare-local-processed-retained-clocked-execution! node %)
          bad-scope (compare! (disj tables :other))
          tx-id (nth ids 2)
          ops (get-in inputs [2 :transaction :ops])
          envelope! #(envelope/check-diagnostic-envelope! node tx-id % true :schema)]
      (is (= :unsupported-clocked-expectation (:reason bad-scope)))
      (is (not (contains? bad-scope :checks)))
      (is (= :matched (:status (envelope! ops))))
      (is (= :operation-sequence-mismatch (:reason (envelope! (vec (reverse ops))))))
      (is (= :unsupported-schema-envelope (:reason (envelope! (conj ops ["ASSERT TRUE"])))))
      (is (= :unsupported-schema-envelope (:reason (envelope! [["DROP TABLE probe"]])))))))

(deftest retained-221-schema-prefix-across-restart
  (let [root (Files/createTempDirectory "gesso-schema-221-" (make-array FileAttribute 0))
        frame (Instant/parse "2026-01-01T00:00:00Z")
        t (.plusSeconds frame 86400)
        config {:log [:local {:path (str root "/log") :instant-src (Clock/fixed frame ZoneOffset/UTC)}]
                :storage [:local {:path (str root "/storage")}]}]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [[ops time]]
                                    (let [id (:tx-id (xt/submit-tx node ops (cond-> {} time (assoc :system-time time))))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id))
                                  [[(owned-schema/infrastructure-declaration-ops) t]
                                   [[["CREATE TABLE \"public\".\"rejected\" (\"_id\")"]] t]
                                   [[["CREATE TABLE \"public\".\"probe\" (\"_id\", \"value\")"]
                                     ["CREATE TABLE \"public\".\"other\" (\"_id\")"]] nil]
                                   [[[:put-docs :probe {:xt/id "a" :value 1}]] nil]
                                   [[[:put-docs :probe {:xt/id "a" :value 2}] ["ASSERT FALSE"]] nil]])]
                    (check-schema-prefix! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check-schema-prefix! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest selected-declaration-grammar
  (is (= [:probe ["_id" "value"]]
         (schema/declaration ["CREATE TABLE \"public\".\"probe\" (\"_id\", \"value\")"])))
  (doseq [op [["CREATE TABLE select (_id)"]
              ["CREATE TABLE gesso_commands (_id, select)"]
              ["CREATE TABLE \"private\".\"probe\" (\"_id\")"]
              ["CREATE TABLE \"public\".\"probe\" (\"_id\", \"_system_from\")"]
              ["CREATE TABLE \"public\".\"probe\" (\"value\")"]
              ["CREATE TABLE \"public\".\"probe\" (\"_id\")" 1]
              ["CREATE TABLE IF NOT EXISTS gesso_commands (_id)"]]]
    (is (nil? (schema/declaration op)) (pr-str op))))

(defn- check-count-history! [node ids]
  (let [samples (samples! node)
        inputs (reduce (fn [rs id]
                         (let [[micros body] (get samples id)]
                           (conj rs (input/decode-clocked-replay-input id body micros
                                      (get-in (peek rs) [:transaction :system-time]))))) [] ids)
        prediction (temporal/replay-clocked inputs)
        history (:history prediction)]
    (is (every? #(= :decoded (:status %)) inputs) (pr-str inputs))
    (is (= :predicted (:status prediction)) (pr-str prediction))
    (is (= [true true false false true] (mapv :committed? history)))
    (is (= [nil nil 1 nil nil] (mapv :failed-assertion-index history)))
    (is (= [nil nil nil :invalid-system-time nil] (mapv :rejection history)))
    (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
           (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
    (is (= [{:committed? true} {:committed? true}
            {:committed? false :error-code :xtdb/assert-failed :failed-assertion-index 1}
            {:committed? false :error-code :invalid-system-time} {:committed? true}]
           (#'reference/read-clocked-outcomes! node ids)))
    (is (= (#'reference/canonical-rectangles (:rectangles prediction))
           (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{:probe}))))
    (is (= {"a" {:xt/id "a" :value 1} "b" {:xt/id "b" :value 2}}
           (:probe (temporal/visible-at prediction (:system-time (peek history))
                                       (:system-time (peek history))))))
    (let [id (nth ids 1) [micros body] (get samples id)
          decode! #(input/decode-clocked-replay-input id body micros
                     (get-in inputs [0 :transaction :system-time]))
          arrow! arrow/decode-bounded-operations]
      (doseq [[query args] [["ASSERT $1 = (SELECT COUNT(*) FROM \"probe\")" [0]]
                            ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\")" []]
                            ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\" WHERE _id = ?)" [0 42]]
                            ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\" WHERE value = ?)" [0 42]]]]
        (with-redefs [arrow/decode-bounded-operations
                      (fn [bytes] (assoc-in (arrow! bytes) [:operations 0]
                                           {:kind :sql :query query :args args}))]
          (is (= :unsupported-replay-operation (:reason (decode!))) query))))
    (doseq [bad [(assoc-in inputs [1 :profile] :xtdb-2.2.1/selected-retained-clocked-replay-input-v5)
                 (assoc-in inputs [3 :transaction :ops] [["ASSERT ? = (SELECT COUNT(*) FROM \"probe\")"]])
                 (assoc-in inputs [4 :transaction :ops] [["ASSERT 0 = (SELECT COUNT(*) FROM \"unknown\")"]])]]
      (is (= :unsupported (:status (temporal/replay-clocked bad)))))
    (check-whole-clocked-inputs! node ids inputs)))

(deftest retained-221-count-guards-across-restart
  (let [root (Files/createTempDirectory "gesso-count-221-" (make-array FileAttribute 0))
        frame (Instant/parse "2026-01-01T00:00:00Z")
        t (.plusSeconds frame 86400)
        config {:log [:local {:path (str root "/log") :instant-src (Clock/fixed frame ZoneOffset/UTC)}]
                :storage [:local {:path (str root "/storage")}]}]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [[ops time]]
                                    (let [id (:tx-id (xt/submit-tx node ops (cond-> {} time (assoc :system-time time))))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id))
                                  [[[["CREATE TABLE \"public\".\"probe\" (\"_id\", \"value\")"]] t]
                                   [[["ASSERT ? = (SELECT COUNT(*) FROM \"probe\")" 0]
                                     [:put-docs :probe {:xt/id "a" :value 1}]
                                     ["ASSERT 1 = (SELECT COUNT(*) FROM \"probe\" WHERE _id = ?)" "a"]] nil]
                                   [[[:put-docs :probe {:xt/id "a" :value 99}]
                                     ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\" WHERE _id = ?)" 0 "a"]] nil]
                                   [[["ASSERT 0 = (SELECT COUNT(*) FROM \"probe\")"]] t]
                                   [[["ASSERT 1 = (SELECT COUNT(*) FROM \"probe\")"]
                                     ["ASSERT ? = (SELECT COUNT(*) FROM \"probe\" WHERE _id = ?)" 0 "b"]
                                     [:put-docs :probe {:xt/id "b" :value 2}]] nil]])]
                    (check-count-history! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check-count-history! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest retained-221-state-and-publication-guards
  (let [root (Files/createTempDirectory "gesso-state-221-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        uid (java.util.UUID/randomUUID)
        read-row (fn [v] ["ASSERT EXISTS (SELECT 1 FROM \"probe\" WHERE _id = ? AND \"value\" = ?)" "a" v])
        fields (fn [n] ["ASSERT ? = (SELECT LENGTH(NEST_ONE (SELECT * FROM \"probe\" WHERE _id = ?)))" n "a"])
        absent ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_live_outbox WHERE _id = ?)" uid]
        source-absent ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_live_outbox WHERE gesso$live$outbox$source_id = ?)" "source"]
        put (fn [v] [:put-docs :probe {:xt/id "a" :value v}])
        txs [[["CREATE TABLE \"public\".\"probe\" (\"_id\", \"value\", \"extra\")"]
              ["CREATE TABLE gesso_live_outbox (_id, gesso$live$outbox$source_id)"]]
             [(put 1) (read-row 1) (fields 2) absent source-absent
              [:put-docs :gesso_live_outbox {:xt/id uid :gesso.live.outbox/source-id "source"}]]
             [(put 2) (read-row 1)]
             [(put 3) absent]
             [(put 4) source-absent]
             [(read-row 1) (fields 2)]
             [(put 5) (fields 3)]]
        check! (fn [node ids]
                 (let [samples (samples! node)
                       inputs (reduce (fn [rs id]
                                        (let [[micros body] (get samples id)]
                                          (conj rs (input/decode-clocked-replay-input id body micros
                                                     (get-in (peek rs) [:transaction :system-time]))))) [] ids)
                       prediction (temporal/replay-clocked inputs)
                       history (:history prediction)]
                   (is (every? #(= :decoded (:status %)) inputs) (pr-str inputs))
                   (is (= :predicted (:status prediction)) (pr-str prediction))
                   (is (= [true true false false false true false] (mapv :committed? history)))
                   (is (= [nil nil 1 1 1 nil 1] (mapv :failed-assertion-index history)))
                   (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
                          (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
                   (is (= (#'reference/predicted-clocked-outcomes history)
                          (#'reference/read-clocked-outcomes! node ids)))
                   (is (= (#'reference/canonical-rectangles (:rectangles prediction))
                          (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{:probe :gesso_live_outbox}))))
                   (doseq [op [(assoc (read-row 1) 2 :invalid)
                               (assoc absent 1 "not-uuid")
                               (assoc source-absent 1 uid)
                               (fields 0)
                               ["ASSERT CURRENT_TIMESTAMP <= ?" (Instant/now)]]]
                     (is (= :unsupported (:status (temporal/replay-clocked
                                                    (assoc-in inputs [2 :transaction :ops] [op]))))))
                   (is (= :unsupported (:status (temporal/replay-clocked
                                                  (assoc-in inputs [2 :profile] :xtdb-2.2.1/selected-retained-clocked-replay-input-v6)))))
                   (check-whole-clocked-inputs! node ids inputs)))]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [ops]
                                    (let [id (:tx-id (xt/submit-tx node ops))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id)) txs)]
                    (check! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest retained-221-mapped-and-residual-guards
  (let [root (Files/createTempDirectory "gesso-mapped-221-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        table :gesso_refmapped
        put (fn [value amount] [:put-docs table {:xt/id "a" :value value :amount amount}])
        mapped (fn [value amount]
                 (tx/format-assertion (tx/assert-document-decoded-current
                                       table "a" [[:value value] [:amount amount]])))
        residual (fn [amount] ["ASSERT ? = (SELECT COUNT(*) FROM gesso_refmapped WHERE (_id = ?) AND (amount = ?))" 1 "a" amount])
        txs [[["CREATE TABLE \"public\".\"gesso_refmapped\" (\"_id\", \"value\", \"amount\")"]]
             [(put :open 1) (mapped :open 1) (residual 1)]
             [(put "open" 2) (mapped :open 2)]
             [(put :open 3) (residual 1)]
             [(mapped :open 1) (residual 1) (put "café" 4)]
             [(mapped "cafe\u0301" 4)]
             [(mapped "café" 4) (residual 4)]]
        check! (fn [node ids]
                 (let [samples (samples! node)
                       inputs (reduce (fn [rs id]
                                        (let [[micros body] (get samples id)]
                                          (conj rs (input/decode-clocked-replay-input id body micros
                                                     (get-in (peek rs) [:transaction :system-time]))))) [] ids)
                       prediction (temporal/replay-clocked inputs)
                       history (:history prediction)]
                   (is (every? #(= :decoded (:status %)) inputs) (pr-str inputs))
                   (is (= :predicted (:status prediction)) (pr-str prediction))
                   (is (= [true true false false true false true] (mapv :committed? history)))
                   (is (= [nil nil 1 1 nil 0 nil] (mapv :failed-assertion-index history)))
                   (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
                          (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
                   (is (= (#'reference/predicted-clocked-outcomes history)
                          (#'reference/read-clocked-outcomes! node ids)))
                   (is (= (#'reference/canonical-rectangles (:rectangles prediction))
                          (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{table}))))
                   (doseq [op [(pop (mapped :open 1))
                               (assoc (mapped :open 1) 5 :closed)
                               (assoc (residual 1) 1 0)
                               (assoc (residual 1) 3 [1])
                               (update (residual 1) 0 str " -- comment")]]
                     (is (= :unsupported (:status (temporal/replay-clocked
                                                    (assoc-in inputs [2 :transaction :ops] [op]))))))
                   (is (= :unsupported (:status (temporal/replay-clocked
                                                  (assoc-in inputs [2 :profile] :xtdb-2.2.1/selected-retained-clocked-replay-input-v7)))))
                   (check-whole-clocked-inputs! node ids inputs)))]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [ops]
                                    (let [id (:tx-id (xt/submit-tx node ops))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id)) txs)]
                    (check! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest retained-221-journal-groups-across-restart
  (let [root (Files/createTempDirectory "gesso-journal-221-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        binding {:command-id (identity/command-id "c1")
                 :principal (identity/principal "helper-a")
                 :operation :request/claim :arguments {:request-id "r"}}
        row (resolution/command-record binding {:status :claimed :details {:empty {} :items (into [1 :claim/open "open"] (range 3 32))}} "t1")
        narrow-row (assoc-in row [:gesso.command/outcome :details :items] [1 :claim/open])
        guards #(frame/formatted-prestate-assertions!
                 {:target-map {:outcome [:journal-slot "helper-a" :request/claim]}} {} [%])
        wide (guards row) narrow (guards narrow-row)
        put (fn [r] [:put-docs :gesso_commands r])
        absent (resolution/principal-operation-slot-assertion binding)
        changed (assoc-in row [:gesso.command/outcome :details :items 16] 999)
        txs [(owned-schema/infrastructure-declaration-ops)
             [absent (put narrow-row)] narrow
             [(put row)] wide
             (into [(put changed)] wide)
             [absent]]
        check! (fn [node ids]
                 (let [samples (samples! node)
                       inputs (reduce (fn [rs id]
                                        (let [[micros body] (get samples id)]
                                          (conj rs (input/decode-clocked-replay-input id body micros
                                                     (get-in (peek rs) [:transaction :system-time]))))) [] ids)
                       prediction (temporal/replay-clocked inputs)
                       history (:history prediction)]
                   (is (every? #(= :decoded (:status %)) inputs) (pr-str (mapv #(select-keys % [:status :reason]) inputs)))
                   (is (= :predicted (:status prediction)) (pr-str (select-keys prediction [:status :reason])))
                   (is (= [true true true true true false false] (mapv :committed? history)))
                   (is (= (#'reference/predicted-clocked-outcomes history)
                          (#'reference/read-clocked-outcomes! node ids)))
                   (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
                          (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
                   (is (= (#'reference/canonical-rectangles (:rectangles prediction))
                          (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{:gesso_commands}))))
                   (doseq [bad [(subvec wide 2)
                                (assoc wide 3 (pop (nth wide 3)))
                                (assoc wide 3 (assoc (nth wide 3) 1 "foreign"))]]
                     (is (= :unsupported (:status (temporal/replay-clocked
                                                    (assoc-in inputs [4 :transaction :ops] (into [["ASSERT FALSE"]] bad)))))))
                   (check-whole-clocked-inputs! node ids inputs)))]
    (is (> (count wide) 9))
    (is (= 3 (count narrow)))
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [ops]
                                    (let [id (:tx-id (xt/submit-tx node ops))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id)) txs)]
                    (check! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest retained-221-worker-guards-across-restart
  (let [root (Files/createTempDirectory "gesso-retained-worker-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        t (Instant/parse "2026-01-01T00:00:00Z")
        at #(.plusSeconds t %)
        utc #(.atZone ^Instant (at %) (ZoneId/of "UTC"))
        id (java.util.UUID. 0 1)
        pending (first (:intents (outbox/prepare! {:intent-ids [id] :source-id "worker-source"
                                                 :operation :request/claim :purpose :gesso.live/refresh}
                                                [{:topic :request :id "r"}])))
        claim (fn [n deadline] {:intent-id id :lease-id (java.util.UUID. 0 n)
                               :worker-id (str "worker-" n) :lease-until (at deadline)})
        acquire (#'acquisition/acquire-ops (assoc pending :xt/system-from (utc 0)) (claim 2 10))
        leased (peek (peek acquire))
        reclaim (fn [old version deadline n next-deadline]
                  (let [{:keys [lease-id worker-id lease-until]} (claim n next-deadline)]
                    [[@#'acquisition/guard-expired-system-from-sql id (utc version) (utc deadline)]
                     [@#'acquisition/guard-new-deadline-sql lease-until]
                     [@#'acquisition/guard-max-new-deadline-sql lease-until]
                     [:put-docs :gesso_live_outbox (assoc old :gesso.live.outbox/lease-id lease-id
                                                        :gesso.live.outbox/lease-owner worker-id
                                                        :gesso.live.outbox/lease-until lease-until)]]))
        reclaimed (reclaim leased 1 10 3 312)
        second-lease (peek (peek reclaimed))
        recovered (reclaim second-lease 12 312 4 320)
        third-lease (peek (peek recovered))
        ack (fn [old version deadline]
              [[@#'acknowledgment/active-lease-guard-sql id (utc version) (utc deadline)]
               [:put-docs :gesso_live_outbox (assoc old :gesso.live.outbox/status :dispatch-accepted
                                                  :gesso.live.outbox/dispatch-receipt-id (java.util.UUID. 0 5)
                                                  :gesso.live.outbox/dispatch-adapter :test/adapter)]])
        txs (mapv (fn [n ops] {:system-time (at n) :ops ops})
                  [-1 0 1 2 3 10 11 12 13 312 313 314]
                  [(owned-schema/declaration-ops) [[:put-docs :gesso_live_outbox pending]] acquire acquire
                   (reclaim leased 1 10 3 20) (reclaim leased 1 10 3 10)
                   reclaimed reclaimed (ack leased 1 10) (ack second-lease 12 312)
                   recovered (ack third-lease 313 320)])
        check! (fn [node ids]
                 (let [samples (samples! node)
                       inputs (reduce (fn [rs id]
                                        (let [[micros body] (get samples id)]
                                          (conj rs (input/decode-clocked-replay-input id body micros
                                                     (get-in (peek rs) [:transaction :system-time]))))) [] ids)
                       prediction (temporal/replay-clocked inputs)
                       history (:history prediction)]
                   (is (every? #(= :decoded (:status %)) inputs) (pr-str (mapv #(select-keys % [:status :reason]) inputs)))
                   (is (= :predicted (:status prediction)) (pr-str (select-keys prediction [:status :reason])))
                   (is (= [true true true false false false false true false false true true] (mapv :committed? history)))
                   (is (= [0 0 1 2 0 0] (mapv :failed-assertion-index (remove :committed? history))))
                   (is (= (#'reference/predicted-clocked-outcomes history)
                          (#'reference/read-clocked-outcomes! node ids)))
                   (is (= (filterv #(contains? (set ids) (:tx-id %)) (#'reference/read-ledger! node))
                          (mapv #(select-keys % [:tx-id :system-time :committed?]) history)))
                   (is (= (#'reference/canonical-rectangles (:rectangles prediction))
                          (#'reference/canonical-rectangles (#'reference/read-rectangles! node #{:gesso_live_outbox}))))
                   (let [tx-id (nth ids 2) [micros body] (get samples tx-id)
                         arrow! arrow/decode-bounded-operations]
                     (doseq [[i mutate] [[0 #(update % :query str " -- comment")]
                                         [0 #(assoc-in % [:args 0] (str id))]
                                         [0 #(assoc-in % [:args 1] "2026-01-01")]
                                         [0 #(update % :args pop)]
                                         [1 #(assoc % :args [id])]
                                         [1 #(assoc-in % [:args 0] (.plusNanos (utc 10) 1))]
                                         [1 #(assoc-in % [:args 0] (.withZoneSameInstant (utc 10) (ZoneId/of "Europe/Paris")))]
                                         [1 #(update % :query str/replace "<" "<=")]
                                         [2 #(update % :query str/replace "'5'" "'6'")]]]
                       (with-redefs [arrow/decode-bounded-operations #(update-in (arrow! %) [:operations i] mutate)]
                         (let [r (input/decode-clocked-replay-input tx-id body micros (at 0))]
                           (is (= :unsupported (:status r)))
                           (is (not (contains? r :transaction)))))))
                   (doseq [op [["ASSERT CURRENT_TIMESTAMP < ?" nil]
                               ["ASSERT CURRENT_TIMESTAMP < ?" (.plusNanos (at 10) 1)]
                               (assoc (first acquire) 1 "not-uuid")]]
                     (is (= :unsupported (:status (temporal/replay-clocked
                                                    (assoc-in inputs [2 :transaction :ops] [["ASSERT FALSE"] op]))))))
                   (is (= :unsupported (:status (temporal/replay-clocked
                                                  (assoc-in inputs [2 :profile] :xtdb-2.2.1/selected-retained-clocked-replay-input-v9)))))
                   (check-whole-clocked-inputs! node ids inputs)))]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [ids (mapv (fn [{:keys [ops system-time]}]
                                    (let [id (:tx-id (xt/submit-tx node ops {:system-time system-time}))]
                                      (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                      id)) txs)]
                    (check! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
