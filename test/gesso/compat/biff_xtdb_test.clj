(ns gesso.compat.biff-xtdb-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [com.biffweb.xtdb.impl.system :as system]
            [com.biffweb.xtdb :as biff]
            [gesso.model.core]
            [next.jdbc :as jdbc]
            [xtdb.api :as xt]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest public-submission-retains-the-exact-await-token
  (with-open [node (xtn/start-node {})]
    (xt/execute-tx node [["CREATE TABLE widgets (_id, label)"]])
    (with-open [conn (jdbc/get-connection node)]
      (let [polls (atom []) notices (atom [])
            ctx {:biff.xtdb/connection-pool conn
                 :biff.xtdb/poll-now #(swap! polls conj %)
                 :biff.core/on-tx #(swap! notices conj (:biff.xtdb/latest-system-time %))}
            submitted (biff/submit-tx ctx [["INSERT INTO widgets (_id,label) VALUES (?,?)" "w1" "first"]])
            observed (first @polls)
            receipt (jdbc/execute-one! conn ["SHOW LATEST_SUBMITTED_TX"])]
        (is (integer? (:tx-id submitted)))
        (is (= #{:tx-id} (set (keys submitted))))
        (is (= (:tx-id submitted) (:tx-id observed) (:tx_id receipt)))
        (is (= (:await-token observed) (:await_token receipt)))
        (is (string? (:await-token observed)))
        (is (= [{:xt/id "w1" :label "first"}]
               (xt/q node "SELECT * FROM widgets" {:await-token (:await-token observed)})))
        (is (empty? @notices))
        (let [executed (biff/execute-tx ctx [["UPDATE widgets SET label=? WHERE _id=?" "second" "w1"]])]
          (is (= [(:system-time executed)] @notices))
          (is (= [observed (:system-time executed)] @polls))
          (is (= [{:xt/id "w1" :label "second"}]
                 (biff/q ctx "SELECT * FROM widgets"))))
        (is (false? (.isClosed conn)))))))

(deftest rejected-input-does-not-notify-or-submit
  (with-open [node (xtn/start-node {})]
    (let [polls (atom [])
          ctx {:biff.xtdb/node node :biff.xtdb/poll-now #(swap! polls conj %)}
          before (:latest-submitted-msg-ids (xt/status node))]
      (is (thrown? Exception (biff/submit-tx ctx [[:unknown-operation]])))
      (is (empty? @polls))
      (is (= before (:latest-submitted-msg-ids (xt/status node)))))))

(defn- with-local-config [f]
  (let [root (Files/createTempDirectory "biff-kv-221-" (make-array FileAttribute 0))]
    (try
      (f {:log [:local {:path (str root "/log")}]
          :storage [:local {:path (str root "/storage")}]})
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file true))))))

(defn- with-biff [config f]
  (let [module (biff/module)
        ctx ((:biff.core/start module) {:biff.xtdb/config config})]
    (try (f ctx)
         (finally ((:biff.core/stop module) ctx)))))

(deftest kv-schema-prepared-before-use-and-preserved-on-restart
  (with-local-config
    (fn [config]
      (let [before
            (with-biff config
              (fn [{:biff.core/keys [kv-get kv-set kv-list] :as ctx}]
                (is (nil? (kv-get ctx :test/kv "missing")))
                (is (= [] (kv-list ctx :test/kv)))
                (kv-set ctx :test/kv "alpha" {:hello [1 2]})
                (kv-set ctx :test/kv "alpine" false)
                (kv-set ctx :test/kv "beta" 3)
                (kv-set ctx :test/other "alpha" :other)
                (is (= {:hello [1 2]} (kv-get ctx :test/kv "alpha")))
                (is (false? (kv-get ctx :test/kv "alpine")))
                (is (= ["alpha" "alpine" "beta"] (kv-list ctx :test/kv)))
                (is (= ["alpha" "alpine"] (kv-list ctx :test/kv "al")))
                (is (= :other (kv-get ctx :test/other "alpha")))
                (kv-set ctx :test/kv "beta" nil)
                (is (nil? (kv-get ctx :test/kv "beta")))
                (:latest-submitted-msg-ids (xt/status (:biff.xtdb/node ctx)))))]
        (with-biff config
          (fn [{:biff.core/keys [kv-get kv-list] :as ctx}]
            (is (= before (:latest-submitted-msg-ids (xt/status (:biff.xtdb/node ctx)))))
            (is (= {:hello [1 2]} (kv-get ctx :test/kv "alpha")))
            (is (= ["alpha" "alpine"] (kv-list ctx :test/kv)))))))))

(deftest incomplete-kv-schema-refuses-before-pool-and-releases-node
  (with-local-config
    (fn [config]
      (let [before (with-open [node (xtn/start-node config)]
                     (xt/execute-tx node [["CREATE TABLE biff_xtdb_kv (_id)"]])
                     (:latest-submitted-msg-ids (xt/status node)))
            pool-starts (atom 0)
            problem (with-redefs [system/start-connection-pool
                                  (fn [& _] (swap! pool-starts inc)
                                    (throw (AssertionError. "unexpected pool")))]
                      (try (with-biff config (fn [_] (throw (AssertionError. "unexpected startup"))))
                           nil
                           (catch clojure.lang.ExceptionInfo e (ex-data e))))]
        (is (= :incomplete-biff-kv-schema (:reason problem)))
        (is (= #{"biff_xtdb_kv$namespace" "biff_xtdb_kv$key" "biff_xtdb_kv$value"}
               (:missing-columns problem)))
        (is (zero? @pool-starts))
        (with-open [node (xtn/start-node config)]
          (is (= before (:latest-submitted-msg-ids (xt/status node)))))))))

(deftest pooled-submission-retains-distinct-committed-and-aborted-receipts
  (with-local-config
    (fn [config]
      (with-biff config
        (fn [{:biff.xtdb/keys [node connection-pool poll-now] :as ctx}]
          (xt/execute-tx node [["CREATE TABLE widgets (_id, label)"]])
          (let [polls (atom [])
                ctx (assoc ctx :biff.xtdb/poll-now
                           (fn [receipt] (swap! polls conj receipt) (poll-now receipt)))
                submissions [["w1" true] ["w2" false] ["w3" true]]
                receipts (mapv (fn [[id commit?]]
                                 (biff/submit-tx ctx
                                   [["INSERT INTO widgets (_id,label) VALUES (?,?)" id id]
                                    [(if commit? "ASSERT TRUE" "ASSERT FALSE")]]))
                               submissions)
                observed @polls
                ids (mapv :tx-id receipts)]
            (is (= 3 (count (distinct ids))))
            (is (apply < ids))
            (is (= ids (mapv :tx-id observed)))
            (doseq [[[_ commit?] {:keys [tx-id await-token]}] (map vector submissions observed)]
              (is (string? await-token))
              (is (= {"xtdb" [tx-id]}
                     (into {} (map (fn [[db xs]] [db (vec xs)]))
                           (xtdb.database.Basis/decodeTxBasisToken await-token))))
              (is (= [{:committed commit?}]
                     (xt/q node ["SELECT committed FROM xt.txs WHERE _id = ?" tx-id]
                           {:await-token await-token}))))
            (is (= [{:xt/id "w1" :label "w1"} {:xt/id "w3" :label "w3"}]
                   (xt/q node "SELECT * FROM widgets ORDER BY _id"
                         {:await-token (:await-token (last observed))})))
            (is (zero? (.getActiveConnections (.getHikariPoolMXBean connection-pool))))))))))

(deftest retained-legacy-kv-bytes-survive-reopen-and-current-writes
  (with-local-config
    (fn [config]
      (let [decoder (java.util.Base64/getDecoder)
            ;; Fixed headerless Nippy 3.6.2 payloads, not current encodings.
            fixtures [["false" "CQ==" false]
                      ["map" "cAJqBWhlbGxvbgNkAQNkAmoFZmxhZ3NvAmoDeWVzagJubw=="
                       {:hello [1 nil 2] :flags #{:yes :no}}]]
            bytes (fn [payload] (.decode decoder ^String payload))
            ledger (fn [node] (xt/q node "SELECT _id, committed FROM xt.txs ORDER BY _id"))
            before (with-biff config
                     (fn [{:biff.xtdb/keys [node]}]
                       (let [receipt (xt/execute-tx node
                                       [(into [:put-docs :biff-xtdb-kv]
                                         (mapv (fn [[key payload _]]
                                                 {:xt/id (str :test/legacy "\n" key)
                                                  :biff-xtdb-kv/namespace (str :test/legacy)
                                                  :biff-xtdb-kv/key key
                                                  :biff-xtdb-kv/value (bytes payload)})
                                               fixtures))])]
                         (is (= [{:committed true}]
                                (xt/q node ["SELECT committed FROM xt.txs WHERE _id = ?"
                                            (:tx-id receipt)]))))
                       (ledger node)))]
        (with-biff config
          (fn [{:biff.core/keys [kv-get kv-set kv-list]
                :biff.xtdb/keys [node] :as ctx}]
            (is (= before (ledger node)))
            (is (= ["false" "map"] (kv-list ctx :test/legacy)))
            (doseq [[key payload value] fixtures]
              (is (= value (kv-get ctx :test/legacy key)))
              (let [row (first (xt/q node ["SELECT \"biff_xtdb_kv$value\" FROM biff_xtdb_kv WHERE _id = ?"
                                           (str :test/legacy "\n" key)]))]
                (is (= (seq (bytes payload)) (seq (:biff-xtdb-kv/value row))))))
            (is (= before (ledger node)))
            (kv-set ctx :test/legacy "map" {:updated [false 9]})
            (kv-set ctx :test/legacy "new" :new)))
        (with-biff config
          (fn [{:biff.core/keys [kv-get kv-list] :as ctx}]
            (is (false? (kv-get ctx :test/legacy "false")))
            (is (= {:updated [false 9]} (kv-get ctx :test/legacy "map")))
            (is (= :new (kv-get ctx :test/legacy "new")))
            (is (= ["false" "map" "new"] (kv-list ctx :test/legacy)))))))))
