(ns gesso.compat.biff-xtdb-test
  (:require [clojure.test :refer [deftest is]]
            [com.biffweb.xtdb :as biff]
            [gesso.model.core]
            [next.jdbc :as jdbc]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]))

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
