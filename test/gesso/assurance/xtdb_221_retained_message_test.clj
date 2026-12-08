(ns gesso.assurance.xtdb-221-retained-message-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [gesso.assurance.xtdb-source-log :as source]
            [gesso.assurance.xtdb-envelope :as envelope]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration)
           (java.util HexFormat)
           (xtdb.api.log Log Log$Record SourceMessage$Tx SourceMessage$FlushBlock)
           (xtdb.util Iid MsgIdUtil)))

(defn- exercise! [node]
  (let [database (db/primary-db node)
        ^Log log (.getSourceLog database)
        id (:tx-id (xt/execute-tx node [["ASSERT TRUE"]]))
        aborted (:tx-id (xt/submit-tx node [["ASSERT FALSE"]]))
        maintenance (.getMsgId (.appendMessageBlocking
                                  log (SourceMessage$FlushBlock. Long/MAX_VALUE) 0))]
    (.awaitSourceBlocking database maintenance (Duration/ofSeconds 15))
    (doseq [[tx-id sql] [[id "ASSERT TRUE"] [aborted "ASSERT FALSE"]]]
      (let [r (source/observe-source-message! node tx-id)]
        (is (= :source-message-observed (:status r)) (pr-str r))
        (is (= tx-id (:tx-id r)))
        (is (= [{:kind :sql :query sql :args []}] (:operations r)))
        (is (= [1] (:logged-operation-spans r)))
        (is (= :xtdb-2.2.1/decoded-source-log-v1 (:provider-profile r)))
        (is (= :none (:authority r)))
        (is (= :not-issued (:certificate r)))))
    (is (= {:status :unsupported :reason :message-byte-limit}
           (source/observe-source-message! node id {:max-message-bytes 1})))
    (is (= :not-a-transaction-message
           (:reason (source/observe-source-message! node maintenance))))
    (is (= :source-message-not-retained
           (:reason (source/observe-source-message! node (+ maintenance 1000000)))))
    (is (= :unsupported-log-identity
           (:reason (source/observe-source-message! node (MsgIdUtil/offsetToMsgId 1 0)))))
    [id aborted]))

(deftest in-memory-retained-message
  (with-open [node (xtn/start-node {})]
    (exercise! node)))

(deftest local-retained-message
  (let [root (Files/createTempDirectory "gesso-221-retained-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}]
    (try
      (let [ids (with-open [node (xtn/start-node config)] (exercise! node))]
        (with-open [node (xtn/start-node config)]
          (doseq [id ids]
            (is (= :source-message-observed
                   (:status (source/observe-source-message! node id)))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest retained-parameterized-sql-and-document-put
  (with-open [node (xtn/start-node {})]
    (xt/execute-tx node [["CREATE TABLE probe (_id, label)"]])
    (let [doc {:xt/id "probe" :label "a"}
          id (:tx-id (xt/execute-tx node [["ASSERT ? = ?" 42 42]
                                          [:put-docs :probe doc]]))
          r (source/observe-source-message! node id)
          ^Log log (.getSourceLog (db/primary-db node))
          ^Log$Record record (first (iterator-seq (.iterator (.readRecords log 0 id (inc id)))))
          raw (.toByteArray (.getTxOps ^SourceMessage$Tx (.getMessage record)))
          decoded (source/observe-operation-bytes! node raw)]
      (is (= :operation-bytes-observed (:status decoded)))
      (is (= :xtdb-2.2.1/decoded-operation-bytes-v1 (:provider-profile decoded)))
      (is (= (:operations r) (:operations decoded)))
      (is (= :source-message-observed (:status r)) (pr-str r))
      (is (= [{:kind :sql :query "ASSERT ? = ?" :args [42 42]}
              {:kind :put-docs :table :public/probe :documents [doc]
               :iids [(.formatHex (HexFormat/of) (Iid/getAsIid "probe"))] :bounds {}}]
             (:operations r)))
      (is (= [1 1] (:logged-operation-spans r)))
      (is (= [{:xt/id "probe" :label "a"}] (xt/q node "SELECT * FROM probe"))))))

(deftest retained-envelope-preserves-221-placeholder-text
  (with-open [node (xtn/start-node {})]
    (xt/execute-tx node [["CREATE TABLE probe (_id, label)"]])
    (let [ops [["ASSERT ? = ?" 42 42] [:put-docs :probe {:xt/id "probe" :label "a"}]]
          id (:tx-id (xt/execute-tx node ops))
          observed (source/observe-source-message! node id)
          check #(envelope/check-envelope! node id % true)]
      (is (= :matched (:status (check ops))))
      (is (= :xtdb-2.2.1/restricted-envelope-v1 (:profile (check ops))))
      (is (= :operation-sequence-mismatch (:reason (check (assoc-in ops [0 1] 43)))))
      (is (= :unsupported-assertion-text (:reason (check (assoc-in ops [0 0] "ASSERT $1 = $2")))))
      (with-redefs [source/observe-source-message! (constantly (assoc observed :provider-profile :xtdb-2.2.0-beta1/decoded-source-log-v1))]
        (is (= :source-profile-mismatch (:reason (check ops)))))
      (is (= :invalid (envelope/binding-status {:envelope-profile :xtdb-2.2.0-beta1/expected-transition-envelope-v1
                                                :envelope-fingerprint (str "sha256:" (apply str (repeat 64 "a")))}))))))
