(ns gesso.assurance.xtdb-221-source-coverage-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-source-coverage :as coverage]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.time Duration Instant)
           (xtdb.api.log Log Log$Record SourceMessage$FlushBlock
                         SourceMessage$DetachDatabase SourceMessage$LegacyTx)))

(deftest single-partition-source-coverage
  (with-open [node (xtn/start-node {})]
    (let [database (db/primary-db node)
          ^Log log (.getSourceLog database)
          flush! (fn []
                   (let [id (.getMsgId (.appendMessageBlocking
                                       log (SourceMessage$FlushBlock. Long/MAX_VALUE) 0))]
                     (.awaitSourceBlocking database id (Duration/ofSeconds 10))
                     id))
          initial (coverage/observe-processed-coverage! node)
          first-id (flush!)
          tx-id (:tx-id (xt/submit-tx node [["ASSERT TRUE"]]))
          _ (.awaitTxBlocking database tx-id (Duration/ofSeconds 10))
          last-id (flush!)
          observed (coverage/observe-processed-coverage! node)]
      (is (= :observed (:status initial)) (pr-str initial))
      (is (= [] (:transaction-ids initial)))
      (is (= -1 (:last-message-id initial)))
      (is (< first-id tx-id last-id))
      (is (= :observed (:status observed)) (pr-str observed))
      (is (= [tx-id] (:transaction-ids observed)))
      (is (= 2 (:maintenance-count observed)))
      (is (= last-id (:last-message-id observed) (:processed-message-id observed)))
      (is (= :none (:authority observed)))
      (is (= :not-issued (:certificate observed))))))

(deftest source-classification-refuses-unknown-and-lifecycle-messages
  (let [classify #'coverage/classify-records
        record #(Log$Record. 0 %1 Instant/EPOCH %2)
        flush (SourceMessage$FlushBlock. Long/MAX_VALUE)]
    (is (= :source-record-coverage-gap (:reason (classify [(record 1 flush)] 1))))
    (is (= :source-record-coverage-gap (:reason (classify [(record 0 flush) (record 0 flush)] 1))))
    (doseq [message [nil (SourceMessage$DetachDatabase. "other")
                     (SourceMessage$LegacyTx. (byte-array 0))]]
      (is (= :unsupported-source-message-kind
             (:reason (classify [(record 0 message)] 0)))))))
