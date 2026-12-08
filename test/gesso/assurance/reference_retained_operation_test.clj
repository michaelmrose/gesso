(ns gesso.assurance.reference-retained-operation-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-operation-correspondence :as operation]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-source-payload :as payload]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration)
           (xtdb.api.log Log SourceMessage$FlushBlock)))

(defn- no-match! [r]
  (is (not-any? #(contains? r %) [:operation-correspondence :operation-message-id :operation-message-ids
                                 :payload-correspondence :payload-fingerprint
                                 :operations :tx-ops :message :bytes :processed-message-id]))
  (is (= :none (:authority r)))
  (is (= :not-issued (:certificate r))))

(defn- check-retained! [node [flush-id tx-id other-id]]
  (let [observe! #(coverage/observe-local-retained-operation! node %)
        compare! operation/compare-operation-bytes!
        payload! payload/decode-payload
        calls (atom 0)
        r (with-redefs [operation/compare-operation-bytes!
                        (fn [node bytes] (swap! calls inc) (compare! node bytes))]
            (observe! tx-id))]
    (is (= 1 @calls))
    (is (= :observed (:status r)) (pr-str r))
    (is (= coverage/retained-operation-profile (:retained-operation-profile r)))
    (is (= operation/profile (:operation-profile r)))
    (is (= :matched (:payload-correspondence r) (:operation-correspondence r)))
    (is (= tx-id (:operation-message-id r)))
    (is (= [tx-id other-id] (:transaction-ids r)))
    (is (= [flush-id tx-id other-id] (:record-offsets r)))
    (is (= :none (:authority r)))
    (is (= :not-issued (:certificate r)))
    (is (not-any? #(contains? r %) [:operations :tx-ops :payload-fingerprint :processed-message-id]))
    (doseq [id [flush-id (inc tx-id) Long/MAX_VALUE]]
      (let [r (observe! id)]
        (is (= :unsupported (:status r)))
        (is (= :retained-transaction-not-framed (:reason r)))
        (no-match! r)))
    (let [r (observe! other-id)]
      (is (= :observed (:status r)))
      (is (= :matched (:operation-correspondence r)))
      (is (= other-id (:operation-message-id r))))
    (with-redefs [operation/compare-operation-bytes!
                  (fn [& _] (throw (AssertionError. "must not compare mismatched envelope")))
                  payload/decode-payload
                  (fn [bytes] (let [r (payload! bytes)]
                                (cond-> r (= :transaction (get-in r [:message :kind]))
                                  (assoc-in [:message :user] "different"))))]
      (let [r (observe! tx-id)]
        (is (= :mismatch (:status r)))
        (is (= :source-payload-mismatch (:reason r)))
        (is (= tx-id (:message-id r)))
        (no-match! r)))
    (doseq [bad [{:status :mismatch :reason :operation-correspondence-mismatch :field :operations}
                 {:status :unavailable :reason :provider-operation-unavailable}
                 {:status :matched :operation-correspondence :matched}]]
      (with-redefs [operation/compare-operation-bytes! (constantly bad)]
        (let [r (observe! tx-id)]
          (is (= (if (= :matched (:status bad)) :unsupported (:status bad)) (:status r)))
          (is (= :retained-operation-not-matched (:reason r)))
          (is (= tx-id (:message-id r)))
          (no-match! r))))
    ;; A later envelope mismatch must invalidate an earlier operation match.
    (let [seen (atom 0)]
      (with-redefs [payload/decode-payload
                    (fn [bytes] (let [r (payload! bytes)]
                                  (cond-> r (and (= :transaction (get-in r [:message :kind]))
                                                  (= 2 (swap! seen inc)))
                                    (assoc-in [:message :user] "different"))))]
        (let [r (observe! tx-id)]
          (is (= :mismatch (:status r)))
          (is (= other-id (:message-id r)))
          (no-match! r))))
    ;; The final byte reread remains inside the same observation.
    (let [read! @#'coverage/read-local-payloads!
          seen (atom 0)]
      (with-redefs-fn {#'coverage/read-local-payloads!
                      (fn [file frames]
                        (let [sample (read! file frames)]
                          (if (= 2 (swap! seen inc))
                            (let [copy (aclone ^bytes (nth sample 1))]
                              (aset-byte copy 0 (unchecked-byte (bit-xor 1 (aget copy 0))))
                              (assoc sample 1 copy))
                            sample)))}
        (fn [] (let [r (observe! tx-id)]
                 (is (= :unavailable (:status r)))
                 (is (= :source-payload-changed-during-observation (:reason r)))
                 (no-match! r)))))
    (is (= r (observe! tx-id)))))

(defn- check-processed-retained! [node [flush-id tx-id other-id]]
  (let [observe! #(coverage/observe-local-processed-retained-operation! node %)
        retained (coverage/observe-local-retained-operation! node tx-id)
        r (observe! tx-id)
        frontier {:submitted other-id :processed other-id :ingestion-failed? false}]
    (is (= :observed (:status r)) (pr-str r))
    (is (= coverage/local-processed-retained-operation-profile (:processed-retained-operation-profile r)))
    (is (= coverage/local-processed-profile (:processed-profile r)))
    (is (= other-id (:processed-message-id r) (:last-message-id r)))
    (is (= tx-id (:operation-message-id r)))
    (is (= retained (dissoc r :processed-retained-operation-profile :processed-profile :processed-message-id)))
    (doseq [[before after reason]
            [[(assoc frontier :processed tx-id) (assoc frontier :processed tx-id) :source-processing-incomplete]
             [(assoc frontier :processed (inc tx-id)) (assoc frontier :processed (inc tx-id)) :source-processed-offset-not-framed]
             [(assoc frontier :processed -1) (assoc frontier :processed -1) :source-processing-incomplete]
             [(assoc frontier :processed nil) (assoc frontier :processed nil) :source-frontier-contradiction]
             [(update frontier :processed inc) (update frontier :processed inc) :source-frontier-contradiction]
             [(assoc frontier :processed tx-id) frontier :source-frontier-changed-during-observation]
             [frontier (assoc frontier :ingestion-failed? true) :source-ingestion-failed]
             [(update frontier :submitted inc) (update frontier :submitted inc) :source-frontier-coverage-mismatch]
             [frontier (update frontier :submitted inc) :source-frontier-changed-during-observation]]]
      (let [samples (atom [before after])]
        (with-redefs-fn {#'coverage/read-local-frontier!
                         (fn [_] (let [v (first @samples)] (swap! samples subvec 1) v))}
          (fn []
            (let [r (observe! tx-id)]
              (is (= :unavailable (:status r)))
              (is (= reason (:reason r)) (pr-str r))
              (is (empty? @samples))
              (no-match! r))))))
    (doseq [bad [(dissoc retained :operation-correspondence)
                 (assoc retained :operation-message-id other-id)
                 (assoc retained :transaction-ids [other-id])
                 (assoc retained :operation-profile :other)
                 (assoc retained :authority :admitted)]]
      (with-redefs [coverage/observe-local-retained-operation! (constantly bad)]
        (let [r (observe! tx-id)]
          (is (= :unsupported (:status r)))
          (is (= :invalid-processed-retained-operation (:reason r)))
          (no-match! r))))
    (let [r (observe! flush-id)]
      (is (= :unsupported (:status r)))
      (no-match! r))
    (let [r (observe! other-id)]
      (is (= :observed (:status r)))
      (is (= :matched (:operation-correspondence r)))
      (is (= other-id (:operation-message-id r) (:processed-message-id r))))
    (with-redefs [operation/compare-operation-bytes!
                  (constantly {:status :mismatch :reason :operation-correspondence-mismatch})]
      (let [r (observe! tx-id)]
        (is (= :mismatch (:status r)))
        (is (= :retained-operation-not-matched (:reason r)))
        (no-match! r)))
    (is (= r (observe! tx-id)))))

(deftest retained-operation-requires-exact-local-transaction
  (doseq [id [nil -1 "0" 1.5 (inc (bigint Long/MAX_VALUE))]]
    (let [r (coverage/observe-local-retained-operation! nil id)]
      (is (= :invalid-retained-transaction-id (:reason r)))
      (no-match! r))
    (let [r (coverage/observe-local-processed-retained-operation! nil id)]
      (is (= :invalid-retained-transaction-id (:reason r)))
      (no-match! r)))
  (is (= :embedded-primary-log-required (:reason (coverage/observe-local-retained-operation! nil 0))))
  (with-open [node (xtn/start-node {})]
    (is (= :unsupported-source-log (:reason (coverage/observe-local-retained-operation! node 0))))))

(deftest retained-operation-correspondence-from-persistent-log
  (let [root (Files/createTempDirectory "gesso-retained-operation-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        put [:put-docs :foo {:xt/id 1 :name "a"}]]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [database (db/primary-db node)
                        ^Log log (.getSourceLog database)
                        flush-id (.getMsgId (.appendMessageBlocking log (SourceMessage$FlushBlock. Long/MAX_VALUE) 0))
                        tx-id (:tx-id (xt/submit-tx node [put ["ASSERT ? IS NOT NULL" [[1 2] []]]]))
                        other-id (:tx-id (xt/submit-tx node [["ASSERT TRUE"]]))
                        ids [flush-id tx-id other-id]]
                    (.awaitSourceBlocking database other-id (Duration/ofSeconds 15))
                    (check-retained! node ids)
                    (check-processed-retained! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check-retained! node ids)
          (check-processed-retained! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(defn- check-history! [node ids]
  (let [observe! #(coverage/observe-local-retained-history! node)
        processed! #(coverage/observe-local-processed-retained-history! node)
        compare! operation/compare-operation-bytes!
        calls (atom 0)
        r (with-redefs [operation/compare-operation-bytes!
                        (fn [node bytes] (swap! calls inc) (compare! node bytes))]
            (processed!))]
    (is (= (count ids) @calls))
    (is (= :observed (:status r)) (pr-str r))
    (is (= coverage/local-processed-retained-history-profile (:processed-retained-history-profile r)))
    (is (= coverage/retained-history-profile (:retained-history-profile r)))
    (is (= ids (:operation-message-ids r) (:transaction-ids r)))
    (is (= (if (seq ids) :matched :not-applicable) (:operation-correspondence r)))
    (is (= :matched (:payload-correspondence r)))
    (is (= :none (:authority r)))
    (is (= :not-issued (:certificate r)))
    (is (= (:last-message-id r) (:processed-message-id r)))
    (is (= (observe!) (dissoc r :processed-retained-history-profile :processed-profile :processed-message-id)))
    (is (not-any? #(contains? r %) [:operation-message-id :operations :tx-ops :payload-fingerprint]))
    (when (seq ids)
      (reset! calls 0)
      (with-redefs [operation/compare-operation-bytes!
                    (fn [node bytes]
                      (if (= (count ids) (swap! calls inc))
                        {:status :mismatch :reason :operation-correspondence-mismatch}
                        (compare! node bytes)))]
        (let [r (processed!)]
          (is (= :mismatch (:status r)))
          (is (= (peek ids) (:message-id r)))
          (is (= :retained-operation-not-matched (:reason r)))
          (no-match! r)))
      (let [sample (observe!)]
        (doseq [bad [(assoc sample :operation-message-ids (pop ids))
                     (assoc sample :operation-correspondence :not-applicable)
                     (assoc sample :transaction-ids (vec (reverse ids))
                                   :operation-message-ids (vec (reverse ids)))]]
          (with-redefs [coverage/observe-local-retained-history! (constantly bad)]
            (let [r (processed!)]
              (is (= :unsupported (:status r)))
              (is (= :invalid-processed-retained-history (:reason r)))
              (no-match! r)))))
      (let [frontier {:submitted (:last-message-id r) :processed -1 :ingestion-failed? false}]
        (with-redefs-fn {#'coverage/read-local-frontier! (constantly frontier)}
          (fn [] (let [r (processed!)]
                   (is (= :source-processing-incomplete (:reason r)))
                   (no-match! r)))))
      (let [read! @#'coverage/read-local-payloads!
            seen (atom 0)]
        (with-redefs-fn {#'coverage/read-local-payloads!
                        (fn [file frames]
                          (let [sample (read! file frames)]
                            (if (= 2 (swap! seen inc)) (pop sample) sample)))}
          (fn [] (let [r (processed!)]
                   (is (= :source-payload-changed-during-observation (:reason r)))
                   (no-match! r)))))
      (let [read! @#'coverage/read-local-payloads!]
        (with-redefs-fn {#'coverage/read-local-payloads! (fn [file frames] (pop (read! file frames)))}
          (fn [] (let [r (processed!)]
                   (is (= :source-payload-coverage-gap (:reason r)))
                   (no-match! r))))))
    (is (= r (processed!)))))

(deftest bounded-retained-operation-history
  (let [root (Files/createTempDirectory "gesso-retained-history-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        put [:put-docs :foo {:xt/id 1 :name "a"}]]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [database (db/primary-db node)
                        ^Log log (.getSourceLog database)
                        flush-id (.getMsgId (.appendMessageBlocking log (SourceMessage$FlushBlock. Long/MAX_VALUE) 0))
                        _ (.awaitSourceBlocking database flush-id (Duration/ofSeconds 15))
                        _ (check-history! node [])
                        ids (mapv #(:tx-id (xt/submit-tx node %))
                                  [[put] [["ASSERT TRUE"]] [put ["ASSERT ? IS NOT NULL" [[1 2] []]]]])]
                    (.awaitSourceBlocking database (peek ids) (Duration/ofSeconds 15))
                    (check-history! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (let [database (db/primary-db node)]
            (.awaitSourceBlocking database (peek ids) (Duration/ofSeconds 15))
            (check-history! node ids)
            (let [bad-id (:tx-id (xt/submit-tx node [["ASSERT ? IS NULL" nil]]))]
              (.awaitSourceBlocking database bad-id (Duration/ofSeconds 15))
              (let [r (coverage/observe-local-processed-retained-history! node)]
                (is (= :unsupported (:status r)))
                (is (= bad-id (:message-id r)))
                (is (= :retained-operation-not-matched (:reason r)))
                (no-match! r))
              (is (= :observed (:status (coverage/observe-local-processed-retained-operation! node (first ids)))))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
