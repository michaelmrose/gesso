(ns gesso.assurance.reference-operation-correspondence-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-arrow-operations :as arrow]
            [gesso.assurance.reference-arrow-operations-test :as fixture]
            [gesso.assurance.reference-arrow-values :as values]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-operation-correspondence :as correspondence]
            [gesso.assurance.xtdb-source-log :as provider]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration)))

(defn- check! [node id nullable-id]
  (let [bytes (#'fixture/retained-operation-bytes node id)
        nullable (#'fixture/retained-operation-bytes node nullable-id)
        observed (provider/observe-source-message! node id)
        read! provider/observe-operation-bytes!
        compare! #(correspondence/compare-operation-bytes! node %)
        r (compare! bytes)]
    (is (= :matched (:status r)) (pr-str r))
    (is (= :matched (:operation-correspondence r)))
    (is (= correspondence/profile (:profile r)))
    (is (= :none (:authority r)))
    (is (= :not-issued (:certificate r)))
    (is (= (select-keys observed [:operations :logged-operation-spans])
           (select-keys (read! node bytes) [:operations :logged-operation-spans])))
    (is (= :decoded (:status (arrow/decode-mixed-bounded-sql-put nullable))))
    (let [r (compare! nullable)]
      (is (= :unsupported (:status r)))
      (is (= :provider-operation-unavailable (:reason r)))
      (is (= :unsupported-sql-argument (:decode-reason r)))
      (is (not (contains? r :operation-correspondence))))
    (with-redefs [provider/observe-operation-bytes! (fn [& _] (throw (AssertionError. "provider must not run")))]
      (is (= :independent-operation-unsupported (:reason (compare! (byte-array [1 2 3])))))
      (is (= :operation-byte-limit (:reason (compare! nil)))))
    (doseq [[field change] [[:operations #(assoc-in % [1 :args 0] [99])]
                            [:operations #(assoc-in % [0 :iids 0] "wrong")]
                            [:operations #(vec (reverse %))]
                            [:logged-operation-spans #(update % 0 inc)]]]
      (with-redefs [provider/observe-operation-bytes!
                    (fn [node bytes] (update (read! node bytes) field change))]
        (let [r (compare! bytes)]
          (is (= :mismatch (:status r)))
          (is (= field (:field r)))
          (is (= :operation-correspondence-mismatch (:reason r)))
          (is (not (contains? r :operation-correspondence)))
          (is (not-any? #(contains? r %) [:operations :logged-operation-spans :bytes])))))
    (with-redefs [provider/observe-operation-bytes!
                  (fn [node bytes] (assoc (read! node bytes) :provider-profile
                                         :xtdb-2.2.0-beta1/decoded-operation-bytes-v1))]
      (let [r (compare! bytes)]
        (is (= :unsupported (:status r)))
        (is (= :unexpected-provider-profile (:reason r)))
        (is (not (contains? r :operation-correspondence)))))
    (with-redefs [provider/observe-operation-bytes! (fn [& _] {:status :unavailable :reason :provider-read-failed})]
      (is (= :unavailable (:status (compare! bytes)))))
    (is (= r (compare! bytes)))))

(deftest selected-mixed-operation-correspondence
  (let [root (Files/createTempDirectory "gesso-operation-correspondence-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        put [:put-docs :foo {:xt/id 1 :name "a"}]]
    (try
      (let [[id nullable-id]
            (with-open [node (xtn/start-node config)]
              (let [database (db/primary-db node)
                    submit! (fn [ops] (let [id (:tx-id (xt/submit-tx node ops))]
                                        (.awaitSourceBlocking database id (Duration/ofSeconds 15)) id))
                    _ (xt/execute-tx node [["CREATE TABLE foo (_id, name)"]])
                    id (submit! [put ["ASSERT ? IS NOT NULL" [[1 2] []]]
                                 ["ASSERT ? IS NOT NULL" [[3]]] ["ASSERT TRUE"]])
                    nullable-id (submit! [put ["ASSERT ? IS NULL" nil]])]
                (is (= [{:xt/id 1 :name "a"}] (xt/q node "SELECT * FROM foo")))
                (check! node id nullable-id)
                [id nullable-id]))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) nullable-id (Duration/ofSeconds 15))
          (check! node id nullable-id)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(defn- check-single-layouts! [node [sql-id put-id nullable-id unsupported-id]]
  (let [decode arrow/decode-bounded-operations
        compare! #(correspondence/compare-operation-bytes! node %)
        read! #(#'fixture/retained-operation-bytes node %)]
    (doseq [[id kind iid-status spans] [[sql-id :sql :not-applicable [1 1 1]]
                                       [put-id :put-docs :matched [1 1]]]]
      (let [bytes (read! id)
            r (decode bytes)
            observed (provider/observe-source-message! node id)
            match (compare! bytes)
            tags (first (#'fixture/buffer-starts bytes))]
        (is (= :decoded (:status r)) (pr-str r))
        (is (= arrow/bounded-operation-profile (:profile r)))
        (is (= iid-status (:iid-correspondence r)))
        (is (every? #(= kind (:kind %)) (:operations r)))
        (is (= (:operations r) (:operations observed)))
        (is (= spans (:logged-operation-spans r) (:logged-operation-spans observed)))
        (is (= :matched (:status match)) (pr-str match))
        (is (= arrow/bounded-operation-profile (:decoder-profile match)))
        (is (= :unsupported (:status (arrow/decode-mixed-bounded-sql-put bytes))))
        (is (not-any? #(contains? match %) [:operations :logged-operation-spans :bytes]))
        (with-redefs [provider/observe-operation-bytes!
                      (fn [& _] (throw (AssertionError. "provider must not run")))]
          (is (= :independent-operation-unsupported
                 (:reason (compare! (#'fixture/edit-byte bytes tags 1))))))
        (let [retained (coverage/observe-local-processed-retained-operation! node id)]
          (is (= :observed (:status retained)) (pr-str retained))
          (is (= id (:operation-message-id retained)))
          (is (= :matched (:operation-correspondence retained))))))
    (let [r (compare! (read! nullable-id))]
      (is (= :unsupported (:status r)))
      (is (= :unsupported-sql-argument (:decode-reason r))))
    (with-redefs [provider/observe-operation-bytes!
                  (fn [& _] (throw (AssertionError. "provider must not run")))]
      (is (= :independent-operation-unsupported (:reason (compare! (read! unsupported-id)))))
      (doseq [id [sql-id put-id]]
        (with-redefs [values/max-value-slots 0]
          (let [r (compare! (read! id))]
            (is (= :unsupported (:status r)))
            (is (= :arrow-aggregate-value-limit (:decode-reason r)))
            (is (not (contains? r :operation-correspondence)))))))))

(deftest selected-single-layout-correspondence
  (let [root (Files/createTempDirectory "gesso-single-layout-correspondence-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}]
    (try
      (let [ids (with-open [node (xtn/start-node config)]
                  (let [database (db/primary-db node)
                        submit! (fn [ops] (let [id (:tx-id (xt/submit-tx node ops))]
                                            (.awaitSourceBlocking database id (Duration/ofSeconds 15)) id))
                        ids [(submit! [["ASSERT ? IS NOT NULL" [[1 2] []]]
                                       ["ASSERT ? IS NOT NULL" [[3]]] ["ASSERT TRUE"]])
                             (submit! [[:put-docs :foo {:xt/id 1 :items [[1 2]]}]
                                       [:put-docs :bar {:xt/id "x" :ok false}]])
                             (submit! [["ASSERT ? IS NULL" nil]])
                             (submit! [["ASSERT ? IS NOT NULL" 1.5]])]]
                    (check-single-layouts! node ids)
                    ids))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (peek ids) (Duration/ofSeconds 15))
          (check-single-layouts! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest selected-signed-int32-argument-correspondence
  (let [root (Files/createTempDirectory "gesso-operation-int32-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        args [(int Integer/MIN_VALUE) (int -1) (int 0) (int Integer/MAX_VALUE) Long/MAX_VALUE]
        sql (into ["ASSERT ? < ? AND ? < ? AND ? > 0"] args)]
    (try
      (with-open [node (xtn/start-node config)]
        (doseq [ops [[sql] [[:put-docs :probe {:xt/id "a"}] sql]]]
          (let [id (:tx-id (xt/submit-tx node ops))
                _ (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                bytes (#'fixture/retained-operation-bytes node id)
                decoded (arrow/decode-bounded-operations bytes)
                observed (provider/observe-operation-bytes! node bytes)
                actual (:args (peek (:operations decoded)))]
            (is (= :decoded (:status decoded)) (pr-str decoded))
            (is (= args actual))
            (is (= (mapv class args) (mapv class actual)))
            (is (= (mapv class args) (mapv class (:args (peek (:operations observed))))))
            (is (= :matched (:status (correspondence/compare-operation-bytes! node bytes))))
            (is (= :unsupported (:status (arrow/decode-mixed-bounded-sql-put bytes))))
            (is (= :unsupported (:status (arrow/decode-bounded-operations
                                          (java.util.Arrays/copyOf bytes (dec (alength bytes))))))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest selected-wide-argument-column-correspondence
  (let [root (Files/createTempDirectory "gesso-operation-wide-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        limit arrow/max-bounded-argument-columns
        sql (fn [n] (into [(str "ASSERT ? IN (" (str/join "," (repeat (dec n) "?")) ")")] (range n)))
        check! (fn [node ids]
                 (doseq [[n id] (map vector [64 65 limit (inc limit)] ids)]
                   (let [bytes (#'fixture/retained-operation-bytes node id)
                         r (arrow/decode-bounded-operations bytes)]
                     (is (= (if (<= n limit) :decoded :unsupported) (:status r)))
                     (if (<= n limit)
                       (do
                         (is (= (vec (range n)) (:args (peek (:operations r)))))
                         (is (= :matched (:status (correspondence/compare-operation-bytes! node bytes))))
                         (is (= r (with-redefs [values/max-value-slots n] (arrow/decode-bounded-operations bytes))))
                         (let [failure (with-redefs [values/max-value-slots (dec n)] (arrow/decode-bounded-operations bytes))]
                           (is (= :unsupported (:status failure)))
                           (is (= :arrow-aggregate-value-limit (:reason failure)))
                           (is (not (contains? failure :operations)))))
                       (do
                         (is (= :unsupported-integer-schema (:reason r)))
                         (is (not (contains? r :operations)))
                         (with-redefs [provider/observe-operation-bytes! (fn [& _] (throw (AssertionError. "provider must not run")))]
                           (is (= :independent-operation-unsupported (:reason (correspondence/compare-operation-bytes! node bytes)))))))))
                 (let [old-bytes (#'fixture/retained-operation-bytes node (nth ids 4))
                       bytes (#'fixture/retained-operation-bytes node (peek ids))
                       r (arrow/decode-bounded-operations bytes)]
                   (is (= :decoded (:status (arrow/decode-mixed-bounded-sql-put old-bytes))))
                   (is (= :unsupported-integer-schema (:reason (arrow/decode-mixed-bounded-sql-put bytes))))
                   (is (= :decoded (:status r)))
                   (is (= :matched (:status (correspondence/compare-operation-bytes! node bytes))))
                   (is (= r (with-redefs [values/max-value-slots 67] (arrow/decode-bounded-operations bytes))))
                   (let [failure (with-redefs [values/max-value-slots 66] (arrow/decode-bounded-operations bytes))]
                     (is (= :arrow-aggregate-value-limit (:reason failure)))
                     (is (not (contains? failure :operations))))))]
    (try
      (with-open [node (xtn/start-node config)]
        (let [database (db/primary-db node)
              ids (mapv (fn [ops] (:tx-id (xt/submit-tx node ops)))
                        (into (mapv (fn [n] [["ASSERT FALSE"] (sql n)]) [64 65 limit (inc limit)])
                              (map (fn [n] [["ASSERT FALSE"] [:put-docs :probe {:xt/id "a"}] (sql n)]) [64 65])))]
          (.awaitSourceBlocking database (peek ids) (Duration/ofSeconds 30))
          (check! node ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
