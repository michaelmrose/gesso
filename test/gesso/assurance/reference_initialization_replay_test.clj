(ns gesso.assurance.reference-initialization-replay-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-replay-input :as input]
            [gesso.assurance.reference-transaction :as current]
            [gesso.assurance.reference-provider :as reference]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-temporal :as temporal]
            [gesso.live.consistency.xtdb :as adapter]
            [gesso.live.outbox.initialization :as initialization]
            [gesso.live.outbox.schema :as schema]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration)))

(defn- project [clocked? sql args]
  (#'input/project-operation clocked? {:kind :sql :query sql :args args}))

(deftest selected-initialization-absence-projection
  (let [marker "ASSERT 0 = (SELECT COUNT(*) FROM gesso_initializations WHERE _id = $1)"
        marker-op ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_initializations WHERE _id = ?)" "source"]
        tables [:requests :request_assignments :memberships :gesso_commands
                :gesso_transition_evidence :gesso_live_outbox]]
    (is (= marker-op (project false marker ["source"])))
    (is (= #{:gesso_initializations} (current/operation-tables marker-op)))
    (is (nil? (project true marker ["source"])))
    (is (= marker-op (project true (first marker-op) ["source"])))
    (doseq [args [[] [""] [1] ["s" "extra"]]]
      (is (nil? (project true (first marker-op) args))))
    (doseq [table tables
            :let [sql (str "ASSERT 0 = (SELECT COUNT(*) FROM " (name table) ")")]]
      (is (= [sql] (project false sql [])))
      (is (= #{table} (current/operation-tables [sql])))
      (is (= [sql] (project true sql [])))
      (is (nil? (project true sql ["extra"])))
      (is (nil? (project false sql ["extra"]))))
    (doseq [[sql args] [[marker []] [marker [""]] [marker [1]] [marker ["s" "extra"]]
                        ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_initializations WHERE _id = $2)" ["s"]]
                        ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_initializations WHERE _id = $01)" ["s"]]
                        ["ASSERT 1 = (SELECT COUNT(*) FROM requests)" []]
                        ["ASSERT 0 = (SELECT COUNT(*) FROM requests) -- comment" []]
                        ["ASSERT 0 = (SELECT COUNT(*) FROM unrelated)" []]
                        ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_other)" []]]]
      (is (nil? (project false sql args)) (pr-str [sql args])))))


(deftest retained-clocked-initialization-root
  (let [root (Files/createTempDirectory "gesso-retained-initialization-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        mapped #{:requests :request_assignments :memberships}
        tables (into mapped #{:gesso_commands :gesso_live_outbox :gesso_transition_evidence
                              :gesso_initializations :gesso_publication_manifests})
        seed [[:put-docs :requests {:xt/id "r1" :status :open}]
              [:put-docs :memberships {:xt/id "m1" :active true}]]
        checked (zipmap [:catalog-fingerprint :case-fingerprint :initialization-fingerprint]
                        (map #(str "sha256:" (apply str (repeat 64 %))) ["a" "b" "c"]))
        source "source-a"
        ops (initialization/transaction source seed mapped checked)
        competing (initialization/transaction "source-b" seed mapped checked)
        partial (into [[:put-docs :gesso_initializations (initialization/marker "rollback" checked)]] competing)
        await! (fn [node id]
                 (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 15)))
        check! (fn [node fresh ids]
                 (await! node (peek ids))
                 (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                       inputs (:clocked-replay-inputs sample)
                       prediction (temporal/replay-clocked inputs)
                       report (reference/compare-local-processed-retained-clocked-execution! node tables)
                       expected {:tx-id (:receipt-tx-id fresh) :system-time (:system-time fresh) :ops ops}]
                   (is (= :observed (:status sample)) (pr-str (dissoc sample :clocked-replay-inputs :payload-fingerprint)))
                   (is (= ids (:transaction-ids sample) (:operation-message-ids sample)))
                   (is (= [ops ops competing partial] (mapv #(get-in % [:transaction :ops]) (rest inputs))))
                   (is (= expected (:transaction (second inputs))))
                   (is (= :predicted (:status prediction)))
                   (is (= tables (set (keys (:declared-schema prediction)))))
                   (is (= [true true false false false] (mapv :committed? (:history prediction))))
                   (is (= [nil nil 0 4 5] (mapv :failed-assertion-index (:history prediction))))
                   (is (= :matched (:status report)) (pr-str report))
                   (is (= 5 (:transaction-count report)))
                   (is (= {:ledger true :retained-envelopes true :selected-history true :outcome-kind true} (:checks report)))
                   (is (= [:none :not-issued :not-established] ((juxt :authority :certificate :provider-refinement) report)))
                   (is (= :matched (:status (reference/compare-local-processed-retained-transaction! node tables expected))))
                   (is (= :selected-retained-transaction-mismatch
                          (:reason (reference/compare-local-processed-retained-transaction! node tables (assoc expected :ops (subvec ops 1))))))
                   (is (= :operation-sequence-mismatch
                          (:reason (adapter/check-initialization-envelope! node (:tx-id expected) (subvec ops 1)))))
                   (is (= :unsupported (:status (reference/compare-local-processed-retained-clocked-execution! node (disj tables :memberships)))))
                   (is (= :retained-replay-provider-not-migrated
                          (:reason (coverage/observe-local-processed-retained-replay-inputs! node))))
                   (is (= [(initialization/marker source checked)] (xt/q node "SELECT * FROM gesso_initializations")))
                   (is (= [{:xt/id "r1" :status :open}] (xt/q node "SELECT * FROM requests")))
                   (let [readback (initialization/initialize-and-readback! node source seed mapped checked)]
                     (is (= (dissoc fresh :receipt-tx-id) readback))
                     (is (= {:initialization-tx-id (:receipt-tx-id fresh) :initialization-envelope :matched}
                            (initialization/check-retained-initialization! node source seed mapped checked readback)))
                     (is (= ids (:transaction-ids (coverage/observe-local-processed-retained-clocked-inputs! node)))))))]
    (try
      (let [[fresh ids] (with-open [node (xtn/start-node config)]
                          (schema/ensure-owned-schema! node {:requests ["_id" "status"]
                                                            :request_assignments ["_id"]
                                                            :memberships ["_id" "active"]})
                          (let [schema-rows (xt/q node "SELECT _id, committed FROM xt.txs")
                                _ (is (= 1 (count schema-rows)))
                                _ (is (true? (:committed (first schema-rows))))
                                schema-id (:xt/id (first schema-rows))
                                fresh (initialization/initialize-and-readback! node source seed mapped checked)
                                ids (into [schema-id (:receipt-tx-id fresh)]
                                          (map (fn [attempt]
                                                 (let [id (:tx-id (xt/submit-tx node attempt))]
                                                   (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                                                   id)))
                                          [ops competing partial])]
                            (check! node fresh ids)
                            [fresh ids]))]
        (with-open [node (xtn/start-node config)]
          (check! node fresh ids)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
