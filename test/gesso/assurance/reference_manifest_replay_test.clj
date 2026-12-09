(ns gesso.assurance.reference-manifest-replay-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-arrow-operations :as arrow]
            [gesso.assurance.reference-provider :as reference]
            [gesso.assurance.reference-replay-input :as input]
            [gesso.assurance.reference-replay-input-test :as fixture]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-source-payload :as payload]
            [gesso.assurance.reference-temporal :as temporal]
            [gesso.live.consistency.xtdb :as adapter]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.schema :as schema]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration Instant)))

(deftest strict-retained-manifest-establishment
  (let [root (Files/createTempDirectory "gesso-retained-manifest-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}]
                :storage [:local {:path (str root "/storage")}]}
        t (Instant/parse "2026-01-01T00:00:00Z")
        descriptor "[[[\"request\" \"changed\"] [\"request\" \"id\"] []]]"
        establish (fn [source] (#'manifest/expected-establishment source descriptor))
        a (establish "source-a") b (establish "source-b")
        c (establish "source-c") d (establish "source-d")
        publication (:tx-op (outbox/prepare! {:intent-ids [(java.util.UUID. 0 1)]
                                             :source-id "source-b" :operation :request/claim
                                             :purpose :request/refresh}
                                            [{:topic :request/changed :id "r"}]))
        txs [a (assoc-in a [2 2 :descriptor] "different") [publication] b c
             (into [(peek d)] d) d]
        declarations (into (schema/declaration-ops)
                           (filter #(str/starts-with? (first %) "CREATE TABLE gesso_publication_manifests "))
                           (schema/infrastructure-declaration-ops))
        tables #{:gesso_publication_manifests :gesso_live_outbox}
        submit! (fn [node i ops]
                  (let [time (.plusSeconds t i)
                        id (:tx-id (xt/submit-tx node ops {:system-time time}))]
                    (.awaitTxBlocking (db/primary-db node) id (Duration/ofSeconds 15))
                    {:tx-id id :system-time time :ops ops}))
        check! (fn [node expected]
                 (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                       inputs (:clocked-replay-inputs sample)
                       prediction (temporal/replay-clocked inputs)
                       report (reference/compare-local-processed-retained-clocked-execution! node tables)
                       manifest-input (second inputs)
                       id (:tx-id (second expected)) body (get (#'fixture/read-bytes node) id)
                       arrow! arrow/decode-bounded-operations
                       ops (-> body payload/decode-payload :message :tx-ops arrow! :operations)]
                   (is (= :observed (:status sample)) (pr-str (dissoc sample :clocked-replay-inputs :payload-fingerprint)))
                   (is (= expected (mapv :transaction inputs)))
                   (is (= (mapv :tx-id expected) (:transaction-ids sample) (:operation-message-ids sample)))
                   (is (= (mapv :system-time expected) (mapv :requested-system-time inputs)))
                   (is (every? #(= :execute (get-in % [:clock :decision])) inputs))
                   (is (= :predicted (:status prediction)))
                   (is (= [true true false true false true false true] (mapv :committed? (:history prediction))))
                   (is (= [0 1 1] (mapv :failed-assertion-index (filter #(not (:committed? %)) (:history prediction)))))
                   (is (= tables (temporal/required-observation-tables (mapv #(dissoc % :tx-id) (rest expected)))))
                   (is (= :matched (:status report)) (pr-str report))
                   (is (= 8 (:transaction-count report)))
                   (is (= tables (set (keys (:declared-schema prediction)))))
                   (is (= {:ledger true :retained-envelopes true :selected-history true :outcome-kind true}
                          (:checks report)))
                   (is (= :none (:authority report)))
                   (is (= :not-issued (:certificate report)))
                   (is (= :not-established (:provider-refinement report)))
                   (is (= :retained-replay-provider-not-migrated
                          (:reason (coverage/observe-local-processed-retained-replay-inputs! node))))
                   (doseq [scope [#{:gesso_publication_manifests} #{:gesso_live_outbox}]]
                     (is (= :unsupported (:status (reference/compare-local-processed-retained-clocked-execution! node scope)))))
                   (doseq [[i mutate] [[0 #(update % :query str/replace "?" "$2")]
                                      [0 #(update % :query str/replace "?" "$01")]
                                      [0 #(assoc % :args [(java.util.UUID. 0 1)])]
                                      [0 #(assoc % :args [""])]
                                      [0 #(update % :args conj "source-a")]
                                      [0 #(update % :query str " -- comment")]
                                      [2 #(assoc-in % [:documents 0 :descriptor] (apply str (repeat 4097 "x")))]]]
                     (is (not= (nth ops i) (mutate (nth ops i))))
                     (with-redefs [arrow/decode-bounded-operations #(update-in (arrow! %) [:operations i] mutate)]
                       (let [r (input/decode-clocked-replay-input id body (:frame-micros manifest-input)
                                                                 (:system-time (first expected)))]
                         (is (= :unsupported (:status r)))
                         (is (not (contains? r :transaction))))))
                   ;; The general clocked grammar admits a count-of-one guard.
                   ;; It must not be confused with this exact startup writer.
                   (let [mutate #(update % :query str/replace "ASSERT 0" "ASSERT 1")
                         changed (with-redefs [arrow/decode-bounded-operations
                                               #(update-in (arrow! %) [:operations 0] mutate)]
                                   (input/decode-clocked-replay-input id body (:frame-micros manifest-input)
                                                                     (:system-time (first expected))))
                         changed-tx (:transaction changed)
                         changed-prediction (temporal/replay-clocked [(first inputs) changed])]
                     (is (not= (first ops) (mutate (first ops))))
                     (is (= :decoded (:status changed)))
                     (is (= (update-in (second expected) [:ops 0 0] str/replace "ASSERT 0" "ASSERT 1")
                            changed-tx))
                     (is (= :predicted (:status changed-prediction)))
                     (is (= [true false] (mapv :committed? (:history changed-prediction))))
                     (is (= 0 (:failed-assertion-index (peek (:history changed-prediction)))))
                     (is (= :matched (:status (adapter/check-manifest-envelope! node id a))))
                     (is (= :operation-sequence-mismatch
                            (:reason (adapter/check-manifest-envelope! node id (:ops changed-tx)))))
                     (is (= :selected-retained-transaction-mismatch
                            (:reason (reference/compare-local-processed-retained-transaction! node tables changed-tx)))))))]
    (try
      (let [expected (with-open [node (xtn/start-node config)]
                       ;; Exercise the real startup writer. Only submission is
                       ;; wrapped to assign a deterministic transaction clock.
                       (let [declaration-tx (submit! node -1 declarations)
                             first-tx (atom nil)]
                         (with-redefs [adapter/execute-tx! (fn [n ops] (reset! first-tx (submit! n 0 ops)))]
                           (is (nil? (manifest/require-compatible! node "source-a" descriptor))))
                         (is (= a (:ops @first-tx)))
                         (let [expected (into [declaration-tx @first-tx] (map-indexed #(submit! node (inc %1) %2) (rest txs)))]
                           (.awaitSourceBlocking (db/primary-db node) (:tx-id (peek expected)) (Duration/ofSeconds 15))
                           (check! node expected)
                           expected)))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (:tx-id (peek expected)) (Duration/ofSeconds 15))
          (check! node expected)
          (is (nil? (manifest/require-compatible! node "source-a" descriptor)))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
