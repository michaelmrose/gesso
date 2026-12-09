(ns gesso.assurance.reference-transition-evidence-replay-test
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
            [gesso.assurance.reference-transaction :as current]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox.schema :as schema]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.inductive-plan :as inductive]
            [gesso.model.mapped-frame :as frame]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration Instant)))

(defn- fingerprint [id]
  (:fingerprint (subject/describe-subject {:kind :rule :id id :interface {:fixture true}})))

(defn- evidence [id prefix]
  ;; Use the production record encoder with fixture premises, not an
  ;; admitted application or an independently checked abstract witness.
  (#'inductive/transition-evidence
   {:catalog-fingerprint (fingerprint :example/catalog)
    :induction-fingerprint (fingerprint :example/induction)
    :input-derivations {:example/claim {}}}
   :example/claim {:fingerprint (fingerprint :example/mapping)
                   :transition-fingerprint (fingerprint :example/transition)}
   id {:example/count 2 :example/owner nil :example/status :example/open}
   {:example/next-count 3 :example/enabled true :example/helper "helper-a"}
   {:example/count 3 :example/owner "helper-a" :example/status :claimed}
   (frame/prefix-evidence! prefix)))

(defn- guarded [id]
  (let [prefix [["ASSERT ? = ?" 1 1]]
        command (resolution/command-record {:command-id (identity/command-id id)
                                             :principal (identity/principal "helper-a")
                                             :operation :example/claim :arguments {}}
                                            {:status :claimed} "t1")]
    (envelope/bind-transition-envelope!
     (into [["ASSERT 0 = (SELECT COUNT(*) FROM gesso_transition_evidence WHERE _id = ?)" id]]
           (concat prefix [["ASSERT 0 = (SELECT COUNT(*) FROM gesso_commands WHERE _id = ?)" id]
                           [:put-docs :gesso_commands command]
                           [:put-docs :gesso_transition_evidence (evidence id prefix)]])))))

(deftest strict-retained-transition-evidence-writes
  (let [root (Files/createTempDirectory "gesso-retained-transition-evidence-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        t (Instant/parse "2026-01-01T00:00:00Z")
        a (guarded "c1") b (guarded "c2")
        witness (peek (peek a))
        probe [:put-docs :guard_probe {:xt/id "probe" :written true}]
        declarations (conj (filterv #(re-find #"^CREATE TABLE gesso_(commands|transition_evidence) " (first %))
                                    (schema/infrastructure-declaration-ops))
                           ["CREATE TABLE \"public\".\"guard_probe\" (\"_id\", \"written\")"])
        txs [declarations a (into [probe] a) b]
        tables #{:gesso_transition_evidence :gesso_commands :guard_probe}
        check! (fn [node expected]
                 (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                       inputs (:clocked-replay-inputs sample)
                       prediction (temporal/replay-clocked inputs)
                       report (reference/compare-local-processed-retained-clocked-execution! node tables)
                       evidence-input (second inputs)
                       id (:tx-id (second expected)) body (get (#'fixture/read-bytes node) id)
                       arrow! arrow/decode-bounded-operations
                       ops (-> body payload/decode-payload :message :tx-ops arrow! :operations)]
                   (is (= :observed (:status sample)) (pr-str (dissoc sample :clocked-replay-inputs :payload-fingerprint)))
                   (is (= expected (mapv :transaction inputs)))
                   (is (= (mapv :tx-id expected) (:transaction-ids sample) (:operation-message-ids sample)))
                   (is (= (mapv :system-time expected) (mapv :requested-system-time inputs)))
                   (is (every? #(= :execute (get-in % [:clock :decision])) inputs))
                   (is (= :predicted (:status prediction)))
                   (is (= [true true false true] (mapv :committed? (:history prediction))))
                   (is (= 1 (:failed-assertion-index (nth (:history prediction) 2))))
                   (is (= tables (set (keys (:declared-schema prediction)))))
                   (is (= tables (temporal/required-observation-tables (mapv #(dissoc % :tx-id) (rest expected)))))
                   (is (= :matched (:status report)) (pr-str report))
                   (is (= 4 (:transaction-count report)))
                   (is (= {:ledger true :retained-envelopes true :selected-history true :outcome-kind true}
                          (:checks report)))
                   (is (= :matched (:status (reference/compare-local-processed-retained-committed-transaction! node tables (second expected)))))
                   (is (= :selected-retained-transaction-mismatch
                          (:reason (reference/compare-local-processed-retained-transaction!
                                    node tables (assoc-in (second expected) [:ops 4 2 :poststate-fingerprint]
                                                          (fingerprint :example/substituted))))))
                   (is (= :none (:authority report)))
                   (is (= :not-issued (:certificate report)))
                   (is (= :not-established (:provider-refinement report)))
                   (is (= :unsupported (:status (reference/compare-local-processed-retained-clocked-execution! node (disj tables :gesso_transition_evidence)))))
                   (is (= :retained-replay-provider-not-migrated
                          (:reason (coverage/observe-local-processed-retained-replay-inputs! node))))
                   (is (= [witness] (xt/q node ["SELECT * FROM gesso_transition_evidence WHERE _id = ?" "c1"])))
                   (is (empty? (xt/q node "SELECT * FROM guard_probe")))
                   (doseq [[i mutate] [[0 #(update % :query str/replace "?" "$2")]
                                       [0 #(update % :query str/replace "?" "$01")]
                                       [0 #(assoc % :args [(random-uuid)])]
                                       [0 #(assoc % :args [""])]
                                       [0 #(update % :args conj "c2")]
                                       [0 #(update % :query str " -- comment")]
                                       [4 #(assoc-in % [:documents 0 :prestate-witness] [["example" "count" 2]])]
                                       [4 #(assoc-in % [:documents 0 :input-witness] (vec (repeat 65 ["example" "x" "nil"])))]
                                       [4 #(assoc-in % [:documents 0 :guard-profile] :example/unsupported.v5)]]]
                     (is (not= (nth ops i) (mutate (nth ops i))))
                     (with-redefs [arrow/decode-bounded-operations #(update-in (arrow! %) [:operations i] mutate)]
                       (let [r (input/decode-clocked-replay-input id body (:frame-micros evidence-input)
                                                                 (:system-time (first expected)))]
                         (is (= :unsupported (:status r)) (pr-str r))
                         (is (not (contains? r :transaction))))))))]
    (is (envelope/bound-transition-envelope? a))
    (is (= 4 (:profile-version witness)))
    (is (= frame/guard-profile (:guard-profile witness)))
    (is (= [["example" "count" "integer" "2"] ["example" "owner" "nil"]
            ["example" "status" "qualified-keyword" "example" "open"]]
           (:prestate-witness witness)))
    (is (= :unsupported (:status (current/execute {} [[:put-docs :gesso_other witness]]))))
    (is (= :unsupported (:status (current/execute {} [[:put-docs :gesso_transition_evidence (assoc witness :profile-version 3)]]))))
    (try
      (let [expected (with-open [node (xtn/start-node config)]
                       (let [database (db/primary-db node)
                             history (mapv (fn [i ops]
                                             (let [time (.plusSeconds t (dec i))
                                                   id (:tx-id (xt/submit-tx node ops {:system-time time}))]
                                               (.awaitTxBlocking database id (Duration/ofSeconds 30))
                                               {:tx-id id :system-time time :ops ops})) (range) txs)]
                         (.awaitSourceBlocking database (:tx-id (peek history)) (Duration/ofSeconds 30))
                         (check! node history)
                         history))]
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (:tx-id (peek expected)) (Duration/ofSeconds 30))
          (check! node expected)))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))
