(ns gesso.assurance.operational-reservation-retained-cut
  "Selected quiescent local ledger reconciliation, not writer exclusion."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-reservation-writer-inventory :as writers]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.maintenance-policy :as maintenance]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.schema :as schema])
  (:import [java.time Instant ZonedDateTime]))

(defn- instant [x]
  (cond (instance? Instant x) x
        (instance? ZonedDateTime x) (.toInstant ^ZonedDateTime x)))

(defn- domain-ops [{:keys [path before after intents]} slot]
  (if (= writers/bootstrap path)
    [["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE _id = ?)" 0 slot]
     [:put-docs physical/table after]]
    (let [{:keys [guard-ops tx-op]}
          (outbox/prepare! {:intent-ids (mapv :xt/id intents)
                            :source-id physical/outbox-source-id
                            :operation path :purpose :gesso.live/refresh}
                           [{:topic (:publication-topic reservation/surface) :id slot :change/kind :updated}])]
      (into guard-ops
            [["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE (_id = ?) AND (status = ?) AND (claims = ?) AND (audit_tag = ?))"
              1 slot (:status before) (:claims before) (:audit-tag before)]
             ["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE (_id = ?) AND (revision = ?) AND (updated_at = ?))"
              1 slot (:revision before) (:updated-at before)]
             [:put-docs physical/table after] tx-op]))))

(defn- worker-id [node q ledger intent-ids {:keys [api outcome tx-options tx-result admission tx-ops]}]
  (when (and (= :execute-tx api) (= :returned outcome) (empty? tx-options)
             (= :worker (:kind admission)))
    (let [{:keys [tx-id system-time]} (xtdb/tx-consistency tx-result)
          id (:intent-id admission)
          origin (:worker-origin admission)
          entry (get ledger tx-id)]
      (when (and (contains? intent-ids id) (instance? Instant system-time)
                 (true? (:committed entry)) (= system-time (instant (:system-time entry)))
                 (= :matched-scheduled-maintenance (:call-chain origin))
                 (= physical/outbox-source-id (:source-id origin)))
        (let [at (fn [t] (q ["SELECT *, _system_from FROM gesso_live_outbox FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?" system-time t id]))
              before (at (.minusNanos ^Instant system-time 1000))
              after (at system-time)
              row (first after)
              reconstructed (when (= 1 (count before) (count after))
                              (maintenance/historical-worker-envelope physical/outbox-source-id system-time (first before) row))]
          (when (and reconstructed (= (:maintenance reconstructed) (:maintenance origin))
                     (= id (:xt/id row)) (= (:command-id admission) (:gesso.live.outbox/command-id row))
                     (= (:worker-id origin) (:gesso.live.outbox/lease-owner row))
                     (= :matched (:status (envelope/check-worker-envelope! node tx-id (:ops reconstructed))))
                     (= :matched (:status (envelope/check-worker-attempt-envelope!
                                           node tx-id (envelope/project-worker-attempt-ops (:maintenance reconstructed) tx-ops) true))))
            tx-id))))))

(defn- schema-id
  "Match the actual first committed transaction, not merely current tables.
   The fixed model layout and framework column inventory describe the only
   supported pre-manifest declaration. Later DDL remains unexplained."
  [node entries manifest-id]
  (let [entry (first (sort-by :xt/id entries))
        id (:xt/id entry)
        required (assoc (schema/infrastructure-table-columns)
                        "gesso_v1494_reservation_slots"
                        ["_id" "audit_tag" "claims" "created_at"
                         "revision" "status" "updated_at"])
        ops (mapv (fn [[table columns]]
                    [(str "CREATE TABLE \"public\".\"" table "\" ("
                          (str/join ", " (map #(str "\"" % "\"") columns)) ")")])
                  required)]
    (when (and (integer? id) (integer? manifest-id) (< id manifest-id)
               (true? (:committed entry)))
      (let [observed (envelope/check-diagnostic-envelope! node id ops true :schema)]
        (when (and (= :matched (:status observed))
                   (= envelope/schema-diagnostic-profile (:profile observed))
                   (= envelope/diagnostic-outcome-profile (:outcome-observation-profile observed))
                   (= id (:tx-id observed)) (true? (:committed? observed))
                   (= (count ops) (:operation-count observed)))
          id)))))

(defn observe!
  "Reconcile selected evidence at a submitted frontier that must remain
   unchanged across all reads, with ledger and historical row reads pinned
   to one snapshot. This assumes a trusted local provider and serial sample
   collection, not exclusion of raw writers or historical policy identity.
   Refuse copied captures; never report their contents or writer capabilities."
  [system assembly delegate slot samples captures]
  (let [node (:xtdb/connectable system)
        generation (::host/owned-policy-token system)
        selected? #(and (host/installed-binding-matches? system assembly delegate)
                        (= (reservation/publication-selection) (get-in system [host/config-key :assembled-publication]))
                        (= (reservation/publication-descriptor) (::host/publication-manifest system))
                        (physical/selected-policy-generation-matches? node slot generation true))
        base {:scope :selected-reservation-retained-cut-v1
              :unqualified-ingress (set (keys (ingress/reviewed-entry-points)))
              :complete-writer-coverage :not-established :generation-correspondence :not-established
              :authority :none :certificate :not-issued}
        unavailable (assoc base :status :unavailable)]
    (if-not (and (vector? samples) (vector? captures) (selected?))
      unavailable
      (try
        (let [frontier (frontier/query-options! node)
              snapshot (xtdb/q node "SHOW SNAPSHOT_TOKEN" frontier)
              token (:snapshot-token (first snapshot))]
          (if-not (and (= 1 (count snapshot)) (string? token) (seq token))
            unavailable
            (let [opts (assoc frontier :snapshot-token token :current-time (Instant/now))
                  q #(xtdb/q node % opts)
                  entries (q "SELECT _id, committed, system_time FROM xt.txs")
                  ledger (into {} (map (juxt :xt/id identity)) entries)
                  domain (writers/observe! system assembly delegate slot samples)
                  manifest (manifest/check-retained-establishment! node physical/outbox-source-id (reservation/publication-descriptor))
                  mid (:manifest-tx-id manifest)
                  mids (if (and (= :matched (:manifest-envelope manifest)) (true? (get-in ledger [mid :committed]))) [mid] [])
                  accepted (keep-indexed (fn [i s] (when-not (contains? (:unmatched-sample-indices domain) i) s)) samples)
                  domains (filterv (fn [s] (and (true? (get-in ledger [(:tx-id s) :committed]))
                                                (= (instant (:system-time s)) (instant (get-in ledger [(:tx-id s) :system-time])))
                                                (= :matched (:status (envelope/check-envelope! node (:tx-id s) (domain-ops s slot) true))))) accepted)
                  valid-captures (filterv #(and (= :matched-local-policy-outcome-window (:policy-window %))
                                                 (= :returned (:outcome %)) (xtdb/policy-capture-origin-matches? % node)) captures)
                  intent-ids (set (map :xt/id (mapcat :intents domains)))
                  worker-calls (filter #(= :worker (get-in % [:admission :kind])) (mapcat :calls valid-captures))
                  worker-ids (mapv #(worker-id node q ledger intent-ids %) worker-calls)
                  sid (when (seq mids) (schema-id node entries mid))
                  ids (concat (when (some? sid) [sid]) mids (map :tx-id domains) (remove nil? worker-ids))
                  duplicates (set (keep (fn [[id n]] (when (> n 1) id)) (frequencies ids)))
                  matched (set/difference (set ids) duplicates)
                  committed (set (map :xt/id (filter #(true? (:committed %)) entries)))
                  other (set (map :xt/id (remove #(true? (:committed %)) entries)))
                  stable? (and (= (count entries) (count ledger)) (= :observed (:retained-snapshot domain))
                               (= :matched-selected-current (:installed-policy-generation domain))
                               (= frontier (frontier/query-options! node)) (selected?))]
              (if-not stable? unavailable
                (merge base {:status :observed
                             :matched-transaction-ids matched
                             :unexplained-committed-ids (set/difference committed matched)
                             :unqualified-other-outcome-ids other
                             :duplicate-evidence-ids duplicates
                             :schema-matched? (and (some? sid) (contains? matched sid))
                             :manifest-matched? (= 1 (count mids))
                             :domain-matched-count (count domains)
                             :unmatched-domain-count (- (count samples) (count domains))
                             :worker-matched-count (count (remove nil? worker-ids))
                             :unmatched-worker-count (count (filter nil? worker-ids))
                             :invalid-capture-count (- (count captures) (count valid-captures))
                             :missing-domain-writers (:missing-writers domain)
                             :unmatched-domain-version-rows (:unmatched-version-rows domain)})))))
        (catch InterruptedException e (.interrupt (Thread/currentThread)) (throw e))
        (catch clojure.lang.ExceptionInfo _ unavailable)))))
