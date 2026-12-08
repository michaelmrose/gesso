(ns gesso.live.outbox.schema
  "XTDB 2.2.1 declarations of the Live infrastructure physical columns.
   Declare before the first guarded write or discovery read, at the host's
   schema-initialization boundary. This is not seed or migration evidence."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.consistency.xtdb :as xtdb]))

(def ^:private columns
  ;; Every field written by intent construction, acquisition and acknowledgment.
  ;; Temporal system columns are supplied by XTDB, not declared here.
  ["_id"
   "gesso$live$outbox$type" "gesso$live$outbox$version"
   "gesso$live$outbox$status" "gesso$live$outbox$source_id"
   "gesso$live$outbox$operation" "gesso$live$outbox$purpose"
   "gesso$live$outbox$topic" "gesso$live$outbox$subject_id"
   "gesso$live$outbox$change_kind" "gesso$live$outbox$command_id"
   "gesso$live$outbox$lease_id" "gesso$live$outbox$lease_owner"
   "gesso$live$outbox$lease_until"
   "gesso$live$outbox$dispatch_receipt_id" "gesso$live$outbox$dispatch_adapter"])

(defn declaration-ops
  "Pure, fixed SQL declaration. No caller-supplied identifiers or dummy rows."
  []
  [[(str "CREATE TABLE gesso_live_outbox (" (str/join ", " columns) ")")]])

(defn declare!
  "Execute the schema declaration through the normal XTDB adapter, waiting
   for its indexed result. Invoke explicitly before installing an admitted
   writer policy; this function does not bypass an installed policy."
  [node]
  (xtdb/execute-tx! node (declaration-ops)))

(def ^:private infrastructure-columns
  ;; The fixed physical layouts, independent of application model mappings.
  ;; Transition evidence includes the fields added by envelope binding.
  [["gesso_commands"
    ["_id" "gesso$command$revision" "gesso$command$created_at"
     "gesso$command$updated_at" "gesso$command$binding"
     "gesso$command$status" "gesso$command$outcome"]]
   ["gesso_initializations"
    ["_id" "profile_version" "catalog_fingerprint" "case_fingerprint"
     "initialization_fingerprint"]]
   ["gesso_publication_manifests"
    ["_id" "profile_version" "descriptor"]]
   ["gesso_transition_evidence"
    ["_id" "profile_version" "guard_profile" "guard_prefix_fingerprint"
     "catalog_fingerprint" "induction_fingerprint" "mapping_fingerprint"
     "transition_fingerprint" "alternative" "input_derivation_fingerprint"
     "prestate_witness" "input_witness" "witness_fingerprint"
     "poststate_fingerprint" "envelope_profile" "envelope_fingerprint"]]])

(defn infrastructure-declaration-ops
  "Fixed DDL for all five framework tables, in deterministic order. No
   model tables, data initialization or provider-history qualification."
  []
  (into (declaration-ops)
        (map (fn [[table fields]]
               [(str "CREATE TABLE " table " (" (str/join ", " fields) ")")]))
        infrastructure-columns))

(defn declare-infrastructure!
  "Declare all infrastructure tables in one explicit adapter transaction.
   The host must own this boundary before admitting application writers.
   Does not grant permission to bypass an existing submission policy."
  [node]
  (xtdb/execute-tx! node (infrastructure-declaration-ops)))

(defn infrastructure-table-columns
  "Fixed physical columns, keyed by normalized public table name."
  []
  (into (sorted-map "gesso_live_outbox" columns) infrastructure-columns))

(defn ensure-owned-schema!
  "Prepare the declared public schema before installing the writer policy.
   Only absent tables are created. A partial existing layout requires an
   explicit migration; never silently extend it or write dummy documents.
   A matching restart performs no schema transaction. The caller owns the
   node and must still establish all initialization and history obligations."
  [node model-columns]
  (when-not (or (nil? model-columns)
                (and (map? model-columns)
                     (every? (fn [[table fields]]
                               (and (simple-keyword? table)
                                    (re-matches #"[a-z][a-z0-9_]*" (name table))
                                    (not (contains? (infrastructure-table-columns) (name table)))
                                    (vector? fields) (some #{"_id"} fields)
                                    (= (count fields) (count (set fields)))
                                    (every? #(and (string? %)
                                                  (or (= "_id" %)
                                                      (re-matches #"[a-z][a-z0-9_$]*" %))) fields)))
                             model-columns)))
    (throw (ex-info "Invalid owned model schema." {:reason :invalid-owned-model-schema})))
  (let [required (into (infrastructure-table-columns)
                       (map (fn [[table fields]] [(name table) fields]))
                       model-columns)
        observe! (fn []
                   (reduce (fn [m {:keys [table-name column-name]}]
                             (update m table-name (fnil conj #{}) column-name))
                           {} (frontier/q-from! node
                                ["SELECT table_name, column_name FROM information_schema.columns WHERE table_schema = 'public'"])))
        check! (fn [observed]
                 (doseq [[table fields] required
                         :let [actual (get observed table)]
                         :when (and actual (not (set/subset? (set fields) actual)))]
                   (throw (ex-info "Existing table requires explicit schema migration."
                                   {:reason :existing-schema-incomplete :table table
                                    :missing-columns (set/difference (set fields) actual)}))))
        observed (observe!)
        _ (check! observed)
        missing (remove #(contains? observed (key %)) required)]
    (when (seq missing)
      (xtdb/execute-tx! node
        (mapv (fn [[table fields]]
                [(str "CREATE TABLE \"public\".\"" table "\" ("
                      (str/join ", " (map #(str "\"" % "\"") fields)) ")")])
              missing))
      (let [after (observe!)]
        (check! after)
        (when-not (every? #(contains? after %) (keys required))
          (throw (ex-info "Declared schema was not observed."
                          {:reason :schema-readback-missing})))))
    nil))
