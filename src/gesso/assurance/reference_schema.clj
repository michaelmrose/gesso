(ns gesso.assurance.reference-schema
  "Selected XTDB 2.2.1 empty-table declaration grammar. No general DDL."
  (:require [clojure.string :as str]))

(def ^:private unquoted-tables
  #{"gesso_live_outbox" "gesso_commands" "gesso_initializations"
    "gesso_publication_manifests" "gesso_transition_evidence"})

(def ^:private unquoted-columns
  #{"_id" "profile_version" "descriptor" "catalog_fingerprint"
    "case_fingerprint" "initialization_fingerprint" "guard_profile"
    "guard_prefix_fingerprint" "induction_fingerprint" "mapping_fingerprint"
    "transition_fingerprint" "alternative" "input_derivation_fingerprint"
    "prestate_witness" "input_witness" "witness_fingerprint"
    "poststate_fingerprint" "envelope_profile" "envelope_fingerprint"})

(defn declaration
  "Parse the selected unquoted infrastructure and public-qualified quoted
   declaration forms emitted by Gesso. Preserve the attempted physical column names."
  [op]
  (when (and (vector? op) (nil? (meta op)) (= 1 (count op))
             (string? (first op)) (<= (count (first op)) 16384))
    (let [sql (first op)
          plain (re-matches #"CREATE TABLE ([a-z][a-z0-9_]*) \(([_a-z0-9$, ]+)\)" sql)
          quoted (re-matches #"CREATE TABLE \"public\"\.\"([a-z][a-z0-9_]*)\" \(([\"_a-z0-9$, ]+)\)" sql)]
      (when-let [[_ table body] (or plain quoted)]
        (let [parts (str/split body #", " -1)
              columns (if plain parts
                          (mapv #(second (re-matches #"\"([^\"]+)\"" %)) parts))]
          (when (and (<= 1 (count columns) 256)
                     (some #{"_id"} columns)
                     (or quoted (and (unquoted-tables table)
                                     (every? #(or (unquoted-columns %)
                                                  (re-matches #"gesso\$[a-z0-9_$]+" %)) columns)))
                     (= (count columns) (count (set columns)))
                     (every? #(and (string? %) (re-matches #"(?:_id|[a-z][a-z0-9_$]*)" %)) columns))
            [(keyword table) (vec columns)]))))))

(defn declarations
  "All operations must be distinct supported declarations, in a bounded
   nonempty transaction. Nil means this is not a selected schema group."
  [ops]
  (when (and (vector? ops) (nil? (meta ops)) (<= 1 (count ops) 256))
    (let [ds (mapv declaration ops)]
      (when (and (every? some? ds) (= (count ds) (count (set (map first ds)))))
        (into {} ds)))))
