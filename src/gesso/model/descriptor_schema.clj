(ns gesso.model.descriptor-schema
  "Derive XTDB column declarations from conventional persisted model descriptors.
   This declares the named top-level fields, not Malli validation rules or
   arbitrary additional fields of an open document map. No implicit writes."
  (:require [clojure.string :as str]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.model.schema :as model-schema]
            [gesso.model.tx :as tx]
            [xtdb.util :as xt-util]))

(def ^:private framework-tables
  #{"gesso_live_outbox" "gesso_commands" "gesso_initializations"
    "gesso_publication_manifests" "gesso_transition_evidence"})

(defn- reject! [reason details]
  (throw (ex-info "Invalid descriptor schema declaration."
                  (assoc details :error/type ::invalid-schema :reason reason))))

(defn- table! [entity]
  (let [table (xt-util/str->normal-form-str (name entity))
        schema (xt-util/str->normal-form-str (or (namespace entity) "public"))]
    ;; The conventional descriptor slice owns public model tables only.
    ;; Other SQL schemas need an explicit schema ownership contract.
    (when-not (and (= "public" schema)
                   (re-matches #"[a-z][a-z0-9_]*" table)
                   (not (framework-tables table)))
      (reject! :invalid-model-table {:entity-type entity}))
    table))

(defn- column! [field]
  (when-not (and (keyword? field) (not= :malli.core/default field))
    (reject! :invalid-model-field {:field field}))
  (let [column (name (xt-util/kw->normal-form-kw field))]
    (cond
      (= :xt/id field) "_id"
      (and (re-matches #"[a-z][a-z0-9_$]*" column)
           (not (str/starts-with? (name field) "_"))
           (not (str/starts-with? column "xt$"))) column
      :else (reject! :invalid-model-field {:field field}))))

(defn table-columns!
  "Return normalized public SQL table names and sorted declared columns.
   Use the existing Malli persisted document introspection,
   including optional/private fields, not Graph projections. Refuse aliases,
   duplicate descriptors, reserved tables/columns and missing XTDB identity.
   Full model/operation validation remains the model compiler's responsibility."
  [descriptors]
  (when-not (and (sequential? descriptors) (seq descriptors))
    (reject! :invalid-descriptor-collection {}))
  (doseq [descriptor descriptors]
    (when-not (and (map? descriptor) (keyword? (:entity-type descriptor))
                   (some? (:document-schema descriptor)))
      (reject! :invalid-descriptor {:descriptor descriptor})))
  (let [entities (mapv :entity-type descriptors)]
    (when-not (= (count entities) (count (set entities)))
      (reject! :duplicate-model-table {:entity-types entities}))
    (tx/require-distinct-entity-identities! entities)
    (into (sorted-map)
          (map (fn [descriptor]
                 (let [entity (:entity-type descriptor)
                       table (table! entity)
                       fields (model-schema/field-keys (:document-schema descriptor))
                       columns (mapv column! fields)]
                   (when-not (some #{:xt/id} fields)
                     (reject! :missing-xtdb-identity {:entity-type entity}))
                   (tx/require-distinct-field-identities!
                    fields {:entity-type entity :phase :schema})
                   [table (vec (sort columns))])))
          descriptors)))

(defn declaration-ops
  "Deterministic SQL DDL derived from the descriptor collection; no seed data."
  [descriptors]
  (mapv (fn [[table columns]]
          [(str "CREATE TABLE \"public\".\"" table "\" ("
                (str/join ", " (map #(str "\"" % "\"") columns)) ")")])
        (table-columns! descriptors)))

(defn declare!
  "Explicitly declare the model tables in one adapter transaction, at the
   owned initialization boundary. An installed submission policy still applies."
  [node descriptors]
  (xtdb/execute-tx! node (declaration-ops descriptors)))
