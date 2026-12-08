(ns gesso.model.mapped-schema
  "Derive XTDB 2.2.1 column declarations from the closed mapped model slice.
   No data initialization, host admission or complete physical schema proof."
  (:require [clojure.string :as str]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.model.certified-plan :as plan]
            [gesso.model.mapped-frame :as frame]
            [gesso.model.mapped-residual :as residual]
            [gesso.model.tx :as tx]
            [xtdb.util :as xt-util]))

(def ^:private framework-tables
  #{:gesso_live_outbox :gesso_commands :gesso_initializations
    :gesso_publication_manifests :gesso_transition_evidence})

(defn- reject! [reason details]
  (throw (ex-info "Invalid mapped schema declaration."
                  (assoc details :error/type ::invalid-schema :reason reason))))

(defn- table! [table]
  (when-not (and (simple-keyword? table)
                 (re-matches #"[a-z][a-z0-9_]*" (name table))
                 (not (framework-tables table)))
    (reject! :invalid-model-table {:table table}))
  table)

(defn- column! [field]
  (when-not (keyword? field)
    (reject! :invalid-model-field {:field field}))
  (let [column (name (xt-util/kw->normal-form-kw field))]
    (cond
      (= :xt/id field) "_id"
      (and (re-matches #"[a-z][a-z0-9_$]*" column)
           (not (str/starts-with? (name field) "_"))
           (not (str/starts-with? column "xt$"))) column
      :else (reject! :invalid-model-field {:field field}))))

(defn- add-fields! [tables table fields]
  (when-not (contains? tables table)
    (reject! :undeclared-model-table {:table table}))
  (update tables table into fields))

(defn table-columns!
  "Derive a deterministic map of model tables to SQL column names. Recheck
   the original operation projections and supplemental/residual declarations.
   Seed rows contribute their existing field names, never their values.
   Unknown auxiliary tables need separate schema support; fail closed.
   The result covers only this declared slice, not arbitrary callbacks."
  [{:keys [catalog target-map document-effects residual-assertion-derivations
           publication-derivations auxiliary-tables]} seed]
  (let [operations (:operations catalog)
        ids (mapv :id operations)]
    (when-not (and (vector? operations) (seq ids)
                   (= (count ids) (count (set ids)))
                   (= (set ids) (:declared-operation-ids catalog))
                   (map? document-effects) (= (set ids) (set (keys document-effects)))
                   (set? auxiliary-tables) (every? framework-tables auxiliary-tables))
      (reject! :invalid-model-catalog {}))
    (let [mappings (into {} (map (fn [{:keys [id construction]}]
                                    (when-not (= id (get-in construction [:subject :id]))
                                      (reject! :operation-subject-mismatch {:id id}))
                                    [id (plan/check-target-mapping! construction target-map)]))
                         operations)
          _ (doseq [[kind table] (vals target-map) :when (not= :journal-slot kind)]
              (table! table))
          _ (doseq [[id mapping] mappings]
              (frame/check-effects! mapping (get document-effects id)))
          _ (when (some? residual-assertion-derivations)
              (residual/check-catalog! mappings operations residual-assertion-derivations))
          mapped (reduce (fn [tables [kind table _ field]]
                           (if (= :journal-slot kind) tables
                               (update tables (table! table) (fnil conj #{:xt/id})
                                       (keyword (str/replace (name field) "_" "-")))))
                         {} (vals target-map))
          effected (reduce (fn [tables [[_ table _] extras]]
                             (add-fields! tables table (keys extras)))
                           mapped (mapcat seq (vals document-effects)))
          guarded (reduce (fn [tables {:keys [document-layout subject-checks]}]
                            (let [tables (reduce (fn [m [[table _] entries]]
                                                   (add-fields! m table (map second (filter #(= :prestate (first %)) entries))))
                                                 tables document-layout)]
                              (reduce (fn [m [table _ field]] (add-fields! m table [field]))
                                      tables subject-checks)))
                          effected (remove nil? (vals residual-assertion-derivations)))
          published (if (nil? publication-derivations) guarded
                        (do
                          (when-not (and (map? publication-derivations)
                                         (= (set ids) (set (keys publication-derivations))))
                            (reject! :incomplete-publication-catalog {}))
                          (reduce (fn [tables [id declaration]]
                                    (reduce (fn [m {:keys [target field]}]
                                              (when-not (and (= :document (first target))
                                                             (contains? (get-in mappings [id :write-targets]) target))
                                                (reject! :invalid-publication-target {:id id}))
                                              (add-fields! m (second target) [field]))
                                            tables (:contributions declaration)))
                                  guarded publication-derivations)))
          seeded (do
                   (when-not (vector? seed) (reject! :invalid-seed {}))
                   (reduce (fn [tables [op table & rows :as entry]]
                             (when-not (and (vector? entry) (= :put-docs op) (seq rows)
                                            (every? #(and (map? %) (some? (:xt/id %))) rows))
                               (reject! :invalid-seed {:table table}))
                             (reduce (fn [m row] (add-fields! m table (keys row))) tables rows))
                           published seed))]
      (into (sorted-map)
            (map (fn [[table fields]]
                   (let [columns (mapv column! fields)]
                     (tx/require-distinct-field-identities! fields {:entity-type table :phase :schema})
                     [table (vec (sort columns))]))) seeded))))

(defn declaration-ops [source seed]
  (mapv (fn [[table columns]]
          [(str "CREATE TABLE \"" (name table) "\" ("
                (str/join ", " (map #(str "\"" % "\"") columns)) ")")])
        (table-columns! source seed)))

(defn declare!
  "Submit derived model declarations through the normal adapter. Must be
   invoked at an owned schema boundary, before admitting application writes."
  [node source seed]
  (xtdb/execute-tx! node (declaration-ops source seed)))
