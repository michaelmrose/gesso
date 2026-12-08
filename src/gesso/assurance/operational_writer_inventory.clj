(ns gesso.assurance.operational-writer-inventory
  "Selected Claim retained writer observations. Not a generation history or proof."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.operational-installation-inventory :as installation]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.model.certified-plan :as plan]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.inductive-plan :as induction]))

(defn- original-mappings [{:keys [catalog target-map]}]
  (into {} (map (fn [{:keys [id construction]}]
                  [id (plan/check-target-mapping! construction target-map)]))
        (:operations catalog)))

(defn- puts [tx table]
  (into [] (mapcat (fn [[op target & docs]]
                    (when (and (= :put-docs op) (= table (if (map? target) (:into target) target)))
                      docs))) (:ops tx)))

(defn- selected-row [node description original writers tx]
  (let [journals (puts tx :gesso_commands)
        evidence (puts tx :gesso_transition_evidence)]
    (when (or (seq journals) (seq evidence))
      (let [record (first journals) witness (first evidence)
            alternative (:alternative witness)
            mapping (get-in description [:operation-mappings alternative])
            binding (:gesso.command/binding record)
            outcome (get-in original [:outcome-declarations alternative])
            result (xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)])
            committed (:committed (first result))
            matched? (and (= 1 (count journals) (count evidence) (count result))
                          (contains? writers alternative)
                          (boolean? committed)
                          (try (resolution/require-record record) true
                               (catch clojure.lang.ExceptionInfo _ false))
                          (= (:xt/id record) (:xt/id witness))
                          (= 4 (:profile-version witness))
                          (= (:catalog-fingerprint description) (:catalog-fingerprint witness))
                          (= (:induction-fingerprint description) (:induction-fingerprint witness))
                          (= (:fingerprint mapping) (:mapping-fingerprint witness))
                          (= (:transition-fingerprint mapping) (:transition-fingerprint witness))
                          (contains? (:write-targets mapping)
                                     [:journal-slot (identity/raw-value (:principal binding)) (:operation binding)])
                          (= outcome {:arguments (:arguments binding) :outcome (:gesso.command/outcome record)}))]
        (if matched?
          {:tx-id (:tx-id tx) :alternative alternative :committed committed}
          {:tx-id (:tx-id tx) :status :unmatched})))))

(defn observe-claim!
  "Join original alternatives to the current installed mapping, and separately
   inspect selected journal/evidence puts in a stable processed retained cut.
   Aborted attempts are not commits. Read-only replay requires separate
   observations. No claim that a historical transaction used this generation,
   that the payload is a correct execution, or that HTTP dispatched it."
  [system assembly delegate admission]
  (let [original (model/model-source)
        mappings (original-mappings original)
        writers (into #{} (keep (fn [[id m]] (when (seq (:write-targets m)) id))) mappings)
        readers (set/difference (set (keys mappings)) writers)
        installed (installation/observe-claim! system assembly delegate admission)
        description (when (= :selected-installation-matched (:status installed))
                      (induction/describe-mapped-admission admission))
        current? (= mappings (:operation-mappings description))
        node (:xtdb/connectable system)
        sample (when current? (coverage/observe-local-processed-retained-clocked-inputs! node))
        rows (when (and (= :observed (:status sample))
                        (= coverage/processed-retained-clocked-inputs-profile
                           (:processed-retained-clocked-inputs-profile sample))
                        (vector? (:clocked-replay-inputs sample)))
               (into [] (keep #(selected-row node description original writers %)) (mapv :transaction (:clocked-replay-inputs sample))))
        stable? (and (some? rows)
                     (= sample (coverage/observe-local-processed-retained-clocked-inputs! node))
                     (= installed (installation/observe-claim! system assembly delegate admission)))
        accepted (if stable? (filterv #(contains? % :committed) rows) [])
        committed (into #{} (comp (filter :committed) (map :alternative)) accepted)
        aborted (into #{} (comp (remove :committed) (map :alternative)) accepted)]
    {:scope :selected-claim-retained-writer-inventory
     :source-fingerprint (:source-fingerprint installed)
     :required-writers writers :required-read-only readers
     :installed-alternatives (if current? (set (keys mappings)) #{})
     :missing-installed-alternatives (if current? #{} (set (keys mappings)))
     :retained-cut (if stable? :observed :unavailable)
     :transactions accepted
     :unmatched-transactions (if stable? (into #{} (keep #(when (= :unmatched (:status %)) (:tx-id %))) rows) #{})
     :committed-alternatives committed :aborted-alternatives aborted
     :missing-committed-alternatives (set/difference writers committed)
     :unobserved-read-only readers
     :unobserved-dispatch (set (keys (:required-routes installed)))
     :generation-correspondence :not-established :physical-refinement :not-established
     :authority :none :certificate :not-issued}))
