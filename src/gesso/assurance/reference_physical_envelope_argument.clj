(ns gesso.assurance.reference-physical-envelope-argument
  "Join issued envelope correspondence to pinned selected physical rows."
  (:require [clojure.set :as set]
            [gesso.assurance.reference-issued-envelope-argument :as issued]
            [gesso.assurance.reference-admitted-step-argument :as admitted]
            [gesso.assurance.reference-mapped-outcome :as outcome]
            [gesso.assurance.reference-xtdb-provider-contract :as provider-contract]
            [gesso.model.inductive-plan :as induction]
            [gesso.assurance.reference-mapped-observed-recovery :as recovery]
            [gesso.assurance.reference-mapped-worker-envelope :as worker]
            [gesso.assurance.reference-retained-acquisition :as acquisition]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-temporal :as temporal]
            [gesso.assurance.reference-transition-refinement :as refinement]
            [gesso.assurance.reference-mapped-poststate :as poststate]
            [gesso.assurance.reference-recovery-invariant :as invariant]
            [xtdb.api :as xt]
            [xtdb.basis :as basis])
  (:import (java.time Instant ZonedDateTime)))

(def profile :conditional-physical-source-envelope-recovery-v1)
(def ^:private boundaries
  {#'issued/compare-recovery! issued/compare-recovery!
   #'recovery/compare-selected! recovery/compare-selected!
   #'recovery/compare-worker-interleaved! recovery/compare-worker-interleaved!
   #'worker/compare-issued-selection! worker/compare-issued-selection!
   #'worker/boundaries-current? worker/boundaries-current?
   #'acquisition/read-acquisition! acquisition/read-acquisition!
   #'coverage/observe-local-processed-retained-clocked-inputs! coverage/observe-local-processed-retained-clocked-inputs!
   #'temporal/replay-clocked temporal/replay-clocked
   #'temporal/visible-at temporal/visible-at
   #'refinement/check-step! refinement/check-step!
   #'poststate/project-visible! poststate/project-visible!
   #'invariant/check-projected-invariants! invariant/check-projected-invariants!
   #'outcome/derive-cases! outcome/derive-cases!
   #'provider-contract/derive! provider-contract/derive!
   #'induction/recheck-mapped-induction! induction/recheck-mapped-induction!
   #'xt/q xt/q
   #'basis/<-time-basis-str basis/<-time-basis-str})
(def ^:private base
  {:profile profile :authority :none :certificate :not-issued
   :provider-refinement :not-established :universal-refinement :not-established
   :writer-coverage :not-established :proof-discharge :not-performed
   :physical-preparation-provenance :not-established :aborted-receipt-identity :not-established})

(defn- require! [condition reason]
  (when-not condition (throw (ex-info "Unqualified physical envelope recovery" {:reason reason}))))

(defn- boundaries! []
  (require! (and (every? (fn [[v f]] (identical? @v f)) boundaries)
                 (worker/boundaries-current?))
            :physical-envelope-boundary-replaced))

(defn- rows! [rows]
  (require! (and (sequential? rows) (<= (count rows) 65536)
                 (every? #(and (map? %) (some? (:xt/id %))) rows)
                 (= (count rows) (count (set (map :xt/id rows)))))
            :invalid-physical-envelope-rows)
  (into {} (map (juxt :xt/id identity)) rows))

(defn- token! [rows]
  (let [token (when (and (sequential? rows) (= 1 (count rows))
                         (= #{:snapshot-token} (set (keys (first rows)))))
                (:snapshot-token (first rows)))]
    (require! (and (string? token) (seq token)) :invalid-physical-envelope-token)
    token))

(defn- prepared! [step tables]
  (require! (= (disj tables :gesso_commands) (set (keys (:docs step))))
            :physical-envelope-preparation-scope)
  (assoc (into {} (map (fn [[k rows]] [k (rows! rows)])) (:docs step))
         :gesso_commands (rows! (:journal step))))

(defn- read-point! [node opts replay tables system valid]
  (let [expected (temporal/visible-at replay system valid)
        physical (into {} (map (fn [table]
                                 [table (rows! (xt/q node [(str "SELECT * FROM \"public\".\"" (name table)
                                                                  "\" FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? LIMIT 65537")
                                                             valid system] opts))])) tables)]
    (require! (map? expected) :unsupported-physical-envelope-replay)
    (require! (= physical (into {} (map (fn [t] [t (get expected t {})])) tables))
              :physical-envelope-readback-mismatch)
    physical))

(defn- checked-row-effects!
  "Compare complete images at each selected transaction's own valid instant.
   Only the already matched, closed default-valid-time puts may change rows.
   The abort is checked against its actual predecessor, not its preparation."
  [tables priors selected images]
  (require! (and (= 3 (count priors) (count selected) (count images))
                 (every? #(and (= tables (set (keys (:pre %))))
                               (= tables (set (keys (:post %))))) images))
            :physical-envelope-complete-image-scope-mismatch)
  (mapv (fn [prior tx {:keys [pre post]} committed?]
          (let [writes (vec (mapcat (fn [[op table & docs :as put]]
                                      (when (= :put-docs op)
                                        (require! (and (vector? put) (contains? tables table)
                                                       (seq docs)
                                                       (every? #(and (map? %) (some? (:xt/id %))) docs))
                                                  :physical-envelope-complete-put-scope-mismatch)
                                        (map (fn [doc] [[table (:xt/id doc)] doc]) docs))) (:ops tx)))
                _ (require! (= (count writes) (count (set (map first writes))))
                            :physical-envelope-duplicate-complete-put-target)
                expected (if committed?
                           (reduce (fn [image [address row]] (assoc-in image address row)) pre writes)
                           pre)]
            (require! (= expected post) (if committed? :physical-envelope-complete-commit-effect-mismatch
                                                      :physical-envelope-complete-abort-effect-mismatch))
            {:tx-id (:tx-id tx) :predecessor-tx-id (:tx-id prior)
             :prestate {:system-time (:system-time prior) :valid-time (:system-time tx)}
             :poststate {:system-time (:system-time tx) :valid-time (:system-time tx)}
             :committed? committed?
             :effect (if committed? :matched-exact-declared-row-replacements :matched-complete-row-stutter)
             :changed-tables (into #{} (filter #(not= (get pre %) (get post %))) tables)}))
        priors selected images [true false true]))

(defn- checked-projections! [source local steps selected images]
  (let [catalog (get-in source [:inductive-source :catalog])
        coordinates (:target-map source)
        by-id (into {} (map (juxt :id :construction)) (:operations catalog))
        invariant-ids (set (keys (:invariants catalog)))
        reports (mapv
                 (fn [{:keys [docs journal spec original targets expectation]} instance tx {:keys [pre post]} commitment]
                   (let [id (:alternative spec)
                         suffix (filterv #(and (vector? %) (= :put-docs (first %))
                                               (contains? pre (second %))) (:ops tx))
                         r (refinement/check-step! original coordinates docs journal spec suffix commitment pre post)
                         relation (if (= :committed commitment) :committed-abstract-transition :aborted-stutter)]
                     (require! (and (= original (by-id id)) (= coordinates targets) (= expectation tx)
                                    (= id (get-in instance [:identity :alternative-id]) (:alternative-id r))
                                    (= :conditional-source-envelope-instance (:status instance))
                                    (= refinement/profile (:profile r))
                                    (= :conditional-step-correspondence (:status r))
                                    (= commitment (:commitment r)) (= relation (:relation r))
                                    (= (:before r) (poststate/project-visible! coordinates pre spec))
                                    (= (:after r) (poststate/project-visible! coordinates post spec)))
                               :physical-envelope-abstract-relation-mismatch)
                     (require! (= invariant-ids (invariant/check-projected-invariants! catalog (:before r))
                                  (invariant/check-projected-invariants! catalog (:after r)))
                               :physical-envelope-invariant-mismatch)
                     (assoc (select-keys r [:relation :checked-row-effect :before :after :conditions])
                            :tx-id (:tx-id tx) :identity (:identity instance))))
                 steps (:instances local) selected images [:committed :aborted :committed])
        refusal (peek images)]
    (require! (and (= 3 (count reports)) (seq invariant-ids)
                   (= (mapv :after (butlast reports)) (mapv :before (rest reports)))
                   (= (:before (second reports)) (:after (second reports)))
                   (= (dissoc (:pre refusal) :gesso_commands) (dissoc (:post refusal) :gesso_commands))
                   (not= (get-in refusal [:pre :gesso_commands]) (get-in refusal [:post :gesso_commands])))
              :physical-envelope-abstract-continuity-mismatch)
    {:steps (mapv #(dissoc % :before :after :conditions) reports)
     :invariant-ids invariant-ids
     :conditions (into #{} (mapcat :conditions) reports)}))

(defn- general-correspondence! [admission source declarations local projected]
  (let [identity (:induction-identity local)
        fp (:catalog-fingerprint identity)
        cases (:cases (outcome/derive-cases! source declarations))
        abstract (induction/recheck-mapped-induction! admission)
        contract (provider-contract/derive! admission source declarations fp cases provider-contract/reviewed-provider)
        inventory (:original-inventory contract)
        binding (:original-binding inventory)
        general (:argument binding)
        conditions (:remaining-conditions binding)
        writer-links (get-in inventory [:groups :writer-mediation :conditions])
        provider-links (:condition-links contract)
        linked (set/union writer-links (set (keys provider-links)))
        alternatives (get-in general [:schemas ::admitted/committed :alternatives])
        steps (:steps projected)]
    (require! (and (= identity (:identity abstract))
                   (= (:fingerprint abstract) (:abstract-report-fingerprint binding))
                   (= :source-bound-conditional-abstract-safety (:verdict abstract))
                   (= :source-bound-conditional-induction (get-in abstract [:classification :checked-abstract :status]))
                   (= (:invariant-ids projected) (:declared-invariant-ids abstract))
                   (= :open-provider-contract (:status contract))
                   (= :complete-open-condition-review (:status inventory))
                   (= :conditional-original-clm-r2-binding (:status binding))
                   (= :conditional-general-admitted-step-derivation (:status general))
                   (= fp (:catalog-fingerprint inventory) (:catalog-fingerprint binding) (:catalog-fingerprint general))
                   (= (:induction-fingerprint identity) (:induction-fingerprint inventory) (:induction-fingerprint binding))
                   (= :all-original-obligations-remain-open (get-in abstract [:classification :original-obligations :status]))
                   (= (:original-open-obligation-ids-by-operation binding) (get-in abstract [:classification :original-obligations :by-operation]))
                   (= :not-performed (:assumption-discharge abstract) (:proof-discharge contract) (:proof-discharge inventory)
                      (:proof-discharge binding) (:proof-discharge general) (:premise-acceptance contract) (:premise-acceptance binding))
                   (= :not-established (:universal-refinement general) (:writer-coverage general) (:temporal-coverage general))
                   (= :assumed-not-derived (get-in general [:case-split :coverage]))
                   (= :related-not-entailing (:condition-link-semantics contract))
                   (set? conditions) (= conditions (:remaining-conditions inventory) (:remaining-conditions contract) (:remaining-conditions general))
                   (set/subset? linked conditions)
                   (empty? (set/intersection writer-links (set (keys provider-links))))
                   (= 3 (count steps))
                   (= [:committed-abstract-transition :aborted-stutter :committed-abstract-transition] (mapv :relation steps))
                   (every? (fn [{:keys [identity]}]
                             (= identity (get-in alternatives [(:alternative-id identity) :identity]))) steps)
                   (= :derived-by-equality-substitution (get-in general [:schemas ::admitted/aborted :argument :status])))
              :physical-envelope-general-argument-mismatch)
    {:status :conditional-selected-general-argument-binding
     :abstract-report-fingerprint (:fingerprint abstract)
     :original-open-obligations (:original-open-obligation-ids-by-operation binding)
     :abstract-open-assumptions (:abstract-open-assumptions binding)
     :abstract-invariant-induction (select-keys (:classification abstract) [:checked-abstract :open-abstract])
     :general-conditions conditions
     :condition-groups (:groups inventory)
     :related-writer-isolation-conditions writer-links
     :related-provider-conditions provider-links
     :other-general-conditions (set/difference conditions linked)
     :condition-link-semantics :related-not-entailing
     :configured-trust-adoption :not-observed
     :premise-acceptance :not-performed
     :proof-discharge :not-performed
     :universal-refinement :not-established}))

(defn- checked-maintenance! [node opts replay mapped-tables inputs positions retained worker-scope sample steps]
  (when worker-scope
    (let [{:keys [system retained-acquisition worker-capture]} worker-scope
          gap (subvec inputs (inc (first positions)) (second positions))
          selected (:intervening-maintenance retained)
          result (worker/compare-issued-selection! system retained-acquisition
                                                    (:source-id (first steps)) selected worker-capture)]
      (require! (and (identical? node (:xtdb/connectable system))
                     (= sample (acquisition/read-acquisition! node retained-acquisition))
                     (seq gap) (= (mapv :tx-id gap) (mapv :tx-id selected))
                     (= worker/profile (:profile result)) (= :matched (:status result))
                     (= :matched-local-issued-host-capture (:worker-observation-provenance result))
                     (= :matched-issued-worker-retained-transactions (:maintenance-correspondence result))
                     (= (:payload-fingerprint sample) (:retained-payload-fingerprint result))
                     (= selected (mapv #(select-keys % [:tx-id :intent-id :maintenance]) (:selected-maintenance result))))
                :physical-envelope-worker-selection-mismatch)
      (let [scope (conj mapped-tables :gesso_live_outbox)
            reports (mapv (fn [prior tx observed]
                            (let [valid (:system-time tx)
                                  pre (read-point! node opts replay scope (:system-time prior) valid)
                                  post (read-point! node opts replay scope valid valid)
                                  intent (:intent-id observed)
                                  old (get pre :gesso_live_outbox)
                                  new (get post :gesso_live_outbox)
                                  ledger (xt/q node ["SELECT _id, committed, system_time FROM xt.txs WHERE _id = ?" (:tx-id tx)] opts)
                                  row (first ledger)]
                              (require! (and (= 1 (count ledger)) (= (:tx-id tx) (:xt/id row) (:tx-id observed))
                                             (true? (:committed row)) (true? (:committed? observed))
                                             (instance? ZonedDateTime (:system-time row))
                                             (= valid (.toInstant ^ZonedDateTime (:system-time row)) (:system-time observed))
                                             (= (dissoc pre :gesso_live_outbox) (dissoc post :gesso_live_outbox))
                                             (contains? old intent) (contains? new intent)
                                             (= (dissoc old intent) (dissoc new intent))
                                             (not= (get old intent) (get new intent)))
                                        :physical-envelope-worker-effect-mismatch)
                              (assoc (select-keys observed [:tx-id :intent-id :maintenance])
                                     :effect :matched-mapped-stutter-and-single-outbox-replacement)))
                          (subvec inputs (first positions) (dec (second positions))) gap (:selected-maintenance result))]
        {:worker-observation-provenance (:worker-observation-provenance result)
         :retained-payload-fingerprint (:retained-payload-fingerprint result)
         :steps reports}))))

(defn- compare-recovery*
  "Selected local three-attempt recovery only. Match issued envelopes and
   retained history, then pin historical reads of all declared tables, including mapped documents and journal.
   Match stale preparation to an earlier image without claiming acquisition
   provenance. No receipt for the throw, proof discharge or cross-restart authority."
  [node tables admission source declarations steps handle worker-scope]
  (try
    (boundaries!)
    (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
          clocked (:clocked-replay-inputs sample)
          inputs (mapv :transaction clocked)
          ids (mapv #(get-in % [:expectation :tx-id]) steps)
          positions (mapv (fn [id] (first (keep-indexed #(when (= id (:tx-id %2)) %1) inputs))) ids)
          mapped-tables (conj (into #{} (keep (fn [[kind table]]
                                                (when (#{:document :nullable-document} kind) table)))
                                          (vals (:target-map source))) :gesso_commands)]
      (require! (and (= :observed (:status sample)) (vector? clocked)
                     (= coverage/processed-retained-clocked-inputs-profile
                        (:processed-retained-clocked-inputs-profile sample))
                     (= (:transaction-ids sample) (mapv :tx-id inputs))
                     (= 3 (count positions)) (every? pos-int? positions)
                     (if worker-scope
                       (and (< (inc (first positions)) (second positions))
                            (= (inc (second positions)) (peek positions))
                            (contains? tables :gesso_live_outbox)
                            (not (contains? mapped-tables :gesso_live_outbox))
                            (= sample (acquisition/read-acquisition! node (:retained-acquisition worker-scope))))
                       (= positions (vec (range (first positions) (+ 3 (first positions))))))
                     (= (mapv :expectation steps) (mapv #(nth inputs %) positions))
                     (set? tables) (every? tables mapped-tables)
                     (every? #(and (simple-keyword? %) (re-matches #"[a-z][a-z0-9_]*" (name %))) tables))
                :unqualified-physical-envelope-history)
      (let [local (issued/compare-recovery! node admission source declarations steps handle)
            retained ((if worker-scope recovery/compare-worker-interleaved! recovery/compare-selected!)
                      node tables admission source declarations steps handle)
            replay (temporal/replay-clocked clocked)
            selected (mapv #(nth inputs %) positions)
            priors (mapv #(nth inputs (dec %)) positions)
            token (token! (xt/q node "SHOW SNAPSHOT_TOKEN"))
            decoded (basis/<-time-basis-str token)
            times (get decoded "xtdb")
            point (first times)
            opts {:snapshot-token token :current-time (Instant/now)}]
        (require! (and (= :conditional-issued-source-envelope-recovery (:status local))
                       (= :matched (:status retained))
                       (= :matched-local-observed-retained-steps (:submission-recovery-linkage retained))
                       (= ids (:selected-tx-ids retained))
                       (= [:committed :aborted :committed] (:selected-commitments retained))
                       (= :predicted (:status replay))
                       (every? #(= :execute (get-in replay [:history % :clock-decision])) positions)
                       (= #{"xtdb"} (set (keys decoded))) (= 1 (count times))
                       (instance? Instant point) (every? #(instance? Instant (:system-time %)) inputs)
                       (not (.isBefore ^Instant point ^Instant (:system-time (peek inputs)))))
                  :unqualified-physical-envelope-composition)
        (require! (= token (token! (xt/q node "SHOW SNAPSHOT_TOKEN" opts))) :physical-envelope-token-mismatch)
        (let [ledger (mapv (fn [tx expected]
                             (let [rows (xt/q node ["SELECT _id, committed, system_time FROM xt.txs WHERE _id = ?" (:tx-id tx)] opts)
                                   row (first rows)]
                               (require! (and (= 1 (count rows)) (= #{:xt/id :committed :system-time} (set (keys row)))
                                              (= (:tx-id tx) (:xt/id row)) (= expected (:committed row))
                                              (instance? ZonedDateTime (:system-time row))
                                              (= (:system-time tx) (.toInstant ^ZonedDateTime (:system-time row))))
                                         :physical-envelope-ledger-mismatch)
                               {:tx-id (:tx-id tx) :system-time (:system-time tx) :committed? expected}))
                           selected [true false true])
              complete-images (mapv (fn [prior tx]
                                      (let [system (:system-time prior) valid (:system-time tx)]
                                        {:pre (read-point! node opts replay tables system valid)
                                         :post (read-point! node opts replay tables valid valid)})) priors selected)
              complete-effects (checked-row-effects! tables priors selected complete-images)
              images (mapv (fn [{:keys [pre post]}]
                             {:pre (select-keys pre mapped-tables) :post (select-keys post mapped-tables)})
                           complete-images)
              [winner abort refusal] images
              preparations (mapv #(prepared! % mapped-tables) steps)]
          (require! (= preparations [(:pre winner) (:pre winner) (:pre refusal)])
                    :physical-envelope-preparation-image-mismatch)
          (require! (and (= (:post winner) (:pre abort)) (= (:pre abort) (:post abort))
                         (= (:post abort) (:pre refusal)) (not= (:pre winner) (:pre abort)))
                    :physical-envelope-recovery-continuity-mismatch)
          (let [maintenance (checked-maintenance! node opts replay mapped-tables inputs positions retained worker-scope sample steps)
                projected (checked-projections! source local steps selected images)
                general (general-correspondence! admission source declarations local projected)]
            (require! (= token (token! (xt/q node "SHOW SNAPSHOT_TOKEN" opts))) :physical-envelope-token-mismatch)
          (require! (= sample (coverage/observe-local-processed-retained-clocked-inputs! node))
                    :physical-envelope-history-changed)
          (boundaries!)
          (assoc base :status :conditional-physical-source-envelope-recovery
                 :induction-identity (:induction-identity local) :selected-tx-ids ids :ledger ledger
                 :snapshot-system-time point :token-echo :matched-before-and-after
                 :physical-rows :matched-independent-retained-replay
                 :selected-row-effects {:scope :declared-tables-at-selected-transaction-coordinates
                                        :tables tables :steps complete-effects}
                 :preparation-images [:matched-predecessor :matched-earlier-selected-image :matched-predecessor]
                 :aborted-prestate :distinct-from-stale-preparation
                 :aborted-effect :matched-physical-stutter
                 :abstract-steps (:steps projected)
                 :invariant-ids (:invariant-ids projected)
                 :invariant-correspondence :checked-both-evaluators-at-selected-endpoints
                 :projection-correspondence :matched-both-coordinate-decoders
                 :refusal-effect :matched-journal-only-mapped-effect
                 :general-argument general
                 :maintenance-correspondence (or maintenance :not-applicable)
                 :remaining-conditions (into (set/union (:remaining-conditions local) (:conditions projected) (:general-conditions general)
                                                        (when worker-scope #{:faithful-worker-and-dispatch-origin
                                                                             :faithful-worker-provider-envelope}))
                                             #{:faithful-pinned-provider-readbacks
                                               :faithful-retained-source-log-decoding-and-retention
                                               :faithful-provider-ledger-identity-and-outcome
                                               :faithful-original-preparation-acquisition
                                               :faithful-selected-aborted-attempt-attribution
                                               :faithful-original-invariant-expression-semantics}))))))
    (catch InterruptedException e (.interrupt (Thread/currentThread)) (throw e))
    (catch clojure.lang.ExceptionInfo e
      (assoc base :status :not-established :reason (or (:reason (ex-data e)) :unqualified-physical-envelope)))
    (catch Exception _ (assoc base :status :not-established :reason :physical-envelope-readback-failed))))


(defn compare-recovery!
  "Compare the original adjacent three-attempt window."
  [node tables admission source declarations steps handle]
  (compare-recovery* node tables admission source declarations steps handle nil))

(defn compare-worker-interleaved!
  "Compare a selected gap of issued worker maintenance between the winning
   and aborted commands. Require the exact host capture and retained sample;
   the recovered refusal must still immediately follow the abort. Not worker
   authentication, historical mediation or general temporal coverage."
  [system tables admission source declarations steps handle retained-acquisition worker-capture]
  (compare-recovery* (:xtdb/connectable system) tables admission source declarations steps handle
                     {:system system :retained-acquisition retained-acquisition :worker-capture worker-capture}))
