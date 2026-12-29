(ns gesso.assurance.example.physical-single-node-proving
  "v2348: A runnable, generic SINGLE-NODE reservation application built with
   Gesso's model transaction boundary and a real embedded XTDB2 node.

   The existing single-node-proving catalog owns abstract business intent:
   :slot/reserve and :slot/release preserve status/claim-count invariants and
   frame the audit tag. This module supplies a deliberately small physical
   realization, a Biff-compatible context, resource management, and actual
   guarded XTDB writes. It does not issue certified executors or HTTP routes:
   those belong to subsequent host/application assembly work.

   IMPORTANT: These example callbacks are NOT certified operations. The
   abstract-to-physical mapping, authorization, installed writer closure,
   execution observation, and full physical refinement remain unproved.
   The seeded document is an application initializer and therefore a writer
   path that future completeness checks must account for. No hidden route,
   deployment identity, principal, or certificate is asserted here."
  (:require [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.rule-eval :as rule-eval]
            [gesso.assurance.reference-writer-code :as writer-code]
            [gesso.assurance.proof.typed-presence-semantics :as typed]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.maintenance-policy :as maintenance]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.schema :as schema]
            [gesso.live.outbox.writer-policy :as writer-policy]
            [gesso.model.command :as command]
            [gesso.model.tx :as tx]
            [xtdb.api :as xt]
            [xtdb.basis :as basis]
            [xtdb.node :as xtn])
  (:import [java.nio.file Path]
           [java.time ZonedDateTime]))

(def table :gesso_v1494_reservation_slots)
(def operation-ids #{:slot/reserve :slot/release})
(def outbox-source-id "gesso/proving-reservation")
(def version-keys
  {:revision-key :revision
   :created-at-key :created-at
   :updated-at-key :updated-at})

(def ^:private open-obligations
  #{:physical-value-mapping-not-independently-certified
    :model-transition-to-issued-executor-binding
    :prewrite-guard-observation-not-authenticated-by-xtdb
    :installed-biff-handler-and-route-provenance
    :authorization-and-principal-provenance
    :complete-writer-coverage-including-bootstrap
    :xtdb-internal-prestate-and-unmodeled-fields
    :physical-transaction-outcome-and-poststate-provenance
    :browser-projection-and-settlement-correspondence
    :universal-refinement})

(defn- reject! [reason]
  (throw (ex-info "Invalid physical single-node proving application."
                  {:physical-single-node-proving/rejection true
                   :reason reason})))

(defn- require-slot-id! [slot-id]
  (when-not (and (string? slot-id) (<= 1 (count slot-id) 128)
                 (re-matches #"[A-Za-z0-9_-]+" slot-id))
    (reject! :unsupported-slot-id))
  slot-id)

(defn initial-document
  "A real XTDB document. Version metadata is separate from the three typed
   business fields. Persisted strings are translated to abstract enum values
   only by the unproved physical mapper below."
  [slot-id]
  {:xt/id (require-slot-id! slot-id)
   :revision 0
   :created-at "v1494-created"
   :updated-at "v1494-created"
   :status "available"
   :claims 0
   :audit-tag "preserved"})

(defn physical->abstract
  "Example-only physical-to-abstract projection. Reject malformed states,
   do not silently interpret an unexpected database value as valid business
   state. Correctness of this translation is not independently proved."
  [row]
  (when-not (map? row)
    (reject! :missing-physical-slot))
  (let [status (case (:status row)
                 "available" :available
                 "reserved" :reserved
                 (reject! :unexpected-physical-status))
        claims (:claims row)
        tag (:audit-tag row)]
    (when-not (and (string? tag)
                   (re-matches #"[A-Za-z][A-Za-z0-9_-]{0,31}" tag)
                   (integer? claims)
                   (<= 0 claims 1)
                   (or (and (= status :available) (zero? claims))
                       (and (= status :reserved) (= claims 1)))
                   (<= (count tag) 32))
      (reject! :invalid-physical-slot))
    {:slot/status status
     :slot/active-claims claims
     :slot/audit-tag (keyword tag)}))

(defn- read-document! [node slot-id]
  (let [rows (xtdb/q node ["SELECT * FROM gesso_v1494_reservation_slots WHERE _id = ?"
                         slot-id])]
    (when-not (= 1 (count rows))
      (reject! :missing-or-duplicate-slot))
    (first rows)))

(defn- checked-current! [node slot-id]
  (let [row (read-document! node slot-id)]
    (physical->abstract row)
    (when-not (and (= slot-id (:xt/id row))
                   (integer? (:revision row))
                   (<= 0 (:revision row))
                   (string? (:created-at row))
                   (string? (:updated-at row)))
      (reject! :invalid-physical-version))
    row))

(defn- transition-plan
  "Use the real Gesso update-command and atomic prewrite assertions. The
   application-owned guard enforces status and claim count at XTDB's write
   transaction boundary; the Gesso version precondition rejects stale reads."
  [before op]
  (let [[from to from-claims to-claims]
        (case op
          :slot/reserve ["available" "reserved" 0 1]
          :slot/release ["reserved" "available" 1 0]
          (reject! :unknown-operation))]
    (when-not (and (= from (:status before))
                   (= from-claims (:claims before)))
      (reject! :operation-precondition-not-met))
    (let [after (-> before
                    (assoc :status to :claims to-claims
                           :updated-at (str "v1494-revision-" (inc (:revision before))))
                    (update :revision inc))]
      {:commands [(command/update-command table op before after version-keys)]
       :assertions [(tx/assert-one table
                                    [:and [:= :xt/id (:xt/id before)]
                                     [:= :status from]
                                     [:= :claims from-claims]
                                     [:= :audit-tag (:audit-tag before)]])]
       :emit false})))

;; =============================================================================
;; v1509: source-derived abstract guard -> actual prepared XTDB ASSERT checks
;; =============================================================================

(def ^:private original-catalog pilot/reservation-catalog)
(def ^:private original-prepare tx/prepare)
(def ^:private original-typed-evaluate typed/evaluate-expression!)
(def ^:private guard-report-type
  :gesso.assurance.example.physical-single-node-proving/guard-plan-correspondence)

(defn- require-observed-invariants!
  "Evaluate the original named invariants on the selected projected states.
   The checked plan and atomic assertions bind the proposed write, not an
   authenticated observation of XTDB's internal prestate or arbitrary writers."
  [catalog types before after]
  (doseq [[phase state] [[:before before] [:prepared-after after]]
          [id declaration] (sort-by key (:invariants catalog))]
    (let [reader-types (select-keys types (:readers declaration))
          bindings (select-keys state (:readers declaration))
          result (rule-eval/require-original-result!
                  declaration reader-types bindings
                  (rule-eval/evaluate-rule! declaration reader-types bindings))]
      (when-not (true? (:value result))
        (throw (ex-info "Original Reservation invariant failed before submission."
                        {:physical-single-node-proving/rejection true
                         :reason :source-invariant-not-satisfied
                         :invariant id :phase phase}))))))

(defn- checked-guard-plan!
  "Check a concrete plan BEFORE submission. The source-derived typed guard,
   assignments and frame must agree with the actual lowered SQL ASSERTs and
   :put-docs operation. This restricted fixture pins the SQL/parameter shape
   rather than trusting an assertion count, command ID or predicate callback.
   This does NOT attest the later XTDB transaction or its internal prestate."
  [catalog ctx before op plan]
  (when-not (and (identical? original-catalog
                             (var-get #'pilot/reservation-catalog))
                 (identical? original-prepare (var-get #'tx/prepare))
                 (identical? original-typed-evaluate
                             (var-get #'typed/evaluate-expression!))
                 (= catalog (original-catalog))
                 (= operation-ids (:declared-operation-ids catalog))
                 (= operation-ids (set (map :id (:operations catalog))))
                 (= 2 (count (:operations catalog))))
    (reject! :unbound-or-substituted-guard-source))
  (original-rules/require-original-rules! reservation/application-id catalog)
  (let [operation (first (filter #(= op (:id %)) (:operations catalog)))
        construction (:construction operation)
        guard (:guard construction)
        types (:state-types construction)
        abstract (physical->abstract before)
        literal (get-in guard [:expression 2])
        expected-from (when (and (vector? literal)
                                 (= :literal (first literal))
                                 (= 2 (count literal)))
                        (second literal))
        expected-claims (case expected-from
                          :available 0
                          :reserved 1
                          (reject! :unsupported-abstract-guard))
        expected-to (get-in construction [:replacements :slot/status 1])
        expected-to-claims
        (get-in construction [:replacements :slot/active-claims 1])
        checked-expression
        (when (and (= #{:slot/status :slot/active-claims :slot/audit-tag}
                      (set (keys types)))
                   (= #{:slot/status} (:readers guard))
                   (= [:= [:read :slot/status] [:literal expected-from]]
                      (:expression guard))
                   (= #{:slot/status :slot/active-claims} (:writes construction))
                   (= #{:slot/audit-tag} (:frame construction))
                   (= op (get-in construction [:subject :id]))
                   (= #{:slot/status :slot/active-claims}
                      (set (keys (:replacements construction))))
                   (= [:literal expected-to]
                      (get-in construction [:replacements :slot/status]))
                   (= [:literal expected-to-claims]
                      (get-in construction [:replacements :slot/active-claims]))
                   (= #{:available :reserved}
                      (get-in types [:slot/status :values])))
          (let [expression (:expression guard)
                reader-types (select-keys types (:readers guard))
                bindings (select-keys abstract (:readers guard))]
            (try
              (typed/require-original-result!
               expression reader-types bindings
               (original-typed-evaluate expression reader-types bindings))
              (catch clojure.lang.ExceptionInfo e
                (if (= :expression-result-mismatch (:reason (ex-data e)))
                  (reject! :invalid-typed-guard-evaluation)
                  (throw e))))))
        expected-target (case expected-to
                          :available ["available" 0]
                          :reserved ["reserved" 1]
                          (reject! :unsupported-abstract-assignment))
        expected-row (-> before
                         (assoc :status (first expected-target)
                                :claims (second expected-target)
                                :updated-at (str "v1494-revision-"
                                                 (inc (:revision before))))
                         (update :revision inc))
        required-guard (tx/assert-one
                        table
                        [:and [:= :xt/id (:xt/id before)]
                         [:= :status (name expected-from)]
                         [:= :claims expected-claims]
                         [:= :audit-tag (:audit-tag before)]])
        prepared (original-prepare ctx plan)
        tx-ops (:tx-ops prepared)
        expected-guard-sql
        ["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE (_id = ?) AND (status = ?) AND (claims = ?) AND (audit_tag = ?))"
         1 (:xt/id before) (name expected-from)
         expected-claims (:audit-tag before)]
        expected-cas-sql
        ["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE (_id = ?) AND (revision = ?) AND (updated_at = ?))"
         1 (:xt/id before) (:revision before) (:updated-at before)]]
    (when-not (and (map? checked-expression)
                   (true? (:value checked-expression))
                   (= :not-proved (:proof-status checked-expression))
                   (= :not-admitted (:admission checked-expression))
                   (= expected-from (:slot/status abstract))
                   (= expected-claims (:slot/active-claims abstract))
                   (= (name expected-to) (:status expected-row))
                   (= expected-to-claims (:claims expected-row))
                   (= (:slot/audit-tag abstract)
                      (:slot/audit-tag (physical->abstract expected-row)))
                   (= #{:commands :assertions :emit} (set (keys plan)))
                   (= false (:emit plan))
                   (= [required-guard] (:assertions plan))
                   (= 1 (count (:commands plan)))
                   (= [table (:xt/id before)]
                      (tx/command-target (first (:commands plan))))
                   (= before (command/before (first (:commands plan))))
                   (= expected-row (command/after (first (:commands plan))))
                   (= op (get-in (first (:commands plan)) [:model/operation]))
                   (= 3 (count tx-ops))
                   (= expected-guard-sql (nth tx-ops 0))
                   (= expected-cas-sql (nth tx-ops 1))
                   (= [:put-docs table expected-row] (nth tx-ops 2)))
      (reject! :source-guard-and-concrete-plan-diverge))
    (require-observed-invariants! catalog types abstract
                                  (physical->abstract (nth (nth tx-ops 2) 2)))
    ;; No raw SQL, physical row, document IDs, or callbacks in diagnostics.
    {:type guard-report-type
     :version 1
     :operation-id op
     :catalog-id (:id catalog)
     :source-guard-and-prepared-assertions-agree? true
     :observed-invariants {:before (set (keys (:invariants catalog)))
                           :prepared-after (set (keys (:invariants catalog)))}
     :prewrite-assertion-count 2
     :observed-plan-write-count 1
     :checking :original-typed-guard-and-actual-lowered-gesso-plan
     :executed-plan-binding :not-established
     :xtdb-internal-prestate :not-authenticated
     :principal-authenticity :not-established
     :complete-writer-coverage :not-established
     :physical-refinement :not-established
     :proof-status :not-proved
     :certificate :not-issued
     :admission :not-admitted
     :authority :none}))

(defn- application-report [slot-id]
  {:type :gesso.assurance.example.physical-single-node-proving/real-xtdb-pilot
   :version 1
   :scope :one-embedded-xtdb-node-and-unissued-gesso-model-operations
   :catalog-id (:id (pilot/reservation-catalog))
   :operation-ids operation-ids
   :slot-id slot-id
   :physical-table table
   :declared-example-writer-paths #{:initializer/bootstrap :operation/reserve :operation/release}
   :observed-writer-completeness :not-established
   :installed-executor-binding :not-established
   :physical-refinement :not-established
   :open-obligations open-obligations
   :certificate :not-issued
   :admission :not-admitted
   :authority :none})

(defn- storage-config! [selection]
  ;; A trusted fixture host chooses an existing local directory. The request
  ;; cannot select the database, and create/reopen cannot silently substitute
  ;; an in-memory node or truncate an existing local database.
  (if (= :ephemeral selection)
    {}
    (let [{:keys [mode root]} selection]
      (when-not (and (map? selection) (= #{:mode :root} (set (keys selection)))
                     (#{:create :reopen} mode) (instance? Path root)
                     (.isAbsolute ^Path root) (.isDirectory (.toFile ^Path root)))
        (reject! :invalid-local-storage-selection))
      (let [log (.toFile (.resolve ^Path root "log"))
            storage (.toFile (.resolve ^Path root "storage"))]
        (case mode
          :create (when (or (.exists log) (.exists storage))
                    (reject! :local-storage-already-exists))
          :reopen (when-not (and (.isDirectory log) (.isDirectory storage))
                    (reject! :local-storage-missing)))
        {:log [:local {:path (str log)}]
         :storage [:local {:path (str storage)}]}))))

(defn- await-reopened-log! [node]
  ;; A newly opened DataSource has no remembered transaction await-token.
  ;; Capture the physical log frontier before any application writer starts,
  ;; then wait using XTDB's pinned 2.2 basis encoder and query option. Do not
  ;; mistake a not-yet-indexed row for absent data or silently seed again.
  (let [submitted (:latest-submitted-msg-ids (xt/status node))]
    (when-not (and (map? submitted) (seq submitted)
                   (every? (fn [[db ids]]
                             (and (string? db) (vector? ids) (seq ids)
                                  (every? integer? ids)))
                           submitted))
      (reject! :invalid-reopened-log-frontier))
    (xt/q node ["SELECT 1 AS ready"]
          {:await-token (basis/->tx-basis-str submitted)})))

;; A non-inheritable, synchronous scope for the selected adapter policy.
;; This is not a sandbox against trusted JVM code or raw provider writers.
(def ^:private ^ThreadLocal submission-scope (ThreadLocal.))
(def ^:private original-outbox-prepare outbox/prepare!)
(def ^:private original-initial-document initial-document)
(def ^:private selected-policies (java.util.WeakHashMap.))
(def ^:private original-code-observe writer-code/observe!)
(def ^:private original-code-current writer-code/require-current!)

(defn- require-code-boundaries! []
  (when-not (and (identical? original-code-observe writer-code/observe!)
                 (identical? original-code-current writer-code/require-current!))
    (reject! :reservation-writer-code-observer-replaced)))

(defn- selected-registration [node slot-id token managed?]
  (when (and node token (= :open (:phase (xtdb/owned-submission-policy-state node token))))
    (locking selected-policies
      (some (fn [[policy selection]]
              (when (and (identical? node (:node selection))
                         (= slot-id (:slot-id selection))
                         (= managed? (:managed? selection))
                         (identical? token (xtdb/submission-policy-token node policy)))
                selection))
            selected-policies))))

(defn selected-policy-generation-matches?
  "Observe the exact registered selected policy for this slot. Managed
   selection is distinct from the standalone diagnostic policy. This is
   current local identity evidence, not historical writer correspondence."
  [node slot-id token managed?]
  (boolean (selected-registration node slot-id token managed?)))

(defn selected-policy-generation-ref
  "A descriptive identity for the exact current selected registration, not authority."
  [node slot-id token]
  (:generation-ref (selected-registration node slot-id token true)))

(defn require-selected-policy-code!
  "Reobserve the original selected publication policy's code inputs, not
   loaded bytecode or writer exclusion. No cross-generation adoption."
  [node slot-id token]
  (require-code-boundaries!)
  (let [registration (selected-registration node slot-id token true)
        expected (:in-process-code registration)]
    (when-not expected (reject! :reservation-writer-code-not-selected))
    (original-code-current expected)
    (require-code-boundaries!)
    (when-not (identical? registration (selected-registration node slot-id token true))
      (reject! :reservation-writer-generation-changed))
    expected))

(defn- same-submission-value?
  "Compare the selected prepared footprint without Clojure's numeric or
   sequential representation coercions. Container implementation identity
   is immaterial; selected document keys are keywords. This is a local
   structural check, not provider encoding or malicious JVM exclusion."
  [expected offered]
  (cond
    (vector? expected) (and (vector? offered) (= (count expected) (count offered))
                            (every? true? (map same-submission-value? expected offered)))
    (map? expected) (and (map? offered) (= (set (keys expected)) (set (keys offered)))
                         (every? (fn [[k v]] (same-submission-value? v (get offered k))) expected))
    :else (and (= (class expected) (class offered)) (= expected offered))))

(defn- with-expected-submission! [ctx slot-id ops execute!]
  (when (.get submission-scope)
    (reject! :nested-reservation-submission))
  (let [connectable (xtdb/connectable-from ctx)]
    (.set submission-scope {:connectable connectable
                            :read-node (:biff.xtdb/node ctx)
                            :generation (xtdb/current-submission-policy-token connectable)
                            :slot-id slot-id :ops ops :consumed? (atom false)})
    (try (execute!) (finally (.remove submission-scope)))))

(defn- bootstrap-operations [slot-id]
  [["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE _id = ?)" 0 slot-id]
   [:put-docs table (original-initial-document slot-id)]])

(defn- retained-slot-matches? [slot-id row]
  ;; The selected physical operations alternate Reserve and Release from the
  ;; original seed, increment its revision, and preserve its other fields.
  ;; This necessary current-state check does not prove the retained history
  ;; consists only of those admitted operations.
  (let [seed (original-initial-document slot-id)
        revision (:revision row)]
    (and (integer? revision) (<= 0 revision)
         (integer? (:claims row))
         (= row (if (zero? revision)
                  seed
                  (let [reserved? (odd? revision)]
                    (assoc seed :revision revision
                           :status (if reserved? "reserved" "available")
                           :claims (if reserved? 1 0)
                           :updated-at (str "v1494-revision-" revision))))))))

(defn- require-retained-bootstrap! [node slot-id descriptor]
  ;; Acquisition of a dedicated selected store precedes policy registration
  ;; and manifest establishment. Await the retained log, including pending
  ;; work. Never infer a fresh seed from absence at a stale current snapshot.
  (let [opts (frontier/query-options! node)
        q #(xtdb/q node % opts)
        history (q "SELECT DISTINCT _id, _system_from, revision FROM gesso_v1494_reservation_slots FOR VALID_TIME ALL FOR SYSTEM_TIME ALL")
        current (q "SELECT * FROM gesso_v1494_reservation_slots")]
    (if (empty? history)
      (when-not (and (empty? current)
                     (empty? (q ["SELECT _id FROM gesso_live_outbox WHERE gesso$live$outbox$source_id = ?" outbox-source-id])))
        (reject! :reservation-retained-root-mismatch))
      (let [versions (sort-by :xt/system-from history)
            stamp (:xt/system-from (first versions))]
        (when-not (and (= #{slot-id} (set (map :xt/id history)))
                       (= 1 (count current))
                       (retained-slot-matches? slot-id (first current))
                       ;; The seed is revision zero. Each selected Reserve or
                       ;; Release adds one slot version. Checking only the last
                       ;; revision misses a rollback followed by a jump.
                       (= (count history) (count (set (map :xt/system-from versions))))
                       (= (range (count history)) (map :revision versions))
                       (= (dec (count history)) (:revision (first current)))
                       (instance? ZonedDateTime stamp))
          (reject! :reservation-retained-root-mismatch))
        (let [time (.toInstant ^ZonedDateTime stamp)
              ledger (q ["SELECT _id, committed, system_time FROM xt.txs WHERE system_time = ? LIMIT 2" time])
              entry (first ledger)
              id (:xt/id entry)
              seed (q ["SELECT * FROM gesso_v1494_reservation_slots FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?" time time slot-id])
              establishment (manifest/check-retained-establishment! node outbox-source-id descriptor)]
          (when-not (and (= 1 (count ledger)) (integer? id) (true? (:committed entry))
                         (= [(original-initial-document slot-id)] seed))
            (reject! :reservation-retained-root-mismatch))
          (let [checked (xtdb/check-initialization-envelope! node id (bootstrap-operations slot-id))]
            (when-not (and (= :matched (:status checked)) (= id (:tx-id checked))
                           (true? (:committed? checked)) (= 2 (:operation-count checked)))
              (reject! :reservation-retained-root-mismatch)))
          (manifest/require-initialization-root! node outbox-source-id establishment
                                                 {:initialization-tx-id id :system-time time}))))
    (when-not (= opts (frontier/query-options! node))
      (reject! :reservation-retained-root-frontier-changed))))

(defn selected-submission-policy!
  "Build an opt-in exact-footprint predicate for one Reservation slot and
   one physical node. With an original host lineage, also admit its exact
   scheduled lease and acknowledgment calls. The selected source manifest
   may be established with its exact guarded footprint. This is not
   raw-provider exclusion or certification."
  ([node slot-id] (selected-submission-policy! node slot-id nil))
  ([node slot-id infrastructure]
   (require-slot-id! slot-id)
   (when (and infrastructure
              (not (and (= outbox-source-id (:source-id infrastructure))
                        (some? (:managed-lineage infrastructure))
                        (or (nil? (:descriptor infrastructure))
                            (= (reservation/publication-descriptor) (:descriptor infrastructure))))))
     (reject! :unsupported-reservation-host-infrastructure))
   (let [code (when (:descriptor infrastructure)
                (require-code-boundaries!)
                (require-retained-bootstrap! node slot-id (:descriptor infrastructure))
                (original-code-observe))
         policy
         (fn admit? [{:keys [api tx-ops tx-options] :as envelope}]
           (let [token (xtdb/submission-policy-token node admit?)]
             (boolean
              (when (and (= :execute-tx api) (empty? tx-options) (vector? tx-ops)
                         (some? token) (= :open (:phase (xtdb/owned-submission-policy-state node token))))
                (if-let [{:keys [connectable read-node generation ops consumed?] :as scope} (.get submission-scope)]
                  (and (= slot-id (:slot-id scope)) (same-submission-value? ops tx-ops)
                       (xtdb/same-connectable? node connectable)
                       (identical? generation token)
                       (some? read-node) (xtdb/same-connectable? node read-node)
                       (compare-and-set! consumed? false true))
                  (when infrastructure
                    (or (and (vector? (peek tx-ops))
                             (= :gesso_publication_manifests (second (peek tx-ops)))
                             (= :manifest (:kind (maintenance/admit node infrastructure tx-ops)))
                             (= [] (frontier/q-from! node
                                     ["SELECT _id FROM gesso_publication_manifests WHERE _id = ?" outbox-source-id])))
                        (when-let [admission (writer-policy/managed-worker-maintenance-admission node infrastructure tx-ops)]
                          (xtdb/observe-policy-admission! admit? envelope admission)
                          true))))))))]
     (locking selected-policies
       (.put selected-policies policy {:node node :slot-id slot-id :managed? (some? infrastructure)
                                       :generation-ref (str (random-uuid))
                                       :in-process-code code}))
     policy)))

(defn initialize-slot!
  "Seed one slot on the selected provider through the existing model boundary."
  [ctx slot-id]
  (when-not (identical? original-initial-document initial-document)
    (reject! :substituted-bootstrap-document))
  (let [document (original-initial-document slot-id)
        plan {:commands [(command/create table document version-keys)] :emit false}
        expected (bootstrap-operations slot-id)]
    (when-not (and (identical? original-prepare tx/prepare)
                   (= expected (:tx-ops (original-prepare ctx plan))))
      (reject! :bootstrap-plan-diverges))
    (with-expected-submission! ctx slot-id expected #(tx/transact! ctx plan))))

(defn execute-slot!
  "Execute the existing guarded physical plan on the supplied context.
   This is a trusted example writer, not an issued certified executor."
  [ctx slot-id op publication-selection]
  (require-slot-id! slot-id)
  (when-not (contains? operation-ids op)
    (reject! :unknown-operation))
  (when-not (contains? #{:direct :durable-outbox} publication-selection)
    (reject! :invalid-publication-selection))
  (let [before (checked-current! (:biff.xtdb/node ctx) slot-id)
        plan (transition-plan before op)]
    (checked-guard-plan! (pilot/reservation-catalog) ctx before op plan)
    (let [domain (:tx-ops (original-prepare ctx plan))]
      (if (= :durable-outbox publication-selection)
        (let [changes [{:topic :gesso-proving-reservation :id slot-id :change/kind :updated}]
              published-plan (assoc plan :changes changes)
              declaration {:intent-ids [(random-uuid)] :source-id outbox-source-id
                           :operation op :purpose :gesso.live/refresh}]
          (when-not (= domain (:tx-ops (original-prepare ctx published-plan)))
            (reject! :publication-changed-domain-plan))
          (when-not (identical? original-outbox-prepare outbox/prepare!)
            (reject! :substituted-publication-preparation))
          (let [{:keys [guard-ops tx-op]} (original-outbox-prepare declaration changes)
                expected (conj (into guard-ops domain) tx-op)]
            (with-expected-submission! ctx slot-id expected
              #(tx/transact-with-outbox! ctx published-plan declaration))))
        (with-expected-submission! ctx slot-id domain #(tx/transact! ctx plan))))))

(defn with-proving-application!
  "Run `f` with a small real embedded-XTDB application and close its node.

   A seed transaction is submitted via Gesso model.tx; it must not be hidden
   from writer accounting. Returned application has :read! (physical row),
   :abstract! (unproved but checked projection), and :execute! (one Gesso
   model transaction for :slot/reserve or :slot/release). The caller may
   inspect the returned :catalog, :biff-context, :biff-model-module, and
   :report. :guard-preflight! performs a read-only, source-derived check of
   the concrete plan that :execute! also validates before submitting once.
   Its report is bounded and not a certificate. The explicit :durable-outbox
   selection records a pending publication intent atomically with each admitted
   operation, without direct emission. No worker or HTTP route is installed here.
   Intent IDs belong to one attempted operation, not an HTTP retry protocol.
   Optional trusted storage selection is :ephemeral or {:mode :create/:reopen
   :root absolute-existing-Path}. Reopen validates the existing row without
   seeding. The caller owns exclusive directory access; this is not crash or
   multi-process deployment qualification.

   Do not retain the callbacks or node after the supplied function returns.
   This fixture is for a single test/application invocation, not production
   lifecycle management or authenticated writer issuance."
  ([f] (with-proving-application! (str "v1494-" (random-uuid)) f))
  ([slot-id f] (with-proving-application! slot-id :direct f))
  ([slot-id publication-selection f]
   (with-proving-application! slot-id publication-selection :ephemeral f))
  ([slot-id publication-selection storage-selection f]
   (require-slot-id! slot-id)
   (when-not (contains? #{:direct :durable-outbox} publication-selection)
     (reject! :invalid-publication-selection))
   (when-not (fn? f)
     (reject! :invalid-application-callback))
   (let [catalog (pilot/reservation-catalog)
         config (storage-config! storage-selection)]
     (when-not (= operation-ids (:declared-operation-ids catalog))
       (reject! :changed-abstract-catalog))
     (with-open [node (xtn/start-node config)]
       (let [ctx {:biff.xtdb/node node}
             _ (if (= :reopen (:mode storage-selection))
                 (do (await-reopened-log! node)
                     (checked-current! node slot-id))
                 (do
                   ;; Prepare the physical layout before the guarded seed.
                   ;; A reopened diagnostic store must not be silently repaired.
                   (schema/ensure-owned-schema! node
                     {table ["_id" "revision" "created_at" "updated_at"
                             "status" "claims" "audit_tag"]})
                   (initialize-slot! ctx slot-id)))
             read! (fn [] (checked-current! node slot-id))
             abstract! (fn [] (physical->abstract (read!)))
             execute! (fn [op] (execute-slot! ctx slot-id op publication-selection))
             guard-preflight! (fn [op]
                                (when-not (contains? operation-ids op)
                                  (reject! :unknown-operation))
                                (let [before (read!)
                                      plan (transition-plan before op)]
                                  (checked-guard-plan! catalog ctx before op plan)))
             app {:node node
                  :slot-id slot-id
                  :biff-context ctx
                  :biff-model-module (tx/module)
                  :catalog catalog
                  :publication-selection publication-selection
                  :storage-mode (or (:mode storage-selection) :ephemeral)
                  :report (assoc (application-report slot-id)
                                 :publication-selection publication-selection
                                 :storage-mode (or (:mode storage-selection) :ephemeral))
                  :read! read!
                  :abstract! abstract!
                  :guard-preflight! guard-preflight!
                  :execute! execute!}]
         (f app))))))

;; =============================================================================
;; v1501: adversarial two-actor reservation scenario
;; =============================================================================

(def competing-actor-ids #{:actor/one :actor/two})

(defn with-two-actor-reservation!
  "Construct two independent, one-shot :slot/reserve attempts against ONE real
   embedded XTDB document. Both Gesso model plans are prepared from the SAME
   observed prestate before either attempt can submit. The scenario never
   auto-retries a failed or uncertain transaction. A caller may submit the
   attempts sequentially or concurrently, but must join all work before this
   callback returns and the shared node closes.

   Actor IDs are diagnostic labels ONLY. The physical document has no owner ID
   and this example neither authenticates the actors nor establishes which
   actor is the rightful owner. The state invariant is at most one active
   claim, not authenticated owner uniqueness. Source/host/writer completeness,
   transaction-internal prestate, and universal refinement remain OPEN.

   Exposed :prepared-tx-ops are descriptive, not a certified operation source;
   :submit! always uses its own closed-over, originally prepared plan. Each
   actor is allowed one attempted submission, including if it throws. A
   rejected XTDB assertion propagates unchanged, without automatic retry."
  ([f]
   (with-two-actor-reservation! (str "v1501-" (random-uuid)) f))
  ([slot-id f]
   (when-not (fn? f)
     (reject! :invalid-scenario-callback))
   (with-proving-application!
     slot-id
     (fn [app]
       (let [before ((:read! app))
             original-state (physical->abstract before)
             _ (when-not (and (= :available (:slot/status original-state))
                              (zero? (:slot/active-claims original-state)))
                 (reject! :scenario-not-in-initial-state))
             ctx (:biff-context app)
             ;; Derive both plans using the SAME internal builder as :execute!
             ;; rather than duplicating the reservation guard or write shape.
             plans (into {}
                         (map (fn [actor]
                                [actor (transition-plan before :slot/reserve)]))
                         competing-actor-ids)
             prepared-ops (into {}
                                (map (fn [[actor plan]]
                                       (checked-guard-plan! (:catalog app)
                                                            ctx before :slot/reserve plan)
                                       [actor (:tx-ops (tx/prepare ctx plan))]))
                                plans)
             _ (when-not (apply = (vals prepared-ops))
                 (reject! :different-competing-transaction-plans))
             attempts (atom (zipmap competing-actor-ids
                                    (repeat :prepared)))
             submit! (fn [actor]
                       (when-not (contains? competing-actor-ids actor)
                         (reject! :unknown-competing-actor))
                       ;; swap-vals! atomically reserves this actor's single
                       ;; submission permission before calling the database.
                       (let [[previous _]
                             (swap-vals! attempts
                                         (fn [state]
                                           (if (= :prepared (get state actor))
                                             (assoc state actor :attempted)
                                             state)))]
                         (when-not (= :prepared (get previous actor))
                           (reject! :competing-actor-already-attempted))
                         (tx/transact! ctx (get plans actor))))
             report {:type :gesso.assurance.example.physical-single-node-proving/two-actor-scenario
                     :version 1
                     :operation-id :slot/reserve
                     :catalog-id (:id (:catalog app))
                     :actor-ids competing-actor-ids
                     :actor-identity :diagnostic-label-only
                     :observed-revision (:revision before)
                     :prepared-from-one-observed-state? true
                     :one-attempt-per-actor? true
                     :scope :one-embedded-xtdb-node-one-slot-two-prepared-plans
                     :complete-writer-coverage :not-established
                     :authorization :not-established
                     :transaction-internal-prestate :not-authenticated
                     :physical-refinement :not-established
                     :proof-status :not-proved
                     :certificate :not-issued
                     :admission :not-admitted
                     :authority :none}]
         (f {:actor-ids competing-actor-ids
             :submit! submit!
             :attempt-state! (fn [] @attempts)
             :prepared-tx-ops prepared-ops
             :before-abstract original-state
             :before-revision (:revision before)
             :read! (:read! app)
             :abstract! (:abstract! app)
             :report report}))))))
