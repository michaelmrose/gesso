(ns gesso.model.formal-observation
  "Pure, generic comparison of controlled authoritative observations with a
   source-derived finite prepared-transaction machine.

   The physical collector supplies a prestate, one definitive status and
   fresh document snapshot per submission, and a terminal observation. The
   caller supplies the exact admitted plans that were submitted. This layer
   never writes to XTDB or invokes Recife; its predicates can be called by
   a model-checker invariant or by ordinary JVM tests.

   A nonmatching checker branch is not evidence of correspondence: prefix
   predicates intentionally ignore alternate execution orders. Call
   observed-path-report to check the complete ACTUAL order independently,
   and use the model checker to explore all generated orders and invariants.

   Passing comparisons establish agreement only for supplied serial traces.
   They do not establish provenance, concurrent XTDB refinement, application
   authorization, fairness, or general implementation correctness."
  (:require [clojure.set :as set]
            [clojure.walk :as walk]
            [gesso.model.command :as command]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.resolution-event-observation :as event-observation]
            [gesso.model.resolution-passive-observation :as passive-observation]
            [gesso.model.formal-transition :as formal]
            [gesso.model.tx :as tx]))

(def assurance-scope
  {:subject :gesso.model.formal-observation/controlled-prefix-v1
   :derived-from #{:gesso.model.formal-transition/prepared-serial-v1
                   :gesso.model.resolution-observation/direct-xtdb-v1}
   :checked #{:physical-trace-completeness
              :physical-target-coverage
              :physical-prestate-and-poststate-chain
              :reference-transition-for-observed-order
              :per-prefix-status-and-document-correspondence
              :terminal-status-and-document-correspondence}
   :assumed #{:exact-prepared-plans-used-in-physical-submissions
              :exclusive-control-of-observed-documents
              :consistent-series-of-xtdb-reads
              :definitive-reported-execute-tx-results}
   :not-established #{:authenticated-physical-observation-provenance
                      :soundness-of-model-checker-state-space-exploration
                      :unbounded-or-concurrent-xtdb-refinement
                      :application-policy-or-authorization
                      :browser-or-network-correspondence}})

(defn- fail! [kind message details]
  (throw (ex-info message {:error/type ::invalid-formal-observation
                           :error/kind kind
                           :error/details details})))

(defn- values-of-kind [pred data]
  (let [found (volatile! #{})]
    (walk/postwalk (fn [x] (when (pred x) (vswap! found conj x)) x) data)
    (sort-by pr-str @found)))

(defn- wide-integer? [x]
  ;; TLC IntValue carries signed 32-bit integers; domain numbers are decoded
  ;; before any reference transition or comparison needs their arithmetic.
  (and (integer? x)
       (not (<= Integer/MIN_VALUE x Integer/MAX_VALUE))))

(defn- opaque-scalar? [x]
  ;; Preserve admitted identifiers and exact timestamps as original values;
  ;; neither has a native Recife/TLC transport representation.
  (or (uuid? x) (instance? java.time.Instant x)))

(defn- lossy-keyword? [x]
  ;; Recife's initial-state lowering treats :recife.core/type as a
  ;; model-choice discriminator; its TLC decoders reserve the null and
  ;; empty-record markers. Escape literal domain occurrences just as we
  ;; escape keywords whose underscores cannot survive transport.
  (and (keyword? x)
       (or (contains? #{:recife.core/type :recife/null :tla-edn.record/empty?} x)
           (some-> (namespace x) (.contains "_"))
           (.contains (name x) "_"))))

(defn- token-map [values]
  (let [strings (values-of-kind string? values)
        keywords (values-of-kind lossy-keyword? values)
        all-keywords (set (values-of-kind keyword? values))
        allocate (fn [originals kind taken]
                   (loop [remaining originals index 0 used taken result {}]
                     (if (empty? remaining)
                       result
                       (let [candidate (keyword "gessoformalcodec"
                                                (str kind index))]
                         (if (contains? used candidate)
                           (recur remaining (inc index) used result)
                           (recur (rest remaining) (inc index)
                                  (conj used candidate)
                                  (assoc result (first remaining) candidate)))))))
        ;; Successful reference transitions introduce a nil failed-precondition
        ;; even when every supplied document and plan is non-null. Reserve a
        ;; token before exploration, avoiding collisions with domain keywords.
        nil-tokens (allocate [nil] "nil" all-keywords)
        used (into all-keywords (vals nil-tokens))
        string-tokens (allocate strings "string" used)
        keyword-tokens (allocate keywords "keyword"
                                 (into used (vals string-tokens)))
        integer-tokens (allocate (values-of-kind wide-integer? values) "integer"
                                 (into used (concat (vals string-tokens)
                                                    (vals keyword-tokens))))
        scalar-tokens (allocate (values-of-kind opaque-scalar? values) "scalar"
                                (into used (concat (vals string-tokens)
                                                   (vals keyword-tokens)
                                                   (vals integer-tokens))))
        forward (merge nil-tokens string-tokens keyword-tokens integer-tokens scalar-tokens)]
    {:forward forward
     :backward (into {} (map (fn [[source token]] [token source])) forward)}))

(defn- codec-for [values]
  (let [{:keys [forward backward]} (token-map values)]
    {:encode (fn [value]
               (walk/postwalk (fn [x]
                                (cond
                                  (nil? x) (get forward nil)
                                  (string? x)
                                  (or (get forward x)
                                      (fail! :unknown-checker-string
                                             "String not admitted to finite checker vocabulary."
                                             {:string x}))
                                  (wide-integer? x)
                                  (or (get forward x)
                                      (fail! :unknown-checker-wide-integer
                                             "Wide integer not admitted to finite checker vocabulary."
                                             {}))
                                  (opaque-scalar? x)
                                  (or (get forward x)
                                      (fail! :unknown-checker-scalar
                                             "Scalar not admitted to finite checker vocabulary."
                                             {}))
                                  (keyword? x) (get forward x x)
                                  :else x)) value))
     :decode (fn [value]
               (walk/postwalk (fn [x] (get backward x x)) value))}))

(defn prepared-case
  "Admit exact prepared plans and build a reversible finite TLC value codec.

   Physical evidence must have :initial-state, :submission-order,
   :submission-trace, and :observations. Intentionally do NOT reject
   internally inconsistent evidence here: completeness and correspondence
   predicates must be capable of producing TLC counterexamples for it.
   Plans must be supplied by the caller, never invented from observations.
   No provenance or observation-integrity guarantee is conferred."
  [physical plans]
  (when-not (and (map? physical)
                 (contains? physical :initial-state)
                 (contains? physical :submission-order)
                 (contains? physical :submission-trace)
                 (contains? physical :observations))
    (fail! :missing-observations
           "Expected physical prestate, order, submission trace and terminal observations."
           {:keys (when (map? physical) (set (keys physical)))}))
  (let [subject (formal/prepared-subject (:initial-state physical) plans)
        codec (codec-for [(:initial-state physical)
                          plans
                          (:submission-trace physical)
                          (:observations physical)])]
    {:subject subject :physical physical :codec codec :scope assurance-scope}))

(defn- transform-model [state transform]
  (-> state
      (update ::formal/documents transform)
      (update ::formal/observations transform)))

(defn initial-state
  "Model state with encoded Gesso-owned values and an observed-order tracker.
   Recife may attach unrelated process bookkeeping fields afterward."
  [case]
  (-> (formal/initial-state (:subject case))
      (transform-model (get-in case [:codec :encode]))
      (assoc ::order [])))

(defn advance
  "Perform the actual tx-model transition for a pending plan index.

   The model state stays codec-encoded on the TLC boundary, while Gesso's
   reference transition receives and returns original admitted Clojure data.
   Re-attempting an already-consumed action stutters (for fixed Recife procs);
   unknown indices are always rejected."
  [case state index]
  (let [subject (:subject case)
        actions (:actions subject)]
    (when-not (and (integer? index) (<= 0 index)
                   (< index (count actions)))
      (fail! :unknown-action "Unknown formal plan index." {:index index}))
    (let [action (nth actions index)
          ;; Only original document/table identities belong to reference
          ;; admission. Encoded transport tokens can alias physical names.
          decoded (transform-model state (get-in case [:codec :decode]))]
      (if (some #{action} (formal/enabled-actions subject decoded))
        (-> (formal/transition subject decoded action)
            (transform-model (get-in case [:codec :encode]))
            (update ::order conj index))
        state))))

(defn reference-rejection-atomic?
  "Invariant independent of physical evidence; applies to every modeled order."
  [state]
  (every? (fn [{:keys [status before after]}]
            (or (not= status :rejected) (= before after)))
          (::formal/observations state)))

(defn- required-inspection-targets
  "Independently derive the required target universe from admitted plans.

   Includes command writes, effective guard dependencies, and already-present
   initial documents. A currently absent command record or guard target must
   still appear in :inspected-targets; absence from document snapshots alone
   is not evidence that it was read. Do not trust a caller-supplied target list
   as the definition of what needed inspection."
  [{:keys [subject physical]}]
  (reduce (fn [targets {:keys [commands guards]}]
            (set/union targets
                       (into #{} (map command/target) commands)
                       (into #{} (map command/guard-target)
                             (tx/effective-guards commands guards))))
          (set (keys (:initial-state physical)))
          (:plans subject)))

(defn- covered-documents?
  "A snapshot may omit absent documents but cannot contain untracked ones."
  [inspected documents]
  (and (map? documents)
       (set/subset? (set (keys documents)) inspected)))

(defn evidence-complete?
  "Check physical index permutation, trace length, contiguous physical
   states, definitive statuses, indexed terminal statuses and final state.
   Also independently derive the mandatory inspected-target set from the
   admitted plans, including targets whose documents are currently absent.
   Never accepts an empty trace as evidence for an admitted nonempty subject."
  [{:keys [subject physical]}]
  (let [order (:submission-order physical)
        trace (:submission-trace physical)
        observations (:observations physical)
        inspected (:inspected-targets observations)
        required (required-inspection-targets {:subject subject :physical physical})
        n (count (:actions subject))]
    (and (set? inspected)
         (= required inspected)
         (covered-documents? inspected (:initial-state physical))
         (every? (fn [entry]
                   (and (covered-documents? inspected (:before entry))
                        (covered-documents? inspected (:after entry))))
                 (:submission-trace physical))
         (covered-documents? inspected (:state observations))
         (vector? order)
         (= n (count order))
         (= (set (range n)) (set order))
         (vector? trace)
         (= n (count trace))
         (every? map? trace)
         (= order (mapv :plan-index trace))
         (every? #{:committed :rejected} (map :status trace))
         (= (:initial-state physical) (:before (first trace)))
         (every? true? (map (fn [a b] (= (:after a) (:before b)))
                             trace (rest trace)))
         (map? observations)
         (vector? (:statuses observations))
         (= n (count (:statuses observations)))
         (= (reduce (fn [statuses {:keys [plan-index status]}]
                      (assoc statuses plan-index status))
                    (vec (repeat n nil)) trace)
            (:statuses observations))
         (= (:after (peek trace)) (:state observations)))))

(defn prefix-corresponds?
  "Recife invariant: compare a matching physical prefix to the exact
   source-derived reference observations. Alternate modeled orders return
   true intentionally; evidence-complete? and observed-path-report must
   also be checked to rule out vacuous success."
  [{:keys [physical codec]} state]
  (let [order (::order state)
        physical-prefix (vec (take (count order) (:submission-trace physical)))]
    (if (= order (mapv :plan-index physical-prefix))
      (and (<= (count order) (count (:submission-order physical)))
           (= (count order) (count (::formal/observations state)))
           (every? true?
                   (map (fn [modeled observed]
                          (and (= (:plan-index modeled) (:plan-index observed))
                               (= (:status modeled) (:status observed))
                               (= (:before modeled) ((:encode codec) (:before observed)))
                               (= (:after modeled) ((:encode codec) (:after observed)))))
                        (::formal/observations state) physical-prefix))
           (= (::formal/documents state)
              ((:encode codec)
               (if (seq physical-prefix)
                 (:after (peek physical-prefix))
                 (:initial-state physical)))))
      true)))

(defn terminal-corresponds?
  "Recife invariant for the fully consumed physical order."
  [{:keys [physical codec subject]} state]
  (if (and (empty? (::formal/pending state))
           (= (:submission-order physical) (::order state)))
    (let [indexed-statuses (reduce (fn [result {:keys [plan-index status]}]
                                     (assoc result plan-index status))
                                   (vec (repeat (count (:actions subject)) nil))
                                   (::formal/observations state))]
      (and (= indexed-statuses (get-in physical [:observations :statuses]))
           (= (::formal/documents state)
              ((:encode codec) (get-in physical [:observations :state])))))
    true))

(defn observed-path-report
  "Replay EXACTLY the physical order through Gesso's reference transition,
   comparing every prefix and the terminal observation without invoking TLC.

   This prevents a model checker limited to alternate paths from producing
   a misleading vacuous correspondence result. :ok is a deterministic
   finite replay result, NOT a mechanically checked theorem or independent
   proof of physical observation provenance."
  [case]
  (if-not (evidence-complete? case)
    {:status :evidence-incomplete :scope assurance-scope}
    (let [final (reduce (fn [state index] (advance case state index))
                        (initial-state case)
                        (get-in case [:physical :submission-order]))]
      {:status (if (and (reference-rejection-atomic? final)
                        (prefix-corresponds? case final)
                        (terminal-corresponds? case final))
                 :corresponds :mismatch)
       :checked-order (get-in case [:physical :submission-order])
       :scope assurance-scope})))

(def event-observation-bridge-scope
  {:subject :gesso.model.formal-observation/single-executor-attempt-v1
   :derived-from #{:gesso.model.resolution-event-observation/single-attempt-v1
                   :gesso.model.formal-transition/prepared-serial-v1}
   :checked #{:event-binding-equals-command-record-binding
              :single-definitive-status-equals-physical-status
              :canonical-incorporation-plan-admitted
              :complete-guard-and-write-target-coverage
              :actual-executor-attempt-matches-reference-transition}
   :assumed #{:the-completed-event-session-came-from-the-actual-executor
              :trusted-event-source-and-physical-classification
              :exclusive-control-of-observed-documents
              :consistent-unpinned-xtdb-reads}
   :not-established #{:authentication-of-detached-observation-data
                      :exact-executor-identity-bound-to-current-application
                      :application-policy-correctness
                      :independently-model-checked-formal-invariants
                      :formal-refinement-or-application-certification}})

(defn prepared-event-case
  "Adapt one completed, DEFINITIVE physical executor-attempt observation to
   the SAME finite source-derived transition subject as controlled XTDB tests.

   Accept only the successful shape returned by
   resolution-event-observation/start-session!'s complete! function. This
   bridge does NOT execute a command, read XTDB, start Recife, or issue proof
   evidence. A detached map can be forged: the caller must separately prove
   that the event session came from the exact currently registered executor
   (for example through Gesso's process-local resolution-assurance registry).
   Do not pass this result into ordinary application startup certification.

   The single attempt has no intermediate physical read between submissions:
   its first and only prefix is the independently collected before/after pair.
   Incompatible statuses, command records, target sets and model transitions
   fail closed rather than becoming an asserted application guarantee."
  [completed]
  (let [incorporation (:submitted-incorporation completed)
        record (:record incorporation)
        binding (:binding completed)
        physical-status (get-in completed [:physical :status])
        observations (:observations completed)]
    (when-not (and (map? completed)
                   (= event-observation/observation-scope
                      (:bridge-scope completed))
                   (= passive-observation/observation-scope
                      (:collection completed))
                   (uuid? (:attempt-id completed))
                   (map? incorporation)
                   (= resolution/assurance-scope (:scope incorporation))
                   (map? (:plan incorporation))
                   (= binding (resolution/require-binding binding))
                   (= binding (:gesso.command/binding
                               (resolution/require-record record)))
                   (#{:committed :rejected} physical-status)
                   (= [physical-status] (:statuses observations))
                   (= :consistent (get-in completed [:evidence :status]))
                   (map? (:initial-state completed))
                   (map? (:state observations))
                   (set? (:inspected-targets observations)))
      (fail! :invalid-executor-event-observation
             "Expected one completed and consistent canonical executor-attempt observation."
             {:bridge-scope (:bridge-scope completed)
              :status physical-status
              :observed-statuses (:statuses observations)}))
    (let [before (:initial-state completed)
          after (:state observations)
          physical {:initial-state before
                    :submission-order [0]
                    :submission-trace [{:plan-index 0
                                        :status physical-status
                                        :before before
                                        :after after}]
                    :observations observations}
          case (prepared-case physical [(:plan incorporation)])
          result (observed-path-report case)]
      (when-not (= :corresponds (:status result))
        (fail! :executor-attempt-reference-mismatch
               "The completed physical executor attempt disagrees with Gesso's admitted transaction semantics."
               {:status (:status result)
                :checked-order (:checked-order result)}))
      (assoc case
             :observation-origin :single-executor-attempt-diagnostic
             :origin-scope event-observation-bridge-scope))))
