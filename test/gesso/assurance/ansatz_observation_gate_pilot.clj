(ns gesso.assurance.ansatz-observation-gate-pilot
  "Opt-in v3337 rule-evaluator-source-checked ABSTRACT observer boundary.

   After the original reservation's Ansatz source/step bridge is kernel-checked
   and dependency-audited, validate EVERY observed matching transition against
   that SAME generated induction-step formula. Cross-check the original and
   independent Gesso abstract observers and refuse fabricated/mismatched
   reports. This makes the check a CONDITION of acceptance for all calls
   through this test-only boundary rather than relying on a finite sample.

   Original interpreter forms are separately read from the current source
   resource, compared to reviewed, canonical form digests, and checked for the
   exact Boolean acceptance conjunction in the envelope before the boundary can
   be constructed. This is source-identity/structural evidence, not a proof
   that the JVM executes those forms or that their primitives are sound.

   The guarded trace step is an OVERAPPROXIMATION: even two colluding
   observers could otherwise falsely accept a *different* permitted step.
   A separate, closed-source primitive oracle therefore recomputes the exact
   original guard, both literal writes, and audit-field framing on EVERY
   invocation, comparing each Boolean against BOTH observer reports. Invalid
   before/after projections are also refused independently of the observers.

   Close the immediate guard-evaluator SOURCE dependency chain by attesting
   every top-level form in the original rule syntax, type, and value evaluators.
   Also call the actual typed rule evaluator on each original guard and compare
   its result against the separately checked source-derived predicate.

   This is NOT a universal mathematical proof of either Clojure interpreter.
   It makes no assertion about calls that bypass this boundary, guard/assignment
   implementation correctness, installed handlers, XTDB writers or commits,
   initialization, or physical state. Return values are copyable and never
   carry admission, certification or runtime authority. No downstream type
   annotations or Ansatz source are needed."
  (:require [ansatz.core :as ansatz]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]
            [gesso.assurance.ansatz-transition-correspondence-pilot]
            [gesso.assurance.example.single-node-proving :as example]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.proof.transition :as abstract]
            [gesso.assurance.rule-eval :as rule-eval])
  (:import [java.io PushbackReader StringReader]
           [java.math BigInteger]
           [java.security MessageDigest]))

(def ^:private source-ns 'gesso.assurance.ansatz-transition-correspondence-pilot)
(def ^:private status-field :slot/status)
(def ^:private claims-field :slot/active-claims)
(def ^:private audit-field :slot/audit-tag)

(defn- from-source! [function & args]
  (let [v (ns-resolve source-ns function)]
    (when-not v
      (throw (ex-info "Missing original proof bridge" {:reason :pilot-contract-changed
                                                        :function function})))
    (apply @v args)))

(defn- fail! [reason details]
  (throw (ex-info "Unqualified Gesso abstract observation"
                  {:reason reason :details details})))

;; These are signatures of reviewed ORIGINAL source forms, not of separate
;; rewritten examples. They deliberately pin the semantic acceptance path,
;; its literal/read assignment interpretation, exact field framing and typed
;; input validation. Any functional implementation change requires fresh
;; review and a new explicitly versioned pilot policy.
(def ^:private expected-interpreter-form-digests
  {'same-field? "200a0a219bb50db33c443c5ff26e45705943e8444039d512546f5c35a98c45a5"
   'expected-assignment "e3665eea7e0d61204eff3393dd0255f5adb247d2a2005005e2857b3b1fc7c097"
   'presence-probe "beb1d87fbbf1dd6cd770417052df9a3f38bdda432c2c7069c911735ac79d2f55"
   'valid-bindings! "a788bc0e2f12c4109af980f6a94f2a206e607d45f2a4a284e67b7c36b85d9b25"
   'binding-fingerprints "1ede98d7d779d3cfe19ec1ee1a9a3454bccd1813301ba2709124464859e6fa7c"
   'observation-envelope "be512c5d7594f63722fbc1984da1f9d7ac0e33925c732a81d0d950784e1acac0"
   'require-original-observation! "91a30fb121798529d879ca0086855b00e8359cfeafee4f16a41f76aad8676615"
   'observe-transition! "776f00da004354e69333949082e04f550e8fec87af827d584a5eea854ae8cad2"
   'require-original-rule! "7db829bb8702e8482fa5f8c7c682596d9314ccf95b333a1d4802d87b6db76b69"
   'normalized-assignment! "138659a9351b56a0b9ba03f1eb7a660473e4ed0c627cf9c615407772cbeb9f02"
   'describe-transition! "38426da84b89ab4f29ce9cb86e7fa7e2ef2cb5454e031e19e8a87cc3a313b672"})
(def ^:private expected-interpreter-ns-digest
  "a9b7aa4074d98fc72a06930b2d88b75e50c2e396a65290f36c95d5c986f92e92")
;; Pin the complete local source, including declaration normalization,
;; constants and validators. External subject/normalizer implementations and
;; compiler/runtime correspondence remain separate premises.
(def ^:private expected-interpreter-source-digest
  "37c64daf8e510d934bb08981ec1efe19c7c6ca2c99e6f32343a26db56689ebc8")
(def ^:private reviewed-acceptance-form
  '(boolean (and guard? writes? frame?)))

(defn- read-interpreter-forms! [namespace source]
  ;; Clojure's reader parses the same source language used by the original
  ;; interpreter; read-time evaluation is disabled. Reader-expanded #()
  ;; argument names are normalized only for hashing, never for execution.
  ;; Resolve auto-qualified keywords against the original source namespace,
  ;; not whichever caller happens to run this pilot.
  (with-open [r (PushbackReader. (StringReader. source))]
    (binding [*read-eval* false *ns* (the-ns namespace)]
      (let [end (Object.)]
        (loop [forms []]
          (let [form (read {:eof end} r)]
            (if (identical? end form) forms (recur (conj forms form)))))))))

(defn- form-digest [form]
  ;; Include source metadata; do not inherit truncated or non-readable
  ;; printing from the invoking test/REPL. Retain the reviewed #() name
  ;; normalization; this is not a byte hash or runtime authentication.
  (let [serialized (binding [*print-meta* true *print-length* nil
                             *print-level* nil *print-readably* true
                             *print-dup* false *print-namespace-maps* false]
                     (-> (pr-str form)
                         (str/replace #"p([0-9]+)__[0-9]+#" "p$1__anon#")))
        bytes (.digest (MessageDigest/getInstance "SHA-256")
                       (.getBytes serialized "UTF-8"))]
    (format "%064x" (BigInteger. 1 bytes))))

(defn- interpreter-source-attestation! [source]
  (let [forms (read-interpreter-forms! 'gesso.assurance.proof.transition source)
        ns-forms (filter #(and (seq? %) (= 'ns (first %))) forms)
        defs (filter #(and (seq? %) (#{'defn 'defn-} (first %))
                           (contains? expected-interpreter-form-digests
                                      (second %))) forms)
        observed (into {} (map (fn [form] [(second form) (form-digest form)])
                               defs))
        acceptance (->> defs
                        (filter #(= 'observation-envelope (second %)))
                        first
                        (tree-seq coll? seq)
                        (filter map?)
                        (keep :matches?)
                        vec)]
    ;; Check both explicit acceptance structure and complete reviewed source
    ;; identity. Digests include complete forms, preventing a new omitted
    ;; validator/assignment/frame path from quietly inheriting this evidence.
    (when-not (and (= 1 (count ns-forms))
                   (= expected-interpreter-ns-digest
                      (form-digest (first ns-forms)))
                   (= (count defs) (count expected-interpreter-form-digests))
                   (= expected-interpreter-form-digests observed)
                   (= expected-interpreter-source-digest (form-digest forms))
                   (= [reviewed-acceptance-form] acceptance))
      (fail! :unreviewed-interpreter-source
             {:expected-form-names (set (keys expected-interpreter-form-digests))
              :observed-form-names (set (keys observed))
              :accepted-form acceptance
              :expected-source-digest expected-interpreter-source-digest
              :observed-source-digest (form-digest forms)
              :changed-forms (set (for [[name hash] observed
                                        :when (not= hash
                                                    (get expected-interpreter-form-digests name))]
                                    name))}))
    {:policy :original-abstract-observer-source-forms-v3
     :reviewed-form-digests observed
     :source-digest (form-digest forms)
     :scope :source-form-and-acceptance-attestation-only
     :compiled-runtime-correspondence :not-established
     :guard-evaluator-correctness :not-established}))

(defn- current-interpreter-source! []
  (let [file (or (io/resource "gesso/assurance/proof/transition.clj")
                 (fail! :missing-original-interpreter-source {}))]
    (interpreter-source-attestation! (slurp file))))

;; The abstract observer calls rule-eval, which in turn depends on the
;; rule-type checker and rule syntax checker. Pin ALL parsed top-level source
;; forms in this deliberately closed test pilot, rather than attesting only
;; the observer entrypoint and silently trusting its transitive evaluator.
;; These hashes are reviewed-source identities, NOT mathematical proofs of
;; the interpreter, type checker, compiler, or JVM's actual behavior.
(def ^:private reviewed-rule-source-closure
  {"gesso/assurance/rule.clj"
   {:namespace 'gesso.assurance.rule
    :forms 26
    :digest "79ea2532d446812ff2bcfca1f6e2ef3e16ae3848fd767c862928575c8976046d"
    :required-functions #{'check-rule! 'check-expression!}}
   "gesso/assurance/rule_type.clj"
   {:namespace 'gesso.assurance.rule-type
    :forms 26
    :digest "913082a57ce182665e9bd03f576637704b85d06df87619d319a520429c7aed15"
    :required-functions #{'check-rule-type! 'type-expression! 'refine 'valid-equality?}}
   "gesso/assurance/rule_eval.clj"
   {:namespace 'gesso.assurance.rule-eval
    :forms 17
    :digest "1c35a7b2952b5d21c42d63a3787466e1d7cb68889b2b61000672b2291749c237"
    :required-functions #{'evaluate-rule! 'evaluate-rule* 'check-bindings! 'interpret!
                          'exact-result-data? 'require-original-result!}}})

(defn- attest-rule-source! [path source]
  (let [{:keys [namespace forms digest required-functions] :as policy}
        (get reviewed-rule-source-closure path)
        parsed (when policy (read-interpreter-forms! namespace source))
        namespaces (filter #(and (seq? %) (= 'ns (first %))) parsed)
        functions (set (keep (fn [form]
                               (when (and (seq? form)
                                          (#{'defn 'defn-} (first form)))
                                 (second form))) parsed))
        observed (form-digest parsed)]
    (when-not (and policy
                   (= forms (count parsed))
                   (= 1 (count namespaces))
                   (= namespace (second (first namespaces)))
                   (every? functions required-functions)
                   (= digest observed))
      (fail! :unreviewed-rule-evaluator-source
             {:source path :expected-digest digest :observed-digest observed
              :observed-functions functions :form-count (count parsed)}))
    {:source path :digest observed :scope :parsed-top-level-forms-only}))

(defn- current-rule-source-closure! []
  (let [reports (mapv (fn [path]
                        (let [resource (or (io/resource path)
                                           (fail! :missing-rule-evaluator-source
                                                  {:source path}))]
                          (attest-rule-source! path (slurp resource))))
                      (sort (keys reviewed-rule-source-closure)))]
    (when-not (= (set (keys reviewed-rule-source-closure))
                 (set (map :source reports)))
      (fail! :incomplete-rule-evaluator-source-closure
             {:reports reports}))
    {:policy :original-rule-syntax-types-evaluator-source-v2
     :source-form-closure reports
     :source-correspondence :reviewed-only
     :implementation-correctness :not-established}))

(defn- original-typed-guard! [source before]
  ;; Evaluate the SAME original guard through Gesso's actual checked rule
  ;; runtime, but compare its Boolean with our source-derived primitive oracle.
  ;; Pinning the source closure does not replace this per-invocation check.
  (let [transition (:transition source)
        original-guard (:guard transition)
        guard-types (select-keys (:state-types transition) #{status-field})
        bindings (select-keys before #{status-field})
        observation (rule-eval/evaluate-rule! original-guard guard-types bindings)]
    (when-not (and (= :syntax-and-types (:checking observation))
                   (= :pure-interpreted (:evaluation observation))
                   (= :none (:authority observation))
                   (= (:readers original-guard) (:readers observation))
                   (= (:expression original-guard) (:expression observation))
                   (instance? Boolean (:value observation)))
      (fail! :invalid-original-guard-evaluation
             {:operation-id (:operation-id source) :observation observation}))
    (:value observation)))

(defn- exact-report-shape! [result original independent-observation]
  (let [flags [:guard-holds? :assignments-hold? :frame-holds? :matches?]]
    (when-not (and (= :gesso.assurance.proof.transition/abstract-observation
                      (:type original))
                   (= :abstract-relation-observed (:checking original))
                   (= :gesso.assurance.proof.independent-transition-semantics/observation
                      (:type independent-observation))
                   (= :independent-typed-guarded-relation
                      (:checking independent-observation))
                   (= (:transition-fingerprint result)
                      (:transition-fingerprint original))
                   (= (:transition result)
                      (:source-declaration independent-observation))
                   (every? (fn [f]
                             (and (boolean? (get original f))
                                  (boolean? (get independent-observation f))
                                  (= (get original f)
                                     (get independent-observation f))))
                           flags))
      (fail! :observer-disagreement
             {:operation-id (:operation-id result)
              :original original :independent independent-observation}))
    (let [all? (every? true? (map original
                                  [:guard-holds? :assignments-hold? :frame-holds?]))]
      (when-not (= all? (:matches? original))
        (fail! :observer-acceptance-inconsistent
               {:operation-id (:operation-id result)})))))

(def ^:private closed-reservation-state-fields
  #{status-field claims-field audit-field})

(defn- plain-state? [state]
  (or (instance? clojure.lang.PersistentArrayMap state)
      (instance? clojure.lang.PersistentHashMap state)))

(defn- verify-closed-projection! [model label state]
  ;; Our original catalog has three REQUIRED state fields. This is NOT a
  ;; general Gesso type validator; it checks the exact source subset whose
  ;; transition relation and proofs were regenerated earlier in the pilot.
  ;; Revalidate independently so two corrupted observers cannot silently
  ;; accept malformed maps that the real typed interpreter would have thrown.
  (let [status (get state status-field)
        claims (get state claims-field)
        audit (get state audit-field)]
    (when-not (and (plain-state? state)
                   (nil? (meta state))
                   (= closed-reservation-state-fields (set (keys state)))
                   (contains? (:status-encoding model) status)
                   (integer? claims)
                   (<= (count (str claims)) 2048)
                   (or (nil? audit)
                       (and (keyword? audit) (<= (count (str audit)) 2048))))
      (fail! :invalid-original-state-projection
             {:field label :value state}))
    state))

(defn- source-primitive-flags! [model source before after]
  ;; These predicates are deliberately small and independent of BOTH Gesso
  ;; interpreters. Their constants come from the checked ORIGINAL transition
  ;; source, not a second handwritten operation catalog. All three facts are
  ;; necessary for the ORIGINAL relation; the induction model's step formula
  ;; alone is strictly weaker and must never be treated as a full guard.
  (verify-closed-projection! model :before before)
  (verify-closed-projection! model :after after)
  (let [encoding (:status-encoding model)
        guard? (= (get encoding (get before status-field)) (:before-code source))
        assignments? (and (= (get encoding (get after status-field))
                             (:after-code source))
                          (= (get after claims-field) (:claim-value source)))
        frame? (= (get before audit-field) (get after audit-field))]
    {:guard-holds? (boolean guard?)
     :assignments-hold? (boolean assignments?)
     :frame-holds? (boolean frame?)
     :matches? (boolean (and guard? assignments? frame?))}))

(defn- source-primitives-agree! [model source before after original other]
  (let [expected (source-primitive-flags! model source before after)
        evaluated-guard (original-typed-guard! source before)
        _ (when-not (= evaluated-guard (:guard-holds? expected))
            (fail! :rule-evaluator-guard-disagreement
                   {:operation-id (:operation-id source)
                    :source-guard (:guard-holds? expected)
                    :evaluated-guard evaluated-guard}))
        keys [:guard-holds? :assignments-hold? :frame-holds? :matches?]
        actual (select-keys original keys)
        other-actual (select-keys other keys)]
    (when-not (and (= expected actual) (= expected other-actual))
      (fail! :primitive-semantics-disagreement
             {:operation-id (:operation-id source)
              :expected expected :original actual :independent other-actual}))
    expected))

(defn- audited-observation-boundary! [catalog]
  ;; This is a proof/check-time CONSTRUCTOR, not an HTTP-path proof invocation.
  ;; The three source-specific bridge theorems are checked BEFORE any witness
  ;; can be accepted. No dynamic application-supplied proof report is trusted.
  (let [source-attestation (current-interpreter-source!)
        rule-source-closure (current-rule-source-closure!)
        bridge (from-source! 'check-original-bridge! catalog)
        {:keys [model sources]} (from-source! 'source-bridge-obligations! catalog)
        sources-by-id (into {} (map (juxt :operation-id identity)) sources)]
    (when-not (and (= :conditional-abstract-step-bridge (:assurance bridge))
                   (= 3 (:kernel-checked-bridge-count bridge))
                   (= 2 (count sources))
                   (= (:catalog-fingerprint bridge)
                      (:catalog-fingerprint model)))
      (fail! :incomplete-kernel-bridge bridge))
    {:checking :kernel-audited-abstract-observation-boundary-pilot
     :original-interpreter-source-attestation source-attestation
     :original-rule-source-closure rule-source-closure
     :catalog-fingerprint (:catalog-fingerprint model)
     :observer-correspondence :per-invocation-checked-not-universally-proved
     :primitive-correspondence :closed-source-per-invocation-checked
     :physical-correspondence :not-established
     :certificate :not-issued
     :admission :not-admitted
     :authority :none
     :observe!
     (fn [operation-id before after]
       (let [{:keys [transition] :as source} (get sources-by-id operation-id)]
         (when-not source
           (fail! :unknown-source-operation {:operation-id operation-id}))
         ;; Both original interpreters validate the exact typed before/after
         ;; projection and reject malformed values; never accept caller reports.
         (let [original (abstract/observe-transition! transition before {} after)
               other (independent/observe-transition! transition before {} after)]
           (exact-report-shape! source original other)
           (source-primitives-agree! model source before after original other)
           (let [matches? (:matches? original)
                 represented? (when matches?
                                (from-source! 'step-holds? model before after))]
             (when (and matches? (not represented?))
               (fail! :accepted-abstract-transition-outside-proved-step
                      {:operation-id operation-id :before before :after after}))
             {:operation-id operation-id
              :transition-fingerprint (:transition-fingerprint source)
              :matches? matches?
              :step-checked? (boolean matches?)
              :step-represented? (boolean represented?)
              :assurance :per-observation-abstract-step-enforcement
              :certificate :not-issued
              :admission :not-admitted
              :authority :none}))))}))

(deftest every-accepted-observation-at-this-boundary-satisfies-the-proved-step
  (let [boundary (audited-observation-boundary! (example/reservation-catalog))
        check! (:observe! boundary)
        states (vec (for [status [:available :reserved]
                          claims [-1 0 1 2]
                          audit [nil :audit/tag]]
                      {status-field status claims-field claims audit-field audit}))
        hits (atom 0)]
    (is (= :kernel-audited-abstract-observation-boundary-pilot (:checking boundary)))
    (is (= :original-abstract-observer-source-forms-v3
           (get-in boundary [:original-interpreter-source-attestation :policy])))
    (is (= :original-rule-syntax-types-evaluator-source-v2
           (get-in boundary [:original-rule-source-closure :policy])))
    (is (= 3 (count (get-in boundary
                           [:original-rule-source-closure :source-form-closure]))))
    (is (= :not-established
           (get-in boundary [:original-interpreter-source-attestation
                             :compiled-runtime-correspondence])))
    (is (= :per-invocation-checked-not-universally-proved
           (:observer-correspondence boundary)))
    (is (= :closed-source-per-invocation-checked
           (:primitive-correspondence boundary)))
    (doseq [operation-id [:slot/reserve :slot/release]
            before states
            after states]
      (let [result (check! operation-id before after)]
        (is (boolean? (:matches? result)))
        (when (:matches? result)
          (swap! hits inc)
          (is (:step-checked? result))
          (is (:step-represented? result))
          (is (= :none (:authority result))))))
    (is (= 16 @hits))
    (is (= :not-issued (:certificate boundary)))
    (is (= :not-admitted (:admission boundary)))
    (is (= :none (:authority boundary)))))

(deftest observational-boundary-catches-false-acceptance-from-both-observers
  (let [check! (:observe! (audited-observation-boundary!
                           (example/reservation-catalog)))
        before {status-field :available claims-field 0 audit-field nil}
        bad {status-field :reserved claims-field 2 audit-field nil}
        valid {status-field :reserved claims-field 1 audit-field nil}
        primary abstract/observe-transition!
        secondary independent/observe-transition!
        fake-primary (fn [d b in a]
                       (assoc (primary d b in a)
                              :guard-holds? true :assignments-hold? true
                              :frame-holds? true :matches? true))
        fake-secondary (fn [d b in a]
                         (assoc (secondary d b in a)
                                :guard-holds? true :assignments-hold? true
                                :frame-holds? true :matches? true))
        reason (fn [f]
                 (try (f) nil
                      (catch clojure.lang.ExceptionInfo ex
                        (:reason (ex-data ex)))))]
    (is (:matches? (check! :slot/reserve before valid)))
    (is (false? (:matches? (check! :slot/reserve before bad))))
    (testing "A single lying observer cannot bypass an independent observer"
      (with-redefs [abstract/observe-transition! fake-primary]
        (is (= :observer-disagreement
               (reason #(check! :slot/reserve before bad))))))
    (testing "Two colluding false-positive reports fail the exact write check"
      (with-redefs [abstract/observe-transition! fake-primary
                   independent/observe-transition! fake-secondary]
        (is (= :primitive-semantics-disagreement
               (reason #(check! :slot/reserve before bad))))))
    (testing "Unknown operation and invalid source projection fail closed"
      (is (= :unknown-source-operation
             (reason #(check! :slot/unlisted before valid))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (check! :slot/reserve
                           (assoc before :slot/unregistered 1) valid))))))

(deftest exact-source-primitives-reject-steps-that-induction-overapproximates
  (let [catalog (example/reservation-catalog)
        bridge (from-source! 'source-bridge-obligations! catalog)
        model (:model bridge)
        transition (:transition (first (:sources bridge)))
        step? (ns-resolve source-ns 'step-holds?)
        check! (:observe! (audited-observation-boundary! catalog))
        valid-before {status-field :available claims-field 0 audit-field nil}
        reserved-before {status-field :reserved claims-field 0 audit-field nil}
        valid-after {status-field :reserved claims-field 1 audit-field nil}
        ;; All three remain legal to the WEAKER trace relation because
        ;; that relation permits any declared write regardless of guard,
        ;; and does not track the framed audit field.
        cases {:false-guard [reserved-before valid-after]
               :wrong-literal-write [valid-before valid-before]
               :changed-audit-frame
               [valid-before (assoc valid-after audit-field :audit/changed)]}
        original abstract/observe-transition!
        secondary independent/observe-transition!
        fake-original (fn [d b in a]
                        (assoc (original d b in a)
                               :guard-holds? true :assignments-hold? true
                               :frame-holds? true :matches? true))
        fake-secondary (fn [d b in a]
                         (assoc (secondary d b in a)
                                :guard-holds? true :assignments-hold? true
                                :frame-holds? true :matches? true))
        reason (fn [before after]
                 (try (check! :slot/reserve before after) nil
                      (catch clojure.lang.ExceptionInfo e
                        (:reason (ex-data e)))))]
    (doseq [[case-id [before after]] cases]
      (is (step? model before after)
          (str case-id " fits the weaker Ansatz trace relation"))
      (is (false? (:matches? (check! :slot/reserve before after)))
          (str case-id " is NOT a valid guarded reservation"))
      (with-redefs [abstract/observe-transition! fake-original
                   independent/observe-transition! fake-secondary]
        (is (= :primitive-semantics-disagreement (reason before after))
            (str case-id " cannot inherit false observer acceptance"))))
    (testing "Two colluding false-negative reports are also detected"
      (let [fake-no (fn [observer]
                      (fn [d b in a]
                        (assoc (observer d b in a)
                               :guard-holds? false :assignments-hold? false
                               :frame-holds? false :matches? false)))]
        (with-redefs [abstract/observe-transition! (fake-no original)
                     independent/observe-transition! (fake-no secondary)]
          (is (= :primitive-semantics-disagreement
                 (reason valid-before valid-after))))))
    (testing "Forged acceptance cannot bypass independent source type checks"
      (let [bad (assoc valid-after :slot/extra :unproven)
            valid-original (original transition valid-before {} valid-after)
            valid-independent (secondary transition valid-before {} valid-after)]
        (with-redefs [abstract/observe-transition! (fn [& _] valid-original)
                     independent/observe-transition! (fn [& _] valid-independent)]
          (is (= :invalid-original-state-projection (reason valid-before bad))))))
    (testing "An invalid claim type cannot inherit a forged acceptance"
      (let [bad (assoc valid-after claims-field 1.0)
            valid-original (original transition valid-before {} valid-after)
            valid-independent (secondary transition valid-before {} valid-after)]
        (with-redefs [abstract/observe-transition! (fn [& _] valid-original)
                     independent/observe-transition! (fn [& _] valid-independent)]
          (is (= :invalid-original-state-projection (reason valid-before bad))))))))

(deftest per-observation-check-does-not-depend-on-a-bounded-integer-range
  (let [check! (:observe! (audited-observation-boundary!
                           (example/reservation-catalog)))
        before {status-field :available claims-field 1000000 audit-field nil}
        after {status-field :reserved claims-field 1 audit-field nil}
        mismatched (assoc after claims-field -1000000)]
    ;; Invalid initial invariant is irrelevant to this *conditional bridge*:
    ;; the guard/write match still implies the trace-step premise. A separate
    ;; initialization obligation is necessary for invariant safety.
    (is (:matches? (check! :slot/reserve before after)))
    (is (:step-represented? (check! :slot/reserve before after)))
    (is (false? (:matches? (check! :slot/reserve before mismatched))))))

(deftest original-interpreter-acceptance-source-is-pinned-and-fails-closed
  (let [source (slurp (io/resource "gesso/assurance/proof/transition.clj"))
        clean (interpreter-source-attestation! source)
        denial (fn [modified]
                 (try (interpreter-source-attestation! modified)
                      nil
                      (catch clojure.lang.ExceptionInfo ex
                        (:reason (ex-data ex)))))]
    (is (= :original-abstract-observer-source-forms-v3 (:policy clean)))
    (is (= (set (keys expected-interpreter-form-digests))
           (set (keys (:reviewed-form-digests clean)))))
    (testing "Whitespace and comments do not change the original source forms"
      (is (= (:reviewed-form-digests clean)
             (:reviewed-form-digests
              (interpreter-source-attestation!
               (str "; pilot-only comment\n" source))))))
    (testing "Source resolution is independent of the caller namespace"
      (binding [*ns* (the-ns 'clojure.core)
                *print-length* 1 *print-level* 1 *print-meta* false]
        (is (= clean (interpreter-source-attestation! source)))))
    (testing "Every mutation changes the actual source before attestation"
      (doseq [[original mutation]
              [[":matches? (boolean (and guard? writes? frame?))" ":matches? true"]
               ["(valid-bindings! state-types after)" "(identity after)"]
               [":read (get pre-and-input operand)" ":read nil"]
               ["(= (contains? before field) (contains? after field))" "true"]
               ["[gesso.assurance.rule-eval :as rule-eval]" "[clojure.core :as rule-eval]"]
               ["guard-value (boolean assignments-ok?) (boolean frame-ok?)" "true (boolean assignments-ok?) (boolean frame-ok?)"]
               [":boundary boundary :bindings bindings" ":boundary :before :bindings bindings"]
               ["(rule-eval/require-original-result!\n     probe types bindings (rule-eval/evaluate-rule! probe types bindings))" "(rule-eval/evaluate-rule! probe types bindings)"]
               ["(every? #(instance? Boolean %) components)" "true"]
               ["(set/difference state-fields writes)" "#{}"]
               ["(= source observed)" "true"]
               ["(try (rule/check-rule! observed) true" "(try true true"]
               ["(require-original-rule! probe checked at)" "nil"]
               ["(require-original-rule! guard guard-normalized [:guard])" "nil"]
               ["(def ^:private max-state-fields 128)" "(def ^:dynamic max-state-fields 128)"]]]
        (let [modified (str/replace source original mutation)]
          (is (not= source modified) (str "Mutation target: " original))
          (is (= :unreviewed-interpreter-source (denial modified)) (str original)))))
    (testing "An added local definition cannot inherit whole-source attestation"
      (is (= :unreviewed-interpreter-source
             (denial (str source "\n(defn backdoor [] true)"))))
      (is (= :unreviewed-interpreter-source
             (denial (str source
                          "\n:gesso.assurance.ansatz-observation-gate-pilot/end\n(defn backdoor [] true)")))))))

(deftest original-rule-evaluator-transitive-source-is-attested
  (let [report (current-rule-source-closure!)
        read-source (fn [path] (slurp (io/resource path)))
        fail-reason (fn [path content]
                      (try (attest-rule-source! path content)
                           nil
                           (catch clojure.lang.ExceptionInfo e
                             (:reason (ex-data e)))))]
    (is (= :original-rule-syntax-types-evaluator-source-v2 (:policy report)))
    (is (= 3 (count (:source-form-closure report))))
    (is (= :not-established (:implementation-correctness report)))
    (binding [*ns* (the-ns 'clojure.core)
              *print-length* 1 *print-level* 1 *print-meta* false]
      (is (= report (current-rule-source-closure!))))
    (doseq [path (keys reviewed-rule-source-closure)]
      (testing (str "Attesting original parsed forms " path)
        (let [source (read-source path)]
          (is (string? (:digest (attest-rule-source! path source))))
          (is (= (:digest (attest-rule-source! path source))
                 (:digest (attest-rule-source! path
                                                (str "; whitespace test\n" source)))))
          (is (= :unreviewed-rule-evaluator-source
                 (fail-reason path (str source "\n(defn backdoor [] true)")))))))
    (testing "Literal, read and equality evaluator changes are detected"
      (let [path "gesso/assurance/rule_eval.clj"
            source (read-source path)]
        (doseq [[original mutation]
                [[":read (if (contains? bindings a)" ":read true (if (contains? bindings a)"]
                 [":= (= (interpret! a" ":= true (= (interpret! a"]
                 ["(interpret! (:expression checked) bindings [:expression])"
                  "true"]
                 ["(when-not (exact-result-data? expected result)" "(when-not true"]
                 ["(and (plain-map? actual) (= (count expected) (count actual))" "(and (plain-map? actual) true"]
                 ["(evaluate-rule* declaration reader-types bindings))" "{:value true})"]]]
          (is (not= source (str/replace source original mutation)))
          (is (= :unreviewed-rule-evaluator-source
                 (fail-reason path (str/replace source original mutation)))))))
    (testing "Type checker and syntax check changes cannot inherit attestation"
      (let [p "gesso/assurance/rule_type.clj"
            source (read-source p)]
        (let [modified (str/replace source "(valid-equality? left right)" "true")]
          (is (not= source modified))
          (is (= :unreviewed-rule-evaluator-source (fail-reason p modified))))))))

(deftest typed-guard-evaluation-must-match-source-derived-guard
  (let [catalog (example/reservation-catalog)
        {:keys [model sources]} (from-source! 'source-bridge-obligations! catalog)
        source (first sources)
        before {status-field :available claims-field 0 audit-field nil}
        after {status-field :reserved claims-field 1 audit-field nil}
        other-before (assoc before status-field :reserved)
        original-observer (abstract/observe-transition!
                           (:transition source) before {} after)
        independent-observer (independent/observe-transition!
                              (:transition source) before {} after)
        real-evaluator rule-eval/evaluate-rule!
        reason (fn [before eval-fn]
                 (with-redefs [rule-eval/evaluate-rule! eval-fn]
                   (try (source-primitives-agree!
                         model source before after
                         original-observer independent-observer)
                        nil
                        (catch clojure.lang.ExceptionInfo ex
                          (:reason (ex-data ex))))))]
    (is (true? (original-typed-guard! source before)))
    (is (false? (original-typed-guard! source other-before)))
    (is (= :rule-evaluator-guard-disagreement
           (reason before (fn [& args]
                            (assoc (apply real-evaluator args) :value false)))))
    (is (= :rule-evaluator-guard-disagreement
           (reason other-before (fn [& args]
                                  (assoc (apply real-evaluator args) :value true)))))
    (is (= :invalid-original-guard-evaluation
           (reason before (fn [& args]
                            (assoc (apply real-evaluator args) :checking :unchecked)))))))

(defn -main [& _]
  (binding [ansatz/*verbose* false] (ansatz/load-init!))
  (let [{:keys [fail error]} (run-tests
                              'gesso.assurance.ansatz-observation-gate-pilot)]
    (when (pos? (+ fail error)) (System/exit 1))))
