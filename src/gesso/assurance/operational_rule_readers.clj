(ns gesso.assurance.operational-rule-readers
  "Reviewed finite Operational rule-reader regression floor (packet 03).")

;; Independently reviewed names, not a count derived from the executed tests.
;; Changes to this floor require review of the original supported use cases.
(def required-tests
  {"gesso.assurance.rule-test"
   #{"minimal-closed-rule-and-report-remain-nonauthoritative"
     "every-supported-operator-can-be-validated"
     "compound-realistic-rule-has-closed-declared-read-set"
     "repeated-reads-use-a-set-not-an-incremental-read-count"
     "literals-accept-only-closed-scalar-and-finite-set-values"
     "literal-set-rejects-nonplain-unbounded-and-opaque-values"
     "literals-enforce-text-and-mathematical-integer-length-limits"
     "exact-declaration-shape-and-nonexecutable-map-required"
     "root-operator-must-be-a-known-keyword"
     "every-operator-enforces-its-arity"
     "only-explicitly-declared-qualified-readers-are-allowed"
     "extra-reader-declarations-are-not-allowed"
     "present-requires-a-direct-read-and-has-presence-not-truthiness-syntax"
     "expressions-must-be-vectors-at-every-position"
     "nested-metadata-does-not-become-a-hidden-execution-channel"
     "expression-arity-limit-is-closed-at-256-elements"
     "depth-boundary-is-enforced-not-just-recursion-safe"
     "node-budget-is-global-across-the-expression-tree"
     "reader-declarations-have-a-global-size-limit"
     "type-invalid-but-syntactically-valid-expressions-remain-unproved"
     "reports-cannot-be-submitted-as-declarations-or-self-certify"}
   "gesso.assurance.rule-type-test"
   #{"type-check-is-descriptive-not-proof-or-runtime-admission"
     "all-supported-boolean-operators-and-comparisons"
     "top-level-expression-must-be-nonnullable-boolean"
     "enum-domain-membership-and-equality"
     "finite-enum-domains-reject-out-of-domain-expressions"
     "nominal-equality-refuses-unrelated-enumerations"
     "unequal-primitive-types-and-nonnumeric-ordering-rejected"
     "optional-field-requires-a-dominating-presence-test"
     "optional-and-nullable-are-independent-contracts"
     "boolean-fields-cannot-be-used-implicitly-as-nil-safe"
     "type-footprint-must-match-declared-reader-footprint"
     "malformed-type-descriptors-rejected"
     "declarative-type-maps-must-be-plain-and-metadata-free"
     "unsupported-syntax-is-not-accepted-by-typing"
     "repeated-descriptions-remain-identical-and-unadmitted"
     "many-big-integer-literals-stay-in-mathematical-integer-domain"}
   "gesso.assurance.rule-eval-test"
   #{"report-is-a-copyable-observation-not-an-admission-or-proof"
     "closed-boolean-operator-truth-tables"
     "equality-and-inequality-obey-declared-types"
     "exact-integer-order-truth-tables"
     "binding-integer-comparisons-are-exact-across-long-boundaries"
     "finite-membership-restricts-results"
     "nominal-enum-readers-validate-the-whole-runtime-domain"
     "present-is-presence-not-truthiness-or-non-nil"
     "guarded-optional-integer-handles-missing-and-present-nil"
     "guarded-or-evaluates-the-right-branch-only-when-present"
     "guarded-implication-does-not-read-missing-fields"
     "nullable-required-field-can-be-refined-before-order-comparison"
     "incorrect-guard-order-is-rejected-at-type-check-time"
     "unguarded-nullable-ordering-is-rejected"
     "runtime-bindings-exactly-match-the-declared-reader-footprint"
     "each-supported-nominal-runtime-type-is-checked"
     "nonplain-binding-maps-cannot-run-comparators-or-custom-accessors"
     "metadata-is-not-proof-and-cannot-enter-bindings"
     "arbitrary-functions-and-unsupported-binding-values-never-execute"
     "unsupported-numeric-values-are-rejected-instead-of-coerced"
     "oversized-binding-scalars-fail-closed"
     "wrong-declarations-recheck-syntax-and-types-before-evaluation"
     "valid-composition-of-enum-membership-and-integer-guard"
     "pure-evaluation-does-not-claim-snapshot-or-transaction-correspondence"
     "original-result-retains-accepted-vector-representations"}
   "gesso.assurance.rule-use-sites-test"
   #{"original-syntax-operand-paths"
     "catalog-retains-write-targets-and-frames-separately"
     "generic-inventory-retains-read-assignment-and-empty-frame"
     "supported-operator-witnesses-cross-original-checking-boundaries"}
   "gesso.assurance.example.original-rule-requirements-test"
   #{"original-predicates-cannot-disappear-before-preparation"
     "original-reader-use-sites-cannot-disappear-before-preparation"
     "original-value-use-sites-cannot-disappear-before-preparation"
     "selected-predicate-structure-retains-value-bindings-and-connectives"
     "selected-total-conjunctions-do-not-require-incidental-source-order"
     "selected-type-domains-and-frame-fields-cannot-change-before-preparation"
     "claim-description-and-browser-use-the-selected-original-rule-floor"
     "selected-operation-subject-interfaces-cannot-disappear-or-name-a-sibling"}})

(defn test-ids [inventory]
  (into #{} (for [[ns-name names] inventory, test-name names]
              (str ns-name "/" test-name))))

(def required-test-ids (test-ids required-tests))

(defn- passed-test? [row]
  (and (map? row) (= #{:test :pass :fail :error} (set (keys row)))
       (= 1 (:test row)) (pos-int? (:pass row))
       (= 0 (:fail row) (:error row))))

(defn complete-tests? [ids results]
  (and (map? results) (= ids (set (keys results)))
       (every? passed-test? (vals results))))

(defn complete-report? [report]
  (and (map? report)
       (= #{:scope :tests} (set (keys report)))
       (= :reviewed-rule-reader-regressions-v1 (:scope report))
       (complete-tests? required-test-ids (:tests report))))

(defn report! [results]
  (let [report {:scope :reviewed-rule-reader-regressions-v1 :tests results}]
    (when-not (complete-report? report)
      (throw (ex-info "Incomplete or unsuccessful rule-reader regressions."
                      {:error/type ::invalid-observation})))
    report))
