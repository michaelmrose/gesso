(ns gesso.assurance.operational-release-decisions
  "Original selected release decision and admission regression floor (35)."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.assurance.release.decision-test"
   #{"valid-evidence-has-no-release-or-application-authority"
     "all-phases-perform-fresh-observations-without-skipping-mandatory-gates"
     "malformed-options-reject-before-any-callback"
     "fixed-denominator-and-distinct-subjects-reject-invalid-intents"
     "gate-declarations-require-exact-fields-and-distinct-identities"
     "original-requirements-need-coverage-and-adversarial-controls"
     "missing-or-extra-original-source-inventory-blocks-every-phase"
     "unavailable-and-malformed-source-inventory-never-qualify"
     "a-nonpassing-gate-blocks-at-its-original-phase"
     "unexpected-status-or-passed-without-evidence-blocks"
     "forged-negative-evidence-is-rejected-field-by-field"
     "positive-evidence-may-not-silently-claim-an-adversarial-observation"
     "changing-subject-during-a-phase-invalidates-that-phase"
     "prior-phase-subject-loss-blocks-later-decisions"
     "conditional-proofs-stay-conditional-and-undeclared-premises-fail"
     "callback-exceptions-are-recorded-not-treated-as-green"
     "repeated-evaluations-do-not-reuse-a-historical-green-report"
     "final-subject-drift-cannot-borrow-historical-green-phase-rows"
     "partial-release-evidence-reobserves-acquired-subjects"
     "frozen-release-intent-refuses-reduced-or-weakened-retries"}
   "gesso.assurance.operational-review-test"
   #{"selected-release-gates-cannot-be-rebuilt-without-refusal"}
   "gesso.assurance.example.claim-release-admission-test"
   #{"managed-description-does-not-discharge-workspace-custody"
     "initial-issuance-observes-once-before-qualification"
     "refuse-candidate-drift-during-independent-qualification"}
   "gesso.assurance.example.claim-candidate-test"
   #{"candidate-rechecks-source-live-proof-and-emitted-artifact"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [binding report]
  (and (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-release-decisions-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
