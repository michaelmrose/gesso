(ns gesso.assurance.operational-test-floors
  "Original run-bound selected regression inventories. A matching report is
   bounded evidence, not admission or proof. Scope selects a fixed floor;
   offered reports cannot define their own required test identities."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def ^:private floors
  {:reviewed-atomic-frame-v1
   {"gesso.model.mapped-projection-test"
      #{"complete-document-frame-rejects-hidden-mutations"
        "framed-admission-binds-guards-to-consumed-preparation"
        "full-mapped-prefix-guards-empty-and-occupied-journal-slots"}
      "gesso.assurance.reference-mapped-retained-prestate-test"
      #{"match-prepared-rows-at-selected-transaction-valid-instant"}
      "gesso.assurance.example.physical-single-node-outcome-correspondence-test"
      #{"physical-frame-modification-prevents-poststate-agreement"}
      "gesso.assurance.example.physical-single-node-concurrency-test"
      #{"foreign-write-before-submission-invalidates-both-guarded-plans"}
      "gesso.assurance.example.physical-single-node-guard-correspondence-test"
      #{"original-invariants-are-consumed-at-actual-reservation-write"}}

   :reviewed-mapped-backend-commitment-v1
   {"gesso.model.mapped-projection-test"
      #{"selected-publication-executor-submits-the-framed-canonical-plan"}}

   :reviewed-pure-browser-adapter-v1
   {"gesso.live.browser.adapter-test"
      #{"initial-state-satisfies-declared-invariants-test"
        "adapter-event-vocabulary-is-closed-test"
        "diagnostics-are-explicitly-removable-from-semantic-effects-test"
        "execution-start-exposes-machine-local-boundary-test"
        "duplicate-active-execution-start-fails-closed-test"
        "target-owner-replacement-semantically-retires-old-execution-first-test"
        "same-execution-id-replacement-allocates-new-generation-and-rejects-old-callback-test"
        "local-effect-generations-prevent-replay-into-later-boundary-test"
        "local-completion-retires-terminal-execution-and-releases-target-test"
        "browser-authoritative-boundary-fails-closed-test"
        "optimistic-start-awaits-derived-provisional-before-install-and-timeout-test"
        "optimistic-start-requires-one-logical-target-test"
        "optimistic-start-rejects-precomputed-provisional-input-test"
        "optimistic-derived-provisional-must-be-a-map-test"
        "optimistic-settlement-cancels-timeout-and-is-idempotent-only-for-identical-observation-test"
        "successful-optimistic-completion-awaits-authority-test"
        "rejected-and-failed-settlements-use-adapter-owned-rollback-policy-test"
        "current-timeout-retires-optimistic-execution-without-redundant-cancel-test"
        "incompatible-protocol-retirement-uses-authority-reconstruction-policy-test"
        "stale-optimistic-timeout-is-powerless-test"
        "optimistic-network-failure-does-not-fabricate-trusted-settlement-test"
        "authoritative-supersession-wins-and-retires-old-optimistic-generation-test"
        "explicit-retirement-before-provisional-derivation-needs-no-physical-finish-test"
        "explicit-retirement-releases-established-optimistic-ownership-without-rollback-test"
        "replacing-target-retires-old-optimistic-scope-before-new-derivation-test"
        "replacing-same-execution-id-allocates-fresh-awaiting-provisional-generation-test"
        "send-selection-and-transport-completion-are-separate-generations-test"
        "transport-failure-does-not-fabricate-choreo-send-test"
        "stale-transport-success-cannot-complete-a-retried-send-test"
        "consumed-physical-message-id-cannot-satisfy-later-identical-receive-test"
        "rejected-early-physical-message-id-is-consumed-and-cannot-be-replayed-later-test"
        "timer-replacement-cancels-old-generation-and-stale-fire-is-harmless-test"
        "current-timer-fire-resumes-machine-and-retires-execution-test"
        "explicit-execution-retirement-cancels-owned-timers-test"
        "advisory-debt-requires-an-explicit-idle-refresh-intent-test"
        "headerless-advisory-during-explicit-refresh-remains-uncovered-test"
        "first-invalidation-starts-one-fragment-refresh-test"
        "invalidations-during-one-request-coalesce-without-starting-another-request-test"
        "advisory-invalidation-during-request-queues-headerless-successor-test"
        "before-request-binds-one-physical-request-id-test"
        "stale-request-generation-is-cancelled-before-htmx-work-test"
        "later-htmx-phases-require-a-request-id-previously-accepted-by-before-request-test"
        "accepted-before-swap-captures-continuity-once-test"
        "first-authoritative-basis-installs-without-ordering-assumption-test"
        "distinct-authoritative-basis-requires-exact-progression-witness-test"
        "malformed-authoritative-candidate-fails-closed-test"
        "continuity-completion-is-generation-gated-test"
        "continuity-cannot-complete-before-restore-has-been-issued-test"
        "continuity-failure-retires-current-restoring-slot-test"
        "continuity-failure-is-generation-gated-test"
        "continuity-cannot-fail-before-restore-has-been-issued-test"
        "newer-fragment-swap-releases-older-continuity-before-capture-and-allow-test"
        "duplicate-before-swap-does-not-revoke-current-continuity-test"
        "rejected-newer-swap-does-not-revoke-existing-continuity-test"
        "fragment-retirement-releases-continuity-and-cancels-bound-request-test"
        "bound-request-ignores-duplicate-covered-canonical-requirement-test"
        "bound-request-queues-only-distinct-new-canonical-requirement-test"
        "duplicate-covered-authority-preserves-independently-queued-advisory-refresh-test"
        "failed-bound-request-preserves-unsatisfied-active-and-queued-canonical-requirements-test"
        "failed-bound-request-preserves-active-requirement-when-advisory-successor-was-queued-test"
        "failed-bound-request-without-queued-work-does-not-manufacture-retry-test"
        "transport-completion-requires-admitted-swap-to-discharge-debt-test"
        "terminal-transport-releases-only-abandoned-continuity-test"
        "queued-requirements-start-next-generation-after-current-request-finishes-test"
        "stale-after-request-cannot-retire-newer-request-generation-test"
        "steps-retains-event-effect-counterexample-trace-test"
        "explain-is-pure-compact-and-does-not-expose-machine-host-state-test"}
      "gesso.live.browser.adapter-property-test"
      #{"generated-adversarial-orderings-preserve-adapter-invariants-test"
        "generated-stale-execution-callbacks-are-semantic-noops-test"
        "generated-optimistic-terminal-noise-cannot-resurrect-retired-ownership-test"
        "generated-invalidation-bursts-remain-singleflight-and-bounded-test"
        "generated-bound-active-requirement-deduplicates-exact-reobservation-test"
        "generated-success-and-failure-preserve-exact-unsatisfied-requirements-test"
        "generated-authoritative-frontier-requires-explicit-exact-progression-test"
        "generated-terminal-local-completion-retires-all-execution-ownership-test"
        "generated-terminal-timer-completion-retires-execution-and-timer-test"
        "generated-stale-fragment-callbacks-cannot-retire-current-generation-test"}
      "gesso.live.browser.adapter-proof-test"
      #{"bounded-fragment-transition-system-preserves-coordination-invariants-test"
        "stale-generation-and-cross-execution-isolation-test"
        "authoritative-install-monotonicity-equivalence-class-matrix-test"
        "terminal-completion-revokes-semantic-ownership-before-cleanup-test"
        "adapter-machine-boundary-refinement-test"
        "proof-checker-classification-is-explicit-test"}}

   :reviewed-browser-settlement-v1
   {"gesso.live.browser.adapter-test"
      #{"optimistic-settlement-cancels-timeout-and-is-idempotent-only-for-identical-observation-test"
        "successful-optimistic-completion-awaits-authority-test"
        "rejected-and-failed-settlements-use-adapter-owned-rollback-policy-test"
        "stale-optimistic-timeout-is-powerless-test"
        "optimistic-network-failure-does-not-fabricate-trusted-settlement-test"
        "authoritative-supersession-wins-and-retires-old-optimistic-generation-test"
        "replacing-target-retires-old-optimistic-scope-before-new-derivation-test"
        "continuity-completion-is-generation-gated-test"
        "continuity-failure-is-generation-gated-test"
        "newer-fragment-swap-releases-older-continuity-before-capture-and-allow-test"
        "failed-bound-request-preserves-unsatisfied-active-and-queued-canonical-requirements-test"
        "failed-bound-request-without-queued-work-does-not-manufacture-retry-test"}}

   :reviewed-host-lifecycle-v1
   {"gesso.live.outbox.biff-test"
      #{"checked-startup-undoes-completed-biff-modules-in-reverse-order-test"
        "checked-startup-blocked-unwind-retains-retryable-ownership-test"
        "partial-physical-xtdb-allocation-is-closed-on-start-error-test"
        "blocked-init-rollback-is-retryable-and-fences-previous-init-resources-test"
        "failed-registration-compensation-retains-retryable-cleanup-test"
        "interrupted-failed-registration-compensation-preserves-flag-test"
        "interrupted-native-provider-stop-preserves-retry-and-init-fence-test"}
      "gesso.live.outbox.host-test"
      #{"canonical-network-host-owns-actual-checked-listener-and-startup-fence"
        "canonical-network-startup-rolls-back-listener-on-worker-failure"
        "canonical-network-host-retains-providers-until-physical-writer-drains"
        "canonical-host-recovery-startup-failure-rolls-back-owned-resources"}
      "gesso.live.outbox.host-activation-failure-test"
      #{"partial-activation-failure-fences-traffic-and-retries-writer-cleanup"
        "private-activation-failure-fences-traffic-and-retries-writer-cleanup"}
      "gesso.assurance.release.fenced-biff-http-probe-shutdown-test"
      #{"private-probe-summary-must-not-deadlock-with-stop-drain"
        "ordinary-ring-request-summary-must-not-deadlock-with-stop-drain"}}

   :reviewed-installed-adoption-v1
   {"gesso.assurance.operational-installation-inventory-test"
      #{"actual-claim-owner-inventory-and-omission"
        "selected-claim-refuses-substituted-source-before-durable-writes"
        "selected-claim-refuses-substituted-acquisition-bindings"
        "selected-claim-refuses-foreign-settlement-projectors-before-acquisition"}
      "gesso.assurance.proof.checked-biff-host-adoption-test"
      #{"actual-adopted-handler-dispatches-one-certified-route-once"
        "later-module-replacement-invalidates-final-system-slot"}
      "gesso.assurance.proof.xtdb-gateway-biff-source-backed-target-request-test"
      #{"source-backed-unbounded-real-biff-writes-match-distinct-targets"
        "source-backed-rejects-wrong-physical-document-before-write"}}

   :reviewed-release-completion-v1
   {"gesso.assurance.release.traffic-fence-test"
      #{"continuation-registration-only-during-admitted-handler"
        "continuation-tokens-are-identity-scoped-and-once-only"
        "retention-cap-is-enforced-without-early-release"
        "retirement-with-registered-work-times-out-fail-closed-and-retries"
        "closing-with-pending-work-times-out-but-can-complete-later"
        "cross-thread-completion-unblocks-pending-retirement"
        "cross-thread-completion-unblocks-pending-closure"
        "rejecting-a-deferred-response-never-silently-releases-a-continuation"}
      "gesso.assurance.release.aleph-write-lease-test"
      #{"final-write-promise-must-settle-before-continuation-finishes"}
      "gesso.assurance.example.claim-completion-observation-test"
      #{"completion-reader-requires-provider-verified-progression"
        "completion-refuses-changes-during-observations"}
      "gesso.assurance.example.claim-release-admission-test"
      #{"independent-completion-requires-current-activated-owner"}}

   :reviewed-release-decisions-v1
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
      #{"candidate-rechecks-source-live-proof-and-emitted-artifact"}}

   :reviewed-release-lifecycle-v1
   {"gesso.assurance.example.claim-release-admission-test"
      #{"exact-admitted-installation-preserves-retained-state"
        "issuer-requalifies-at-actual-activation"
        "interrupted-admitted-activation-retires-and-retries"
        "interrupted-admitted-cleanup-fences-successor-until-drained"}
      "gesso.assurance.reference-mapped-host-claim-command-test"
      #{"source-owned-claim-rolls-back-failed-candidate-with-retained-command"
        "source-owned-claim-fences-retained-worker-effect-after-rollback"}}

   :reviewed-request-authority-v1
   {"gesso.assurance.example.claim-deployment-principal-test"
      #{"installed-principal-issuer-governs-command-and-private-acquisition"}
      "gesso.assurance.example.claim-deployment-binding-test"
      #{"selected-claim-retains-original-deployment-execution-callbacks"
        "selected-claim-retains-original-reader-callbacks"}
      "gesso.assurance.proof.xtdb-gateway-biff-parallel-request-context-test"
      #{"genuinely-simultaneous-requests-have-isolated-registrations"
        "substituted-host-adoption-is-rejected"
        "wrong-request-writer-path-is-rejected"}}

   :reviewed-immutable-submission-v1
   {"gesso.assurance.reference-source-envelope-argument-test"
      #{"source-envelope-schema-and-all-writing-alternatives"
        "changed-source-and-envelope-reject"
        "recovery-guard-source-is-part-of-envelope-review"}
      "gesso.model.resolution-observation-test"
      #{"collector-submission-respects-the-installed-policy-test"}
      "gesso.assurance.example.physical-single-node-guard-correspondence-test"
      #{"actual-reservation-execution-refuses-frame-mutations-before-submission"}
      "gesso.assurance.reference-mapped-host-claim-command-test"
      #{"source-owned-claim-retires-in-flight-response-and-hands-off-work"}}

   :reviewed-outbox-worker-recovery-v1
   {"gesso.live.outbox.worker-test"
      #{"physical-worker-acquires-pending-and-reclaims-expired-test"
        "stale-discovery-does-not-grant-a-second-worker-lease-test"}
      "gesso.live.outbox.acknowledgment-test"
      #{"physical-stale-worker-cannot-acknowledge-reclaimed-lease-test"
        "concurrent-acknowledgers-only-one-can-terminalize-test"}
      "gesso.live.outbox.reconciliation-test"
      #{"physical-recovery-observes-pending-lease-and-terminal-receipt-test"
        "real-cycle-interruption-reconciles-physically-recorded-receipt-test"}
      "gesso.live.outbox.resource-pressure-test"
      #{"interrupted-durable-worker-requires-explicit-lease-recovery"}
      "gesso.live.outbox.host-restart-test"
      #{"concrete-host-crash-reclaim-and-terminal-reopen-across-jvms-test"}}})

(defn required-tests [scope]
  (or (get floors scope)
      (throw (ex-info "Unknown original regression floor." {:scope scope}))))

(def ^:private test-identities
  (into {} (map (fn [[scope inventory]] [scope (readers/test-ids inventory)])) floors))

(defn required-test-ids [scope]
  (or (get test-identities scope)
      (throw (ex-info "Unknown original regression floor." {:scope scope}))))

(defn complete-report? [scope report binding]
  (and (contains? floors scope)
       (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= scope (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? (required-test-ids scope) (:tests report))))
