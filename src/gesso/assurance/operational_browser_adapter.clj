(ns gesso.assurance.operational-browser-adapter
  "Reviewed pure browser adapter regression floor for Operational packet 22."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

;; Fixed identities cover the original normalized event/effect vocabulary,
;; generation-owned execution, requests, timers, continuity and canonical
;; acquisition, generated adverse orderings, and bounded semantic refinement.
;; This is a selected JVM observation, not a universal refinement theorem.
(def required-tests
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
     "proof-checker-classification-is-explicit-test"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-pure-browser-adapter-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
