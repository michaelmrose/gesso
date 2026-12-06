(ns gesso.assurance.operational-browser-settlement
  "Bounded original optimistic settlement and continuity floor for packet 24."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

;; The physical Claim matrix and framework browser reports independently
;; cover selected DOM continuity and recovery. These adapter regressions
;; additionally observe the explicit semantic ownership transitions.
(def required-tests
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
     "failed-bound-request-without-queued-work-does-not-manufacture-retry-test"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-browser-settlement-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
