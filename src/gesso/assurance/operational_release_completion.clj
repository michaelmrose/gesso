(ns gesso.assurance.operational-release-completion
  "Selected continuation, retirement and completion regression floor (39).
   Candidate readiness is not a completed production release."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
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
   #{"independent-completion-requires-current-activated-owner"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [binding report]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-release-completion-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
