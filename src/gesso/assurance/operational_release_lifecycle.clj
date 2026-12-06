(ns gesso.assurance.operational-release-lifecycle
  "Selected physical installation, activation fencing and retained rollback (37)."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.assurance.example.claim-release-admission-test"
   #{"exact-admitted-installation-preserves-retained-state"
     "issuer-requalifies-at-actual-activation"
     "interrupted-admitted-activation-retires-and-retries"
     "interrupted-admitted-cleanup-fences-successor-until-drained"}
   "gesso.assurance.reference-mapped-host-claim-command-test"
   #{"source-owned-claim-rolls-back-failed-candidate-with-retained-command"
     "source-owned-claim-fences-retained-worker-effect-after-rollback"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [binding report]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-release-lifecycle-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
