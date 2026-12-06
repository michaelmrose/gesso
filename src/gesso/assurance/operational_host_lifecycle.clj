(ns gesso.assurance.operational-host-lifecycle
  "Bounded original host startup, termination and compensation floor (09)."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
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
     "ordinary-ring-request-summary-must-not-deadlock-with-stop-drain"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-host-lifecycle-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
