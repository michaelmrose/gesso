(ns gesso.assurance.operational-worker-recovery
  "Bounded original outbox reclaim and receipt reconciliation floor for packet 27."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

;; Require physical CAS races, receipt checks, explicit redelivery after
;; interruption and cold concrete-host restart independently.
(def required-tests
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
   #{"concrete-host-crash-reclaim-and-terminal-reopen-across-jvms-test"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-outbox-worker-recovery-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
