(ns gesso.assurance.operational-live-acquisition
  "Bounded source, authorized acquisition and retirement floor for packet 28."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.live.source-test"
   #{"slow-indexed-or-broadcast-consumer-is-retired-before-unbounded-puts-test"}
   "gesso.live.outbox.http-test"
   #{"real-http-source-consumer-capacity-is-authorized-and-recovers-test"
     "disconnected-source-cleanup-recovers-without-closing-route-test"}
   "gesso.live.outbox.physical-slow-reader-test"
   #{"stalled-physical-reader-retires-source-and-releases-listener-after-abort"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-live-acquisition-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn aleph-gate-matched?
  "Consume the collector's reconstructed original Aleph gate. Its actual
   main runs the framework transport suite before the installed Claim control.
   This is not an authentication predicate for arbitrary gate maps."
  [binding profile combined]
  (let [job :claim-job/aleph
        control :claim-control/aleph-delivery
        row (get-in profile [:job-gates job])
        gate (get-in profile [:gates control])
        observation (:observation gate)]
    (and (= binding (:binding profile) (:binding observation))
         (= :selected-checks-passed-only (:status profile) (:status combined))
         (contains? (:required-job-ids profile) job)
         (contains? (:required-gates profile) control)
         (contains? (:required-claim-jobs combined) job)
         (contains? (:required-claim-controls combined) control)
         (not (contains? (:claim-job-blockers combined) job))
         (not (contains? (:claim-control-blockers combined) control))
         (= {:status :passed :lane :aleph :selected? true
             :correlation :correlated-exit :receipt-status :passed}
            (select-keys row [:status :lane :selected? :correlation :receipt-status]))
         (= :passed (:status gate)) (= :observed-match (:control-status gate))
         (= :tested (:evidence-class gate)) (true? (:contract-implemented? gate))
         (= #{job} (:original-jobs gate) (:selected-jobs gate))
         (= {:correlation :correlated-exit :receipt-status :passed}
            (get-in gate [:job-executions job]))
         (= job (:job-id observation)) (= control (:control-id observation))
         (= :boundary/live-acquisition (:boundary observation))
         (= :accepted (:outcome observation)))))
