(ns gesso.assurance.operational-submission
  "Original selected immutable submission and ingress controls for packet 14."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.assurance.reference-source-envelope-argument-test"
   #{"source-envelope-schema-and-all-writing-alternatives"
     "changed-source-and-envelope-reject"
     "recovery-guard-source-is-part-of-envelope-review"}
   "gesso.model.resolution-observation-test"
   #{"collector-submission-respects-the-installed-policy-test"}
   "gesso.assurance.example.physical-single-node-guard-correspondence-test"
   #{"actual-reservation-execution-refuses-frame-mutations-before-submission"}
   "gesso.assurance.reference-mapped-host-claim-command-test"
   #{"source-owned-claim-retires-in-flight-response-and-hands-off-work"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-immutable-submission-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
