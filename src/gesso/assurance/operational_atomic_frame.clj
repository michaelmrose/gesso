(ns gesso.assurance.operational-atomic-frame
  "Bounded original guarded prestate and complete frame floor for packet 15."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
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
   #{"original-invariants-are-consumed-at-actual-reservation-write"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-atomic-frame-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
