(ns gesso.assurance.operational-construction
  "Bounded original public operation construction observations for packet 11."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

;; Reviewed original authoring and Reservation assembly regressions.
;; The Claim requirements job remains independently mandatory.
(def required-tests
  {"gesso.assurance.example.shared-authoring-test"
   #{"both-original-applications-use-the-same-authoring-entry"
     "shared-entry-rejects-incomplete-inventory-before-callbacks"
     "public-authoring-derives-and-enforces-sampled-affordances"
     "sampled-authoring-refuses-missing-original-affordances"
     "claim-sampled-authoring-refuses-missing-original-control"
     "public-construction-omissions-do-not-redefine-reservation"
     "final-claim-admission-retains-original-acquisition-routes"
     "final-admission-retains-original-operation-roles"
     "original-command-and-recovery-role-knowledge"
     "final-admission-retains-original-command-inventory"
     "final-source-admission-retains-original-sampled-affordances"
     "final-source-admission-retains-original-reader-semantics"}
   "gesso.assurance.example.reservation-assembly-test"
   #{"original-reservation-through-public-application-assembly"
     "omission-does-not-redefine-original-inventory"
     "malformed-source-and-invalid-products-fail-closed"
     "original-deployment-callbacks-must-survive-preparation"
     "original-reader-publication-and-routes-must-survive-preparation"
     "final-preparation-retains-original-deployment-callbacks"
     "selected-reader-requires-original-response-serializer"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report source-id]
  (and (map? report)
       (= #{:scope :source-fingerprint :tests} (set (keys report)))
       (= :reviewed-public-operation-construction-v1 (:scope report))
       (string? source-id) (= source-id (:source-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
