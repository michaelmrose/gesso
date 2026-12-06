(ns gesso.assurance.operational-installed-adoption
  "Bounded original installed handler, route, executor and source floor (31)."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.assurance.operational-installation-inventory-test"
   #{"actual-claim-owner-inventory-and-omission"
     "selected-claim-refuses-substituted-source-before-durable-writes"
     "selected-claim-refuses-substituted-acquisition-bindings"
     "selected-claim-refuses-foreign-settlement-projectors-before-acquisition"}
   "gesso.assurance.proof.checked-biff-host-adoption-test"
   #{"actual-adopted-handler-dispatches-one-certified-route-once"
     "later-module-replacement-invalidates-final-system-slot"}
   "gesso.assurance.proof.xtdb-gateway-biff-source-backed-target-request-test"
   #{"source-backed-unbounded-real-biff-writes-match-distinct-targets"
     "source-backed-rejects-wrong-physical-document-before-write"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-installed-adoption-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
