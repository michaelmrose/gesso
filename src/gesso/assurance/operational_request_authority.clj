(ns gesso.assurance.operational-request-authority
  "Original bounded request principal, context and handler adoption floor (10)."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.assurance.example.claim-deployment-principal-test"
   #{"installed-principal-issuer-governs-command-and-private-acquisition"}
   "gesso.assurance.example.claim-deployment-binding-test"
   #{"selected-claim-retains-original-deployment-execution-callbacks"
     "selected-claim-retains-original-reader-callbacks"}
   "gesso.assurance.proof.xtdb-gateway-biff-parallel-request-context-test"
   #{"genuinely-simultaneous-requests-have-isolated-registrations"
     "substituted-host-adoption-is-rejected"
     "wrong-request-writer-path-is-rejected"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-request-authority-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
