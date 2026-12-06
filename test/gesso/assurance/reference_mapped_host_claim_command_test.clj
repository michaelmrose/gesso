(ns gesso.assurance.reference-mapped-host-claim-command-test
  (:require [clojure.test :refer [deftest]]
            [gesso.choreo.identity :as identity]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.claim-rollback-fixture :as rollback]
            [gesso.assurance.example.claim-command-control-fixture :as controls]))

(deftest source-owned-claim-held-http-submission
  (binding [recovery/*source-owned-claim-pending* :http]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-recovers-cancelled-http-response
  (let [facts (atom {})]
    (binding [recovery/*source-owned-claim-response-loss* true
              recovery/*command-control-facts* facts]
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))
    (controls/verify! @facts false)))

(deftest source-owned-claim-recovers-cancelled-loser-response
  (binding [recovery/*source-owned-claim-compete* :http
            recovery/*source-owned-claim-response-loss* :loser]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-competing-http-sessions
  (let [facts (atom {})]
    (binding [recovery/*source-owned-claim-compete* :http
              recovery/*command-control-facts* facts]
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))
    (controls/verify! @facts true)))

(deftest source-owned-claim-competes-with-browser-realization-identities
  (let [allocate (fn [] {:command-id (identity/command-id (str (random-uuid)))
                         :execution-id (identity/execution-id (random-uuid))})]
    (binding [recovery/*source-owned-claim-compete* :http
              recovery/*source-owned-claim-http-identities* {:winner (allocate) :loser (allocate)}]
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))))

(deftest source-owned-claim-incompatible-wire-preserves-pending-command
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-incompatible-wire* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-rolls-back-failed-candidate-with-retained-command
  (binding [recovery/*source-owned-claim-artifact* (or recovery/*source-owned-claim-artifact*
                                                     (System/getenv "GESSO_CLAIM_GENERATION_ARTIFACT"))
            recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-rollback* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-retires-in-flight-response-and-hands-off-work
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-retirement* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-revoked-disclosure-after-response-loss
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-revoked-recovery* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-fences-retained-worker-effect-after-rollback
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-rollback* true]
    (rollback/with-late-effect!
     recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
