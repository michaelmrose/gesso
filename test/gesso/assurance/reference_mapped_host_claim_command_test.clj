(ns gesso.assurance.reference-mapped-host-claim-command-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]))

(deftest source-owned-claim-held-http-submission
  (binding [recovery/*source-owned-claim-pending* :http]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-recovers-cancelled-http-response
  (binding [recovery/*source-owned-claim-response-loss* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-recovers-cancelled-loser-response
  (binding [recovery/*source-owned-claim-compete* :http
            recovery/*source-owned-claim-response-loss* :loser]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-competing-http-sessions
  (binding [recovery/*source-owned-claim-compete* :http]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-incompatible-wire-preserves-pending-command
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-incompatible-wire* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-rolls-back-failed-candidate-with-retained-command
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-rollback* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-retires-in-flight-response-and-hands-off-work
  (binding [recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-retirement* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
