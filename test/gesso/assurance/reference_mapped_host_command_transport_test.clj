(ns gesso.assurance.reference-mapped-host-command-transport-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.example.claim-command-control-fixture :as controls]))

(deftest assembled-stale-claim-invocation-boundary
  (recovery/check-assembled-recovery! false false true))

(deftest assembled-command-transport-recovers-lost-response
  (recovery/check-assembled-recovery! false false true true))

(deftest assembled-command-transport-replays-both-outcomes-without-submission
  (recovery/check-assembled-recovery! false false true false true))

(deftest assembled-command-transport-denies-changed-binding-without-submission
  (let [facts (atom {})]
    (binding [recovery/*command-control-facts* facts]
      (recovery/check-assembled-recovery! false false true false true true))
    (controls/verify-conflict! @facts)))

(deftest assembled-command-transport-denies-revoked-disclosure-without-submission
  (recovery/check-assembled-recovery! false false true false false false true))
