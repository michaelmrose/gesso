(ns gesso.assurance.reference-mapped-host-claim-reader-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]))

(deftest source-owned-claim-reader-receives-advisory
  (binding [recovery/*source-owned-claim-advisory* true
            recovery/*source-owned-claim-reader-scope-controls* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-reader-explicit-refresh
  (binding [recovery/*source-owned-claim-advisory* :refresh]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-recovers-before-interest-registration
  (binding [recovery/*source-owned-claim-advisory* :late-interest]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-reader-reconnects-after-publication
  (binding [recovery/*source-owned-claim-advisory* :reconnect]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-refuses-revoked-reader-response
  (binding [recovery/*source-owned-claim-advisory* :revoked-refresh]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest source-owned-claim-reader-rejects-obsolete-response-across-refreshes
  (binding [recovery/*source-owned-claim-advisory* :ordered-refresh]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
