(ns gesso.assurance.claim-generation-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]))

(deftest outstanding-claim-crosses-compatible-owner
  ;; An external artifact can be a fresh advanced build; the default ordinary
  ;; JVM lane uses the existing opaque recorded-artifact fixture instead.
  (binding [recovery/*source-owned-claim-artifact* (System/getenv "GESSO_CLAIM_GENERATION_ARTIFACT")
            recovery/*source-owned-claim-response-loss* true
            recovery/*source-owned-claim-compatible-generation* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest unresolved-recovery-crosses-original-origin-without-browser-credit
  (binding [recovery/*source-owned-claim-artifact* (System/getenv "GESSO_CLAIM_GENERATION_ARTIFACT")
            recovery/*source-owned-claim-unresolved-reload* :http
            recovery/*source-owned-claim-compatible-generation* true]
    (recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
