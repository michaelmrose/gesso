(ns gesso.assurance.example.claim-qualification
  "Reproducible selected cold-start pair. A diagnostic observation report,
   never a certificate, admission, or substitute for Chromium qualification."
  (:require [clojure.test :as t]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

(def report startup/report)

(defn qualify! [artifact-path]
  (let [original (requirements/describe! (model/model-source))
        receipt (build/verify-generated-artifact!
                 (entrypoint/compile-browser-assembly! (boot/browser-declaration)) artifact-path)
        counts (ref t/*initial-report-counters*) events (atom [])]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-qualification-events* events]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (let [result (report original receipt @counts @events)
          facts {:receipt receipt :counts @counts :events @events}]
      (when (= :passed (:selected-http-startup result))
        (controls/emit! :claim-job/startup :claim-control/current-installation
                        :boundary/pre-traffic-check :accepted facts)
        (controls/emit! :claim-job/startup :claim-control/wrong-initializer
                        :boundary/pre-traffic-check :refused facts))
      result)))

(defn -main [& [artifact-path]]
  (when-not artifact-path (throw (ex-info "Supply a built artifact and adjacent receipt." {})))
  (let [result (qualify! artifact-path)]
    (prn result)
    (shutdown-agents)
    (System/exit (if (= :passed (:selected-http-startup result)) 0 1))))
