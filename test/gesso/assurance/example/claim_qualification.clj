(ns gesso.assurance.example.claim-qualification
  "Reproducible selected cold-start pair. A diagnostic observation report,
   never a certificate, admission, or substitute for Chromium qualification."
  (:require [clojure.test :as t]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

(defn report [original receipt counts events]
  (let [artifact (:artifact receipt)
        fingerprint (:source-fingerprint original)
        [bad refused good served] events
        closed-probe {:ring-get 503 :ring-post 503 :http-get 503 :http-runtime 503
                      :actual-marker true}
        complete? (and (= 4 (count events))
                       (= [[:miswired :pre-traffic-check] [:miswired :startup-refusal]
                           [:valid :pre-traffic-check] [:valid :served-assets]]
                          (mapv (juxt :case :boundary) events))
                       (= fingerprint (:source-fingerprint bad) (:source-fingerprint good) (:source-fingerprint served))
                       (= artifact (:candidate-artifact bad) (:candidate-artifact good)
                          (get-in served [:assets "/claim-assets/runtime.js"]))
                       (= (assoc closed-probe :expected-marker false) (:probe bad))
                       (= (assoc closed-probe :expected-marker true) (:probe good))
                       (= (:expected-source-id bad) (:expected-source-id good) (:actual-source-id good))
                       (not= (:actual-source-id bad) (:expected-source-id bad))
                       (= {:reason :initializer-not-observed :ring-status 503 :listener-drained? true
                           :live-closed? true :worker-status :stopped}
                          (select-keys refused [:reason :ring-status :listener-drained? :live-closed? :worker-status]))
                       (= (get-in original [:requirements :claim/route :path]) (:route served))
                       (= :checked-before-request-admission (:activation served))
                       (= #{"/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"}
                          (set (keys (:assets served)))))
        passed? (and complete? (pos? (:test counts 0)) (pos? (:pass counts 0))
                     (zero? (+ (:fail counts 0) (:error counts 0))))]
    {:application-id (:application-id original) :source-fingerprint fingerprint
     :artifact artifact :manifest (:stamp receipt) :counts counts :observations events
     :observation-complete? (boolean complete?)
     :selected-http-startup (if passed? :passed :failed)
     :browser-requirements {:authorization :unobserved :submission :unobserved :competition :unobserved}
     :application-qualification :incomplete :authority :none :certificate :not-issued}))

(defn qualify! [artifact-path]
  (let [original (requirements/describe! (model/model-source))
        receipt (build/verify-generated-artifact!
                 (entrypoint/compile-browser-assembly! (boot/browser-declaration)) artifact-path)
        counts (ref t/*initial-report-counters*) events (atom [])]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-qualification-events* events]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (report original receipt @counts @events)))

(defn -main [& [artifact-path]]
  (when-not artifact-path (throw (ex-info "Supply a built artifact and adjacent receipt." {})))
  (let [result (qualify! artifact-path)]
    (prn result)
    (shutdown-agents)
    (System/exit (if (= :passed (:selected-http-startup result)) 0 1))))
