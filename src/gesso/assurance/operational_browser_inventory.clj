(ns gesso.assurance.operational-browser-inventory
  "Selected browser matrix observations, not proof of browser refinement."
  (:require [gesso.assurance.example.claim-browser-matrix-observation :as matrix]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.browser.build :as build]))

(def job-id :operational-job/claim-browser)

(defn required-report []
  {:scope :selected-claim-browser-matrix
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :host :chromium :compilation :fresh-advanced
   :boundaries matrix/boundaries
   :competing-settlements :observed :explicit-refresh :observed
   :wrong-target :refused :stable-reader-shell :observed
   :pending-command :unobserved :reload-recovery :unobserved
   :full-continuity :not-established
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare!
  "Recheck the paired matrix against the freshly built and reverified receipt.
   Freshness is relative to the trusted build invocation, not receipt shape.
   Stable reader shell identity is not general focus/scroll/reload continuity."
  [built verified {:keys [passed? matched? report facts]}]
  (let [original (requirements/describe! (model/model-source))
        counts (get-in facts [:startup :counts])]
    (when-not (and (true? passed?) (true? matched?)
                   (build/receipt? built) (= built verified (get-in facts [:startup :receipt]))
                   (= :passed (:status report)) (= matrix/boundaries (:completed report))
                   (nil? (:first-missing-observation report)) (= counts (:counts report))
                   (matrix/matches? (assoc original :artifact-binding {:receipt built}) facts))
      (throw (ex-info "Selected fresh browser observation incomplete or mismatched."
                      {:error/type ::invalid-observation :report report})))
    (assoc (required-report) :artifact (:artifact built) :counts counts)))
