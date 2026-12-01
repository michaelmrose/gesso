(ns gesso.assurance.operational-browser-inventory
  "Selected browser matrix observations, not proof of browser refinement."
  (:require [gesso.assurance.example.claim-browser-matrix-observation :as matrix]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-startup-observation :as startup]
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

(defn pending-required-report []
  {:scope :selected-claim-browser-pending-reload
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :host :chromium :compilation :fresh-advanced
   :held-command :observed :unchanged-server-cut :observed
   :settled-command :observed :stable-helper-shell :observed
   :settled-reload :observed :duplicate-command :not-observed
   :unresolved-command-reload :unobserved :full-continuity :not-established
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare-pending!
  "Require the separate held-command history and settled reload. The host
   assertions and captured retained transaction must agree with the browser
   command. This is not recovery of a command unresolved at reload."
  [built verified {:keys [passed? facts]}]
  (let [original (requirements/describe! (model/model-source))
        binding (assoc original :artifact-binding {:receipt built})
        {:keys [startup command pending-reload]} facts
        {:keys [before held settled stable-shell? reload http-status]} pending-reload
        target (get-in original [:requirements :claim/reader :target-id])
        initial {:target target :status "open" :helper "unassigned" :active 0 :controls 1}
        final {:target target :status "claimed" :helper "helper-1" :active 0 :controls 0}]
    (when-not (and (true? passed?) (= #{:startup :command :pending-reload} (set (keys facts)))
                   (build/receipt? built) (= built verified (:receipt startup))
                   (startup/matches? binding startup)
                   (command/browser-single-matches? binding command)
                   (= #{:before :held :settled :stable-shell? :reload :command :http-status}
                      (set (keys pending-reload)))
                   (= (:commands command) [(:command pending-reload)]) (= 200 http-status)
                   (= initial before)
                   (= #{:snapshot :posts :responses :server :stable-shell?} (set (keys held)))
                   (= (assoc initial :status "pending" :active 1)
                      (assoc (:snapshot held) :controls 1))
                   (contains? #{0 1} (get-in held [:snapshot :controls]))
                   (= 1 (:posts held)) (= 0 (:responses held))
                   (= {:unreleased? true :invocation-count 1 :history-unchanged? true
                       :requests (:before command) :assignments [] :commands []} (:server held))
                   (true? (:stable-shell? held)) (true? stable-shell?)
                   (= final settled)
                   (= {:status 200 :snapshot final :posts 1 :responses 1
                       :fresh-document? true :asset-statuses [200] :asset-matches? true} reload))
      (throw (ex-info "Selected fresh pending/reload browser observation incomplete or mismatched."
                      {:error/type ::invalid-pending-observation})))
    (assoc (pending-required-report) :artifact (:artifact built) :counts (:counts startup))))
