(ns gesso.assurance.example.claim-browser
  "Physical realization of the selected Claim browser plan."
  (:require [gesso.live.browser.recovery-checkpoint :as checkpoint]
            [gesso.live.browser.runtime :as runtime]))

(def recovery-slot "gesso.example.claim.unresolved.v1")

(defn- notice! [visible?]
  (when-let [notice (.getElementById js/document "claim-recovery-status")]
    (set! (.-hidden notice) (not visible?))))

(defn- restore-notice! []
  ;; A denied or corrupt storage read is not proof of resolution. Do not
  ;; project the stored command into the authoritative request fragment.
  (when (exists? js/document)
    (notice! (try (some? (checkpoint/read-command js/sessionStorage recovery-slot))
                  (catch :default _ true)))))

(def realization-options
  ;; The selected application loads this realization through a deferred script
  ;; after its document (including the separate recovery notice) exists.
  (do
    (restore-notice!)
    {:optimistic-htmx-options
     {:record-handoff! (fn [command]
                         (checkpoint/record-handoff! js/sessionStorage recovery-slot command)
                         (notice! true)
                         nil)
      :record-settlement! (fn [command settlement]
                            ;; Generic protocol failures and authorization
                            ;; refusals are not evidence of a durable outcome.
                            (when (and (case (:resolution settlement)
                                         (:confirmed :reconciled :already-incorporated)
                                         (= :request/claimed (:outcome settlement))
                                         :rejected (= :request/not-claimable (:outcome settlement))
                                         false)
                                       (checkpoint/record-settlement! js/sessionStorage recovery-slot command settlement))
                              (notice! false)))}
     :optimistic-options
     {:project-provisional (fn [_] {:status :pending})
      :render-provisional (fn [{:keys [target]}]
                            (when-let [status (.querySelector target "[data-field='status']")]
                              (set! (.-textContent status) "pending"))
                            nil)
      :refresh-authority (fn [{:keys [target-id]}]
                           (when-let [active (runtime/default-runtime)]
                             (runtime/notify-fragment! active target-id))
                           nil)}}))
