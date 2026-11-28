(ns gesso.assurance.example.claim-browser
  "Physical realization of the selected Claim browser plan."
  (:require [gesso.live.browser.runtime :as runtime]))

(def realization-options
  {:optimistic-options
   {:project-provisional (fn [_] {:status :pending})
    :render-provisional (fn [{:keys [target]}]
                          (when-let [status (.querySelector target "[data-field='status']")]
                            (set! (.-textContent status) "pending"))
                          nil)
    :refresh-authority (fn [{:keys [target-id]}]
                         (when-let [active (runtime/default-runtime)]
                           (runtime/notify-fragment! active target-id))
                         nil)}})
