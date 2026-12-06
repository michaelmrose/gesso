(ns downstream.note-browser)

(def realization-options
  {:optimistic-options
   {:project-provisional (fn [_] {:status :pending})
    :render-provisional (fn [{:keys [target]}]
                          (when-let [status (.querySelector target "span")]
                            (set! (.-textContent status) "pending"))
                          nil)}})
