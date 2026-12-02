(ns gesso.assurance.example.reservation-view
  "Source-derived Reservation affordances. Rendered eligibility is not
   authority; the installed command boundary must reread and authorize."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.rule-eval :as rule]
            [gesso.live.ui :as ui]))

(defn operation-control
  "Use the original typed guard over a caller-supplied view projection and
   an explicitly authorized operation. The slot ID is a transport locator,
   not a new input to the abstract business transition."
  [ctx operation {:keys [slot-id state permitted-operations basis csrf]}]
  (let [{:keys [catalog routes surface]} (reservation/describe!)
        {:keys [construction]} (first (filter #(= operation (:id %)) (:operations catalog)))
        {:keys [method path transport]} (get routes operation)]
    (when-not (and construction (= :post method) (= :htmx transport))
      (throw (ex-info "Reservation control has no original POST operation."
                      {:error/type ::unknown-operation :operation operation})))
    (when (and (set? permitted-operations) (contains? permitted-operations operation)
               (string? csrf) (not (str/blank? csrf))
               (let [guard (:guard construction)
                     types (select-keys (:state-types construction) (:readers guard))
                     bindings (select-keys state (:readers guard))]
                 (true? (:value (rule/require-original-result!
                                 guard types bindings (rule/evaluate-rule! guard types bindings))))))
      (when-not (and (string? slot-id) (re-matches #"[A-Za-z0-9_-]+" slot-id))
        (throw (ex-info "Reservation control requires a concrete slot ID."
                        {:error/type ::invalid-slot-id :operation operation})))
      (ui/post-button ctx
                      {:to path :label (str/capitalize (name operation)) :swap "none"
                       :choreo/op operation
                       :optimistic-binding {:arguments {(:argument-key surface) slot-id}
                                            :observed-basis basis
                                            :target-id (reservation/target-id slot-id)}
                       :button-attrs {:id (str (name operation) "-" (reservation/target-id slot-id))
                                      :hx-headers (json/write-str {"x-gesso-proving-csrf" csrf})}}))))
