(ns gesso.assurance.example.reservation-view
  "Source-derived Reservation affordances. Rendered eligibility is not
   authority; the installed command boundary must reread and authorize."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.rule-eval :as rule]
            [gesso.http :as http]
            [gesso.live.core :as live]
            [gesso.live.outbox.http-route :as route]
            [gesso.live.outbox.managed-html :as managed-html]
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


(def page-uri "/reservation-observer")

(defn page-response
  "The selected initial document consumes the same compiled private reader
   as fragment acquisition. Pin admission and projection to one frontier;
   reauthorize on a fresh frontier after serialization before disclosing the
   document. This is a handoff check, not atomic with network delivery."
  [compiled request slot-id]
  (let [{:keys [fragment fragment-route stream-route]} reservation/surface
        scope (live/fragment-scope-name compiled fragment)
        selected-route {:transport-segments (route/route-segments page-uri)}
        selected-context #(route/selected-read-context selected-route request)
        allowed? #(live/authorized-for-scope? compiled % scope slot-id)
        denied {:status 403 :headers {"cache-control" "no-store"} :body "Denied"}]
    (if-let [selected (selected-context)]
      (if (allowed? selected)
        (try
          (let [node (managed-html/admit-content!
                      (live/render-fragment-node compiled selected fragment slot-id))
                panel (live/model-fragment-panel compiled fragment slot-id
                        {:fragment-url (str fragment-route "?scope=" slot-id)
                         :stream-url (str stream-route "?scope=" slot-id) :event "live-update"})
                response (http/html-response
                          [:html [:head [:meta {:charset "utf-8"}] [:title "Reservation example"]
                                  [:link {:rel "icon" :href "data:,"}]]
                           [:body (assoc panel 3 node)
                            [:script {:src "/reservation-assets/htmx.js"}]
                            [:script {:src "/reservation-assets/sse.js"}]
                            (ui/live-script {:src "/reservation-assets/runtime.js"})]])]
            (if-let [current (selected-context)]
              (if (allowed? current)
                (assoc-in response [:headers "cache-control"] "no-store")
                denied)
              denied))
          (catch clojure.lang.ExceptionInfo e
            (if (= ::managed-html/invalid-content (:error/type (ex-data e)))
              {:status 500 :headers {"cache-control" "no-store"
                                     "content-type" "text/plain; charset=utf-8"}
               :body "Invalid selected page content."}
              (throw e))))
        denied)
      denied)))
