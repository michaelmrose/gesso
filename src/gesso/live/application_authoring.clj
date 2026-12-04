(ns gesso.live.application-authoring
  "Compose a source-owned optimistic application and its Live reader. The
   application supplies its own operation inventory, policy and rendering;
   the existing preflights remain the enforcing construction boundaries."
  (:require [clojure.set :as set]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.application-preflight :as application]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.model :as live-model]
            [gesso.live.operation-acquisition-preflight :as operation-acquisition]
            [gesso.live.optimistic.capability :as capability]
            [gesso.live.optimistic.execution-preflight :as execution]
            [gesso.live.optimistic.preflight :as operations]
            [gesso.live.optimistic.route-preflight :as route]
            [gesso.live.optimistic.server :as server]))

(defn prepare-backbone!
  "Prepare one declared Live reader and its optimistic operations. Supply
   the original required operation set, not a set inferred from executors.
   The live declaration function receives the derived browser capabilities.
   Application-specific source correspondence and physical execution remain
   the responsibility of the source owner and installed enforcing boundary."
  [{:keys [name operation-ids browser-declaration operation-options routes
           principal-fn live-declaration fragment fragment-route stream-route]}]
  (when-not (and (qualified-keyword? name) (set? operation-ids) (seq operation-ids)
                 (= operation-ids (set (keys operation-options))
                    (set (keys routes)) (:required-plan-keys browser-declaration)
                    (set (keys (:plans browser-declaration))))
                 (every? (fn [[op options]] (= op (:operation options))) operation-options)
                 (fn? principal-fn) (fn? live-declaration))
    (throw (ex-info "Authoring inputs do not cover the declared operation inventory."
                    {:error/type ::invalid-inventory :operation-ids operation-ids})))
  (let [named #(keyword (namespace name) (str (clojure.core/name name) "-" %))
        browser (entrypoint/compile-browser-assembly! browser-declaration)
        caps (capability/operation-capabilities (get-in browser [:plan-registry :plans]))
        trusted (into {} (map (fn [[op options]] [op (server/operation options)])) operation-options)
        ops (operations/require-operation-assembly!
             {:name (named "operations") :browser-assembly browser
              :operation-capabilities caps :server-operations trusted})
        routed (route/require-route-assembly!
                {:name (named "routes") :operation-assembly ops
                 :route-capabilities
                 (into {} (map (fn [[op {:keys [method path transport]}]]
                                 [op (route/route-capability {:operation op :method method :path path
                                                             :transports #{transport}})])) routes)})
        prepared-server (server/server {:principal-fn principal-fn :operations trusted})
        exec (execution/require-execution-assembly!
              {:name (named "execution") :route-assembly routed :server prepared-server})
        compiled (live-model/compile-live-app (live-declaration caps))
        realization (acquisition/require-acquisition-realization!
                     {:name (named "reader") :live-app compiled :fragment fragment
                      :fragment-route (acquisition/fragment-route {:fragment fragment :path fragment-route})
                      :stream-route (acquisition/stream-route {:fragment fragment :path stream-route})})
        reads (acquisition/require-acquisition-assembly!
               {:name (named "acquisition") :live-app compiled :realizations {fragment realization}})
        backbone (operation-acquisition/require-operation-acquisition-assembly!
                  {:name (named "backbone") :execution-assembly exec :acquisition-assembly reads})]
    {:browser browser :capabilities caps :compiled compiled :backbone backbone
     :prepared-server prepared-server}))

(defn require-application!
  "Bind the prepared backbone to the selected application and current artifact."
  [application-id backbone artifact-path]
  (application/require-application-assembly!
   {:name application-id :operation-acquisition-assembly backbone
    :browser-artifact-path artifact-path}))

(defn require-authored-application!
  "Finish a prepared application using its derived browser capabilities.
   Optional :render-surfaces is a trusted author callback receiving those
   capabilities and returning named Hiccup snapshots. The canonical
   application preflight derives the affordance checks from the snapshots;
   a source-owned :required-sampled-affordances set of [surface operation]
   pairs can require a minimum within supplied samples. Neither the minimum
   nor its satisfaction establishes complete surface enumeration. No samples
   remains the existing diagnostic-only path; no executor is invoked."
  [application-id {:keys [backbone capabilities required-sampled-affordances]}
   {:keys [artifact-path render-surfaces] :as options}]
  (when (and (contains? options :render-surfaces) (not (fn? render-surfaces)))
    (throw (ex-info "Authoring :render-surfaces must be a function."
                    {:error/type ::invalid-render-surfaces :application-id application-id})))
  (if (contains? options :render-surfaces)
    (let [assembly (application/require-application-assembly!
                    {:name application-id :operation-acquisition-assembly backbone
                     :browser-artifact-path artifact-path :rendered-surfaces (render-surfaces capabilities)})]
      (when (seq required-sampled-affordances)
        (let [observed (into #{} (map (juxt :surface :operation))
                             (:affordances (application/explain assembly)))
              missing (set/difference required-sampled-affordances observed)]
          (when (seq missing)
            (throw (ex-info "Authored samples omit required semantic affordances."
                            {:error/type ::incomplete-sampled-affordances
                             :application-id application-id :missing missing
                             :required required-sampled-affordances :observed observed})))))
      assembly)
    (require-application! application-id backbone artifact-path)))

(defn original-route-inventory
  "Derive the required command and acquisition edges from original source,
   independently of the prepared operation and route registries."
  [app commands {:keys [fragment fragment-route stream-route]}]
  (into {[app :fragment-route fragment]
         (select-keys (acquisition/fragment-route {:fragment fragment :path fragment-route})
                      [:method :path :boundary])
         [app :stream-route fragment]
         (select-keys (acquisition/stream-route {:fragment fragment :path stream-route})
                      [:method :path :boundary])}
        (for [[op route] commands] [[app :command-route op] [route]])))

(defn compare-route-inventory!
  "Compare original required edges with a current closed backbone. Preserve
   multiplicity of command routes. This describes construction, not actual
   HTTP listener or exhaustive source coverage."
  [app required prepared]
  (let [current? (operation-acquisition/operation-acquisition-assembly? prepared)
        observed (if current?
                   (merge
                    (reduce (fn [rows {:keys [operation method path required-transport]}]
                              (update rows [app :command-route operation] (fnil conj [])
                                      {:method method :path path :transport required-transport}))
                            {} (vals (get-in prepared [:execution-assembly :route-assembly :routes])))
                    (into {} (for [[fragment realization] (get-in prepared [:acquisition-assembly :realizations])
                                   kind [:fragment-route :stream-route]]
                               [[app kind fragment] (select-keys (get realization kind) [:method :path :boundary])])))
                   {})
        r (set (keys required)) o (set (keys observed))
        missing (set/difference r o) unexpected (set/difference o r)
        mismatched (into #{} (remove #(= (get required %) (get observed %))) (set/intersection r o))]
    {:application app :required-routes required :observed-routes observed
     :prepared-assembly (if current? :current :invalid-or-unavailable)
     :missing missing :unexpected unexpected :mismatched mismatched
     :status (if (and current? (seq required) (= required observed))
               :description-matched :incomplete-or-mismatched)}))

(defn require-source-application!
  "Finish a selected application against independently supplied original
   route, role and command requirements, before rendering or admitting the
   backbone. The source owner supplies the floor and its reader check, not
   the candidate or caller options."
  [app required required-roles required-commands required-sampled-affordances
   require-source-reader! prepared options]
  (let [report (compare-route-inventory! app required (:backbone prepared))]
    (when-not (= :description-matched (:status report))
      (throw (ex-info "Prepared application differs from its original route inventory."
                      (assoc report :error/type ::original-route-mismatch))))
    (let [operations (get-in prepared [:backbone :execution-assembly :server :operations])
          observed (into {} (map (fn [[op entry]]
                                  [op (select-keys entry [:browser-role :authority-role])])) operations)
          mismatched (into #{} (remove #(= (get required-roles %) (get observed %)))
                           (set/union (set (keys required-roles)) (set (keys observed))))]
      (when (or (empty? required-roles) (seq mismatched))
        (throw (ex-info "Prepared application differs from its original operation roles."
                        {:error/type ::original-role-mismatch :application app
                         :required-roles required-roles :observed-roles observed
                         :mismatched mismatched}))))
    (let [execution (get-in prepared [:backbone :execution-assembly])
          operations (get-in execution [:server :operations])
          assembly (get-in execution [:route-assembly :operation-assembly])
          browser-plans (get-in assembly [:browser-assembly :plan-registry :plans])
          observed (into {} (for [[op {:keys [browser-role authority-role authority-plan name published-change-topics]}] operations
                                  :let [plan-key (get-in assembly [:operations op :plan-key])]]
                              [op {:plan-key plan-key :name name
                                   :published-change-topics published-change-topics
                                   :plans {browser-role (get browser-plans plan-key)
                                           authority-role authority-plan}}]))
          expected (into {} (map (fn [[op command]] [op (assoc command :plan-key op)])) required-commands)
          mismatched (into #{} (remove #(= (get expected %) (get observed %)))
                           (set/union (set (keys expected)) (set (keys observed))))]
      (when (or (empty? expected) (seq mismatched)
                (not= (set (keys expected)) (set (keys browser-plans))))
        (throw (ex-info "Prepared application differs from its original command inventory."
                        {:error/type ::original-command-mismatch :application app
                         :mismatched mismatched :required-plan-keys (set (keys expected))
                         :observed-plan-keys (set (keys browser-plans))}))))
    ;; Recheck the source-owned reader on the final backbone, before rendering.
    (require-source-reader! prepared)
    ;; Retain the original sampled affordance floor, not the intermediate
    ;; product's copy. The generic authoring path still supports smaller apps.
    (require-authored-application! app
      (assoc prepared :required-sampled-affordances required-sampled-affordances)
      options)))
