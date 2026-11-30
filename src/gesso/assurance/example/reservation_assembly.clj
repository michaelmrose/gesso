(ns gesso.assurance.example.reservation-assembly
  "Source-owned Reservation construction through Claim's public runtime
   assembly boundaries. Preparation is not installation or certification."
  (:require [clojure.set :as set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.subject :as subject]
            [gesso.choreo.project :as project]
            [gesso.http :as http]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.application-preflight :as application]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.model :as live-model]
            [gesso.live.operation-acquisition-preflight :as operation-acquisition]
            [gesso.live.optimistic.capability :as capability]
            [gesso.live.optimistic.choreo :as choreo]
            [gesso.live.optimistic.execution-preflight :as execution]
            [gesso.live.optimistic.preflight :as operations]
            [gesso.live.optimistic.route-preflight :as route]
            [gesso.live.optimistic.server :as server]))

(def application-id :example/reservation)
(def surface
  {:roles {:browser-role :browser :authority-role :authority}
   :publication-topic :gesso-proving-reservation
   :fragment :reservation-slot
   :target-prefix "reservation-slot-"
   :argument-key :slot-id
   :fragment-route "/__gesso_proving/live/fragment"
   :stream-route "/__gesso_proving/live/events"})

(defn describe!
  "Recompute requirements from the original typed catalog, not executors."
  []
  (let [catalog (pilot/reservation-catalog)
        ids (:declared-operation-ids (operation-set/check-operation-set! catalog))
        routes (into {} (map (fn [op]
                               [op {:method :post
                                    :path (str "/__gesso_proving/" (namespace op) "/" (name op))
                                    :transport :htmx}])) ids)
        identity (subject/describe-subject
                  {:kind :application :id application-id
                   :interface {:version 1 :catalog catalog :surface surface :routes routes}})]
    {:application-id application-id :catalog catalog :operation-ids ids
     :routes routes :surface surface :source-fingerprint (:fingerprint identity)
     :authority :none :certificate :not-issued}))

(defn- direct-options [op]
  (merge (:roles surface)
         {:operation op :name (keyword (namespace op) (str (name op) "-optimistic"))}))

(defn target-id [slot-id]
  (str (:target-prefix surface) slot-id))

(defn derive-command!
  "Project both roles from an original catalog operation, never from a
   supplied browser plan. The generic settlement branches are not business
   outcomes or evidence of actual settlement."
  [operation]
  (let [{:keys [operation-ids routes source-fingerprint]} (describe!)]
    (when-not (contains? operation-ids operation)
      (throw (ex-info "Unknown Reservation operation."
                      {:error/type ::unknown-operation :operation operation})))
    (let [verified (choreo/verified-command (direct-options operation))]
      {:operation operation :source-fingerprint source-fingerprint
       :route (get routes operation) :command (:choreography verified)
       :plans (project/project-all verified)})))

(defn require-command!
  "Reject missing or foreign projections, including independently verified
   smaller choreographies, relative to the original operation."
  [operation candidate]
  (let [expected (derive-command! operation)]
    (when-not (= expected candidate)
      (throw (ex-info "Reservation command differs from its source."
                      {:error/type ::command-mismatch :operation operation})))
    candidate))

(defn browser-declaration []
  (let [ids (:operation-ids (describe!))
        role (get-in surface [:roles :browser-role])]
    {:name :example/reservation-browser
     :plans (into {} (map (fn [op] [op (get-in (derive-command! op) [:plans role])])) ids)
     :required-plan-keys ids :browser-role role
     :optimistic? true :optimistic-htmx? true}))

(defn compare-prepared!
  "Compare a current execution product to original requirements. Even a
   valid smaller product is incomplete. Does not prove executor semantics."
  [prepared]
  (let [{:keys [operation-ids routes] :as original} (describe!)
        current? (execution/execution-assembly? prepared)
        actual (when current? (get-in prepared [:server :operations]))
        realizations (when current? (get-in prepared [:route-assembly :operation-assembly :operations]))
        installed-routes (when current? (vals (get-in prepared [:route-assembly :routes])))
        dispositions
        (into {} (map (fn [op]
                       (let [entry (get actual op) expected (get routes op)]
                         [op (cond
                               (not current?) :unobserved
                               (not (and entry (get realizations op))) :missing
                               (and (= (:roles surface) (select-keys entry [:browser-role :authority-role]))
                                    (= #{(:publication-topic surface)} (:published-change-topics entry))
                                    (some #(and (= op (:operation %))
                                                (= (:method expected) (:method %))
                                                (= (:path expected) (:path %))
                                                (= (:transport expected) (:required-transport %))) installed-routes)) :matched-prepared
                               :else :mismatch)])) operation-ids))]
    (assoc original :prepared-assembly (if current? :current :invalid-or-unavailable)
           :dispositions dispositions
           :missing (into #{} (keep (fn [[id status]] (when (= :missing status) id))) dispositions)
           :unexpected (set/difference (set (keys actual)) operation-ids)
           :status :diagnostic-only)))

(defn require-coverage! [prepared]
  (let [report (compare-prepared! prepared)]
    (when-not (and (empty? (:unexpected report))
                   (every? #{:matched-prepared} (vals (:dispositions report))))
      (throw (ex-info "Reservation assembly does not cover its original operations."
                      {:error/type ::incomplete-assembly :report report})))
    report))

(defn prepare-backbone!
  "Prepare the actual runtime backbone. Trusted deployment supplies the
   executors, principal and read/render callbacks; correspondence remains open."
  [{:keys [executors principal-fn authorized? query render]}]
  (let [{:keys [operation-ids routes]} (describe!)
        actual (when (map? executors) (set (keys executors)))]
    (when-not (and (map? executors) (= operation-ids actual)
                   (every? fn? (vals executors))
                   (every? fn? [principal-fn authorized? query render]))
      (throw (ex-info "Invalid Reservation preparation inputs."
                      {:error/type ::invalid-preparation
                       :missing (set/difference operation-ids (or actual #{}))
                       :unexpected (set/difference (or actual #{}) operation-ids)})))
    (let [browser (entrypoint/compile-browser-assembly! (browser-declaration))
          caps (capability/operation-capabilities (get-in browser [:plan-registry :plans]))
          trusted (into {} (map (fn [op]
                                 [op (server/operation
                                      (assoc (direct-options op) :execute! (get executors op)
                                             :published-change-topics #{(:publication-topic surface)}))])) operation-ids)
          ops (operations/require-operation-assembly!
               {:name :example/reservation-operations :browser-assembly browser
                :operation-capabilities caps :server-operations trusted})
          routed (route/require-route-assembly!
                  {:name :example/reservation-routes :operation-assembly ops
                   :route-capabilities
                   (into {} (map (fn [[op {:keys [method path transport]}]]
                                   [op (route/route-capability {:operation op :method method :path path
                                                               :transports #{transport}})])) routes)})
          exec (execution/require-execution-assembly!
                {:name :example/reservation-execution :route-assembly routed
                 :server (server/server {:principal-fn principal-fn :operations trusted})})
          report (require-coverage! exec)
          {:keys [fragment publication-topic fragment-route stream-route]} surface
          compiled (live-model/compile-live-app
                    {:response http/html-response
                     :scopes {fragment {:topic publication-topic :id-key :id :authorized? authorized?}}
                     :graph {publication-topic [{:scope fragment :id-key :id}]}
                     :fragments {fragment {:scope fragment :id-fn target-id
                                           :query query :render render :swap :outerHTML}}})
          realization (acquisition/require-acquisition-realization!
                       {:name :example/reservation-reader :live-app compiled :fragment fragment
                        :fragment-route (acquisition/fragment-route {:fragment fragment :path fragment-route})
                        :stream-route (acquisition/stream-route {:fragment fragment :path stream-route})})
          reads (acquisition/require-acquisition-assembly!
                 {:name :example/reservation-acquisition :live-app compiled :realizations {fragment realization}})
          backbone (operation-acquisition/require-operation-acquisition-assembly!
                    {:name :example/reservation-backbone :execution-assembly exec :acquisition-assembly reads})]
      {:original report :browser browser :compiled compiled :capabilities caps :backbone backbone})))

(defn prepare!
  "Require the same final ApplicationAssembly as Claim, using supplied browser
   artifact and receipt. Does not start a physical application."
  [{:keys [artifact-path] :as inputs}]
  (let [{:keys [backbone] :as prepared} (prepare-backbone! inputs)]
    (assoc prepared :assembly
           (application/require-application-assembly!
            {:name application-id :operation-acquisition-assembly backbone
             :browser-artifact-path artifact-path}))))
