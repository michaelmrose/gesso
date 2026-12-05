(ns gesso.assurance.example.reservation-assembly
  "Source-owned Reservation construction through Claim's public runtime
   assembly boundaries. Preparation is not installation or certification."
  (:require [clojure.set :as set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.subject :as subject]
            [gesso.choreo.project :as project]
            [gesso.http :as http]
            [gesso.live.optimistic.choreo :as choreo]
            [gesso.live.optimistic.execution-preflight :as execution]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.browser.build :as build]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.model :as model]
            [gesso.live.outbox.publication-manifest :as manifest]))

(def application-id :example/reservation)
(def surface
  {:roles {:browser-role :browser :authority-role :authority}
   :publication-topic :gesso-proving-reservation
   :fragment :reservation-slot
   :target-prefix "reservation-slot-"
   :argument-key :slot-id
   :fragment-route "/__gesso_proving/live/fragment"
   :stream-route "/__gesso_proving/live/events"})

;; The selected available/reserved sample floor belongs to the original
;; application, not to the callback or the set of discovered controls.
(def ^:private required-sampled-affordances
  #{[:available :slot/reserve] [:reserved :slot/release]})

(defn publication-selection []
  {:subject-keys {(:publication-topic surface) :id}})

(defn publication-descriptor []
  (let [{:keys [publication-topic fragment]} surface]
    (manifest/descriptor {:graph {publication-topic [{:scope fragment :id-key :id}]}
                          :scopes {fragment {:topic publication-topic
                                             :label (model/default-label fragment)}}}
                         (:subject-keys (publication-selection)))))

(defn describe!
  "Recompute requirements from the original typed catalog, not executors."
  []
  (let [catalog (pilot/reservation-catalog)
        ids (:declared-operation-ids (original-rules/require-original-rules! application-id catalog))
        routes (into {} (map (fn [op]
                               [op {:method :post
                                    :path (str "/__gesso_proving/" (namespace op) "/" (name op))
                                    :transport :htmx}])) ids)
        identity (subject/describe-subject
                  {:kind :application :id application-id
                   :interface {:version 1 :catalog catalog :surface surface :routes routes
                               :required-sampled-affordances required-sampled-affordances}})]
    {:application-id application-id :catalog catalog :operation-ids ids
     :routes routes :surface surface
     :required-sampled-affordances required-sampled-affordances
     :source-fingerprint (:fingerprint identity)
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

(defn build-browser!
  "Compile the original Reservation browser declaration and realization through
   the supported artifact build path. Requires the pinned compiler lane."
  [path]
  (build/build-application-artifact! (browser-declaration) path
    {:realization-options-var 'gesso.assurance.example.reservation-browser/realization-options}))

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

(defn- require-deployment-callbacks!
  "Bind the prepared products to the deployment callbacks supplied at the
   public source boundary. Identity is not a proof of callback semantics."
  [{:keys [backbone compiled prepared-server]}
   {:keys [executors principal-fn authorized? query render]}]
  (let [server (get-in backbone [:execution-assembly :server])
        live-app (get-in backbone [:acquisition-assembly :live-app])
        fragment (:fragment surface)
        scope (get-in live-app [:scopes fragment])
        reader (get-in live-app [:fragments fragment])
        check! (fn [ok requirement]
                 (when-not ok
                   (throw (ex-info "Prepared Reservation differs from deployment callbacks."
                                   {:error/type ::deployment-callback-mismatch
                                    :requirement requirement}))))]
    (check! (= server prepared-server) :server-product)
    (check! (= live-app compiled) :reader-product)
    (check! (identical? principal-fn (:principal-fn server)) :principal)
    (check! (and (map? executors)
                 (= (set (keys executors)) (set (keys (:operations server))))
                 (every? (fn [[op execute]]
                           (identical? execute (get-in server [:operations op :execute!])))
                         executors)) :executor)
    ;; The original operations declare no additional settlement restriction.
    (check! (every? (comp nil? :settlement-contract val) (:operations server)) :settlement-contract)
    ;; Retain the original command transport declaration at source admission.
    (check! (not-any? #(contains? % :response-status-contract) (vals (:operations server)))
            :response-status-contract)
    (check! (and (not (true? (:public? scope)))
                 (= fragment (:scope reader))
                 (identical? authorized? (:authorized? scope))) :reader-authorization)
    (check! (identical? query (:query reader)) :reader-query)
    (check! (identical? render (:render reader)) :reader-render)))

(defn require-reader-requirements!
  "Check the selected acquisition assembly against its original reader and
   publication requirements at preparation and owner-local installation."
  [reads]
  (let [{:keys [fragment publication-topic fragment-route stream-route]} surface
        compiled (:live-app reads)
        realization (get-in reads [:realizations fragment])
        scope (get-in compiled [:scopes fragment])
        reader (get-in compiled [:fragments fragment])
        subject-key (get-in (publication-selection) [:subject-keys publication-topic])
        check! (fn [ok requirement]
                 (when-not ok
                   (throw (ex-info "Reservation differs from original reader requirements."
                                   {:error/type ::reader-requirement-mismatch
                                    :requirement requirement}))))]
    (check! (acquisition/acquisition-assembly? reads) :acquisition-assembly)
    ;; Route coverage alone omits scopes and initial-only fragments outside
    ;; the invalidation graph. The original selected reader is the entire
    ;; supported inventory here, not merely a required subset.
    (check! (= #{fragment} (set (keys (:scopes compiled)))
               (set (keys (:fragments compiled)))
               (set (keys (:realizations reads)))) :reader-inventory)
    (check! (= (acquisition/fragment-route {:fragment fragment :path fragment-route})
               (:fragment-route realization)) :fragment-route)
    (check! (= (acquisition/stream-route {:fragment fragment :path stream-route})
               (:stream-route realization)) :stream-route)
    (check! (and (= publication-topic (:topic scope))
                 (= subject-key (:id-key scope))
                 (= (model/default-label fragment) (:label scope))) :reader-scope)
    (check! (= {publication-topic [{:scope fragment :id-key subject-key}]}
               (:graph compiled)) :reader-publications)
    (check! (and (identical? target-id (:id-fn reader))
                 (= :outerHTML (:swap reader))) :reader-target)
    ;; The ordinary fragment response path uses the compiled default. The
    ;; managed HTTP route separately supplies its checked serializer.
    (check! (identical? http/html-response (:response compiled)) :reader-response)))

(defn prepare-backbone!
  "Prepare the actual runtime backbone. Trusted deployment supplies the
   executors, principal and read/render callbacks; correspondence remains open."
  [{:keys [executors principal-fn authorized? query render] :as inputs}]
  (let [{:keys [operation-ids routes]} (describe!)
        actual (when (map? executors) (set (keys executors)))]
    (when-not (and (map? executors) (= operation-ids actual)
                   (every? fn? (vals executors))
                   (every? fn? [principal-fn authorized? query render]))
      (throw (ex-info "Invalid Reservation preparation inputs."
                      {:error/type ::invalid-preparation
                       :missing (set/difference operation-ids (or actual #{}))
                       :unexpected (set/difference (or actual #{}) operation-ids)})))
    (let [{:keys [fragment publication-topic fragment-route stream-route]} surface
          {:keys [backbone] :as prepared}
          (authoring/prepare-backbone!
           {:name :example/reservation :operation-ids operation-ids
            :browser-declaration (browser-declaration)
            :operation-options (into {} (map (fn [op]
                                               [op (assoc (direct-options op) :execute! (get executors op)
                                                          :published-change-topics #{publication-topic})])) operation-ids)
            :routes routes :principal-fn principal-fn
            :fragment fragment :fragment-route fragment-route :stream-route stream-route
            :live-declaration
            (fn [_]
              {:response http/html-response
               :scopes {fragment {:topic publication-topic :id-key :id :authorized? authorized?}}
               :graph {publication-topic [{:scope fragment :id-key :id}]}
               :fragments {fragment {:scope fragment :id-fn target-id
                                     :query query :render render :swap :outerHTML}}})})]
      (let [original (require-coverage! (:execution-assembly backbone))]
        (require-deployment-callbacks! prepared inputs)
        (require-reader-requirements! (:acquisition-assembly backbone))
        (assoc prepared :original original
               :required-sampled-affordances (:required-sampled-affordances original))))))

(defn prepare!
  "Require the same final ApplicationAssembly as Claim, using supplied browser
   artifact and receipt. Does not start a physical application."
  [inputs]
  (let [prepared (prepare-backbone! inputs)
        {:keys [routes surface required-sampled-affordances]} (describe!)]
    (assoc prepared :assembly
           (authoring/require-source-application! application-id
             (authoring/original-route-inventory application-id routes surface)
             (zipmap (keys routes) (repeat (:roles surface)))
             (into {} (map (fn [op] [op {:name (:name (direct-options op))
                                       :plans (:plans (derive-command! op))
                                       :published-change-topics #{(:publication-topic surface)}}])) (keys routes))
             required-sampled-affordances
             (fn [candidate]
               (require-reader-requirements! (get-in candidate [:backbone :acquisition-assembly]))
               (require-deployment-callbacks! candidate inputs))
             prepared inputs))))
