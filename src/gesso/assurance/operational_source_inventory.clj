(ns gesso.assurance.operational-source-inventory
  "Selected O example source and prepared-route review; not installed coverage."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.claim-requirements :as claim-requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.subject :as subject]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.operation-acquisition-preflight :as backbone]))

(defn- catalog-entries [app catalog]
  (let [checked (operation-set/check-operation-set! catalog)]
    (into {[app :catalog (:id catalog)] (:fingerprint checked)
           [app :initial-rule (:id catalog)] (:initial-condition catalog)}
          (concat
           (for [[id rule] (:invariants catalog)] [[app :invariant id] rule])
           (for [{:keys [id construction]} (:operations catalog)]
             [[app :abstract-operation id] construction])))))

(defn- route-entries [app commands {:keys [fragment fragment-route stream-route]}]
  (into {[app :fragment-route fragment]
         (select-keys (acquisition/fragment-route {:fragment fragment :path fragment-route})
                      [:method :path :boundary])
         [app :stream-route fragment]
         (select-keys (acquisition/stream-route {:fragment fragment :path stream-route})
                      [:method :path :boundary])}
        (for [[op route] commands] [[app :command-route op] [route]])))

(defn- claim-entries [model {:keys [application-id source-fingerprint requirements required-sampled-affordances]}]
  (let [{:claim/keys [operation roles access reader browser-control]} requirements]
    (into {[application-id :application-source application-id] source-fingerprint
           [application-id :sampled-affordances application-id] required-sampled-affordances
           [application-id :roles operation] roles
           [application-id :access operation] access
           [application-id :reader (:fragment reader)] reader
           [application-id :browser-control operation] browser-control}
          (for [[kind declarations] [[:mapped-target (:target-map model)]
                                     [:outcome (:outcome-declarations model)]
                                     [:publication (:publication-derivations model)]]
                [id declaration] declarations]
            [[application-id kind id] declaration]))))

;; Reviewed declaration locators, independent of prepared registries and jobs.
(def ^:private catalog-kinds #{:catalog :initial-rule :invariant :abstract-operation})

(defn- source-owner [[app kind _]]
  (case app
    :example/two-helper-claim
    (cond
      (catalog-kinds kind) "gesso.assurance.example.claim-model/catalog"
      (#{:application-source :sampled-affordances} kind) "gesso.assurance.example.claim-requirements/describe!"
      (#{:mapped-target :outcome :publication} kind)
      "gesso.assurance.example.claim-model/model-source"
      (#{:roles :access :reader :browser-control :command-route :fragment-route :stream-route} kind)
      "gesso.assurance.example.claim-requirements/surface-declaration")
    :example/reservation
    (cond
      (catalog-kinds kind) "gesso.assurance.example.single-node-proving/reservation-catalog"
      (#{:surface :fragment-route :stream-route} kind)
      "gesso.assurance.example.reservation-assembly/surface"
      (#{:application-source :command-route :sampled-affordances} kind)
      "gesso.assurance.example.reservation-assembly/describe!"
      (= :publication-selection kind) "gesso.assurance.example.reservation-assembly/publication-selection"
      (= :publication-descriptor kind) "gesso.assurance.example.reservation-assembly/publication-descriptor")
    nil))

;; Boundary locators are not proofs of callback meaning or physical coverage.
;; These are open source-enumeration duties, not additional release packets.
(def ^:private unresolved-source-duties
  {:supported-public-constructors
   {:source "gesso.live.application-authoring/prepare-backbone!"
    :missing :independent-supported-constructor-and-rule-use-site-inventory}
   :role-knowledge
   {:source "gesso.choreo.verify/verify!"
    :missing :independent-required-role-knowledge-and-recovery-inventory}
   :rendered-surfaces
   {:source "gesso.live.application-authoring/require-authored-application!"
    :missing :complete-page-static-recovery-and-affordance-inventory}
   :claim-deployment
   {:source "gesso.assurance.example.claim-boot/start!"
    :missing :original-deployment-owned-principal-policy-and-initializer}
   :claim-writers
   {:source "gesso.live.outbox.writer-policy/build-policy!"
    :missing :complete-protected-writer-and-maintenance-inventory}
   :reservation-deployment
   {:source "gesso.assurance.example.reservation-assembly/prepare-backbone!"
    :missing :original-deployment-owned-principal-policy-read-and-render}
   :reservation-writers
   {:source "gesso.assurance.example.physical-single-node-proving/execute-slot!"
    :missing :complete-installed-writer-and-callback-inventory}
   :reservation-initializer
   {:source "gesso.assurance.example.physical-single-node-proving/initialize-slot!"
    :missing :complete-initializer-inventory-and-physical-adoption}})

(defn- source-owners! [entries]
  (into {} (for [id (keys entries)]
             (if-let [owner (source-owner id)]
               [id owner]
               (throw (ex-info "Selected requirement has no reviewed source owner."
                               {:error/type ::missing-source-owner :requirement id}))))))

(defn describe! []
  (let [model (claim/model-source)
        {:keys [requirements application-id] :as original} (claim-requirements/describe! model)
        {:claim/keys [operation route reader]} requirements
        reserve (reservation/describe!)
        entries (merge (claim-entries model original)
                       (catalog-entries application-id (:catalog model))
                       (route-entries application-id {operation route} reader)
                       {[(:application-id reserve) :application-source (:application-id reserve)] (:source-fingerprint reserve)
                        [(:application-id reserve) :surface (:application-id reserve)] (:surface reserve)
                        [(:application-id reserve) :sampled-affordances (:application-id reserve)] (:required-sampled-affordances reserve)
                        [(:application-id reserve) :publication-selection (:application-id reserve)] (reservation/publication-selection)
                        [(:application-id reserve) :publication-descriptor (:application-id reserve)] (reservation/publication-descriptor)}
                       (catalog-entries (:application-id reserve) (:catalog reserve))
                       (route-entries (:application-id reserve) (:routes reserve) (:surface reserve)))
        description {:entries entries :source-owners (source-owners! entries)
                     :unresolved-source-duties unresolved-source-duties}
        identity (subject/describe-subject
                  {:kind :application :id :operational-profile/selected-source-inventory-v3
                   :interface description})]
    (assoc description :scope :selected-claim-and-reservation-source
           :fingerprint (:fingerprint identity)
           :physical-coverage :not-established :authority :none :certificate :not-issued)))

(defn- differences [required offered]
  (let [r (set (keys required)) o (set (keys offered))
        missing (set/difference r o) unexpected (set/difference o r)
        mismatched (into #{} (remove #(= (get required %) (get offered %)))
                         (set/intersection r o))]
    {:missing missing :unexpected unexpected :mismatched mismatched
     :status (if (every? empty? [missing unexpected mismatched])
               :description-matched :incomplete-or-mismatched)}))

(defn compare-source! [proposed]
  (when-not (map? proposed)
    (throw (ex-info "Expected a proposed source inventory map." {:error/type ::invalid-inventory})))
  (let [original (describe!)]
    (merge original (differences (:entries original) proposed))))

(defn- prepared-routes [app prepared]
  (merge
   (reduce (fn [rows {:keys [operation method path required-transport]}]
             (update rows [app :command-route operation] (fnil conj [])
                     {:method method :path path :transport required-transport}))
           {} (vals (get-in prepared [:execution-assembly :route-assembly :routes])))
   (into {} (for [[fragment realization] (get-in prepared [:acquisition-assembly :realizations])
                  kind [:fragment-route :stream-route]]
              [[app kind fragment] (select-keys (get realization kind) [:method :path :boundary])]))))

(defn compare-prepared-routes!
  "Compare a current backbone against original selected routes. A smaller
   closed backbone remains incomplete. Page/static/recovery routes and actual
   listener installation are outside this selected comparison."
  [app prepared]
  (let [original (describe!)
        required (into {} (filter (fn [[[owner kind _] _]]
                                    (and (= app owner)
                                         (#{:command-route :fragment-route :stream-route} kind))))
                       (:entries original))]
    (when (empty? required)
      (throw (ex-info "Unknown selected application." {:error/type ::unknown-application :application app})))
    (let [current? (backbone/operation-acquisition-assembly? prepared)
          observed (if current? (prepared-routes app prepared) {})]
      (merge (select-keys original [:scope :fingerprint :authority :certificate :physical-coverage])
             {:application app :required-routes required :observed-routes observed
              :prepared-assembly (if current? :current :invalid-or-unavailable)}
             (differences required observed)))))
