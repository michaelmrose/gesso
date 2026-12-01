(ns gesso.assurance.example.original-rule-requirements
  "Independent rule identity floor for the two selected O applications.
   Not a census of all supported rules or proof of their business meaning."
  (:require [clojure.set :as set]
            [gesso.assurance.proof.operation-set :as operation-set]))

;; Reviewed against original application duties, not generated from the
;; proposed catalog, its obligations, or the prepared execution registry.
(def ^:private required-catalogs
  {:example/two-helper-claim
   {:catalog-id :fixture/claim-epoch
    :invariants #{:claim/ownership-and-journal :claim/nonnegative-revision}}
   :example/reservation
   {:catalog-id :slot/reservation-lifecycle
    :invariants #{:slot/status-domain :slot/nonnegative-claims :slot/at-most-one-claim}}})

;; Independent selected predicate and guard operand requirements. Counts retain
;; repeated use of a reader, even if its declared reader set is unchanged.
(defn- left-reads [operator counts]
  (into {} (map (fn [[field n]] [[operator 1 field] n])) counts))

(def ^:private claim-state-reads
  {:request/status 1 :request/revision 1 :assignment/helper 1
   :journal/one 1 :journal/two 1})

(defn- claim-guard-sites []
  (into {}
        (for [[helper slot member] [["helper-1" :journal/one :membership/one]
                                    ["helper-2" :journal/two :membership/two]]
              [alternative counts] [["accept" {:request/status 1 :request/revision 1
                                                :assignment/helper 1 slot 1 member 1}]
                                    ["refuse" {:request/status 1 :request/revision 1 slot 1}]
                                    ["replay-accepted" {slot 1}]
                                    ["replay-rejected" {slot 1}]]]
          [[:guards (keyword (str "fixture.claim." helper) alternative)]
           (left-reads := counts)])))

(def ^:private required-reader-uses
  {:example/two-helper-claim
   (merge {[:initial-condition] (merge (left-reads := claim-state-reads)
                                       (left-reads :>= {:request/revision 1}))
           [:invariants :claim/ownership-and-journal]
           (left-reads := {:request/status 3 :request/revision 3 :assignment/helper 3
                           :journal/one 4 :journal/two 4})
           [:invariants :claim/nonnegative-revision] (left-reads :>= {:request/revision 1})}
          (claim-guard-sites))
   :example/reservation
   {[:initial-condition] (merge (left-reads :in {:slot/status 1})
                               (left-reads :>= {:slot/active-claims 1})
                               (left-reads :<= {:slot/active-claims 1}))
    [:invariants :slot/status-domain] (left-reads :in {:slot/status 1})
    [:invariants :slot/nonnegative-claims] (left-reads :>= {:slot/active-claims 1})
    [:invariants :slot/at-most-one-claim] (left-reads :<= {:slot/active-claims 1})
    [:guards :slot/reserve] (left-reads := {:slot/status 1})
    [:guards :slot/release] (left-reads := {:slot/status 1})}})

(defn- reader-uses
  "Inspect only syntax already validated by the original catalog checker.
   Do not traverse literal payloads or interpret the rule's truth value."
  [expression]
  (letfn [(uses [[op operand :as expr] parent position]
            (case op
              :literal []
              :read [[parent position operand]]
              (mapcat (fn [index] (uses (nth expr index) op index))
                      (range 1 (count expr)))))]
    (frequencies (uses expression :root 0))))

(defn- require-reader-uses! [application catalog]
  (let [required (get required-reader-uses application)
        actual (into {[:initial-condition] (reader-uses (get-in catalog [:initial-condition :expression]))}
                     (concat (for [[id rule] (:invariants catalog)]
                               [[:invariants id] (reader-uses (:expression rule))])
                             (for [{:keys [id construction]} (:operations catalog)]
                               [[:guards id] (reader-uses (get-in construction [:guard :expression]))])))
        missing (set/difference (set (keys required)) (set (keys actual)))
        unexpected (set/difference (set (keys actual)) (set (keys required)))
        mismatched (into {} (keep (fn [[site expected]]
                                   (when (and (contains? actual site) (not= expected (get actual site)))
                                     [site {:expected expected :actual (get actual site)}]))) required)]
    (when (or (seq missing) (seq unexpected) (seq mismatched))
      (throw (ex-info "Original selected application reader use sites are incomplete or mismatched."
                      {:error/type ::rule-use-site-mismatch :application application
                       :missing-use-sites missing :unexpected-use-sites unexpected
                       :mismatched-use-sites mismatched})))))

(defn require-original-rules!
  "At source preparation, require the independently named initial predicate
   and invariant identities, then recheck the original catalog. The existing
   operation-set checker checks typed initial/invariant predicates, each
   operation's guard, assignments and frame, and derives their obligations.
   No evaluation, proof, physical enforcement or release authority follows."
  [application catalog]
  (let [{:keys [catalog-id invariants]} (get required-catalogs application)
        actual (when (map? (:invariants catalog)) (set (keys (:invariants catalog))))
        missing (set/difference invariants actual)
        unexpected (set/difference actual invariants)]
    (when-not (and catalog-id (= catalog-id (:id catalog))
                   (contains? catalog :initial-condition) (some? actual)
                   (empty? missing) (empty? unexpected))
      (throw (ex-info "Original selected application rule inventory is incomplete or mismatched."
                      {:error/type ::rule-inventory-mismatch
                       :application application :expected-catalog catalog-id
                       :actual-catalog (:id catalog)
                       :missing-invariants missing :unexpected-invariants unexpected
                       :initial-condition-present? (contains? catalog :initial-condition)})))
    (let [checked (operation-set/check-operation-set! catalog)]
      (require-reader-uses! application catalog)
      checked)))
