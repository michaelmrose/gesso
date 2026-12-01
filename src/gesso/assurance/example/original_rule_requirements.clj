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
    (operation-set/check-operation-set! catalog)))
