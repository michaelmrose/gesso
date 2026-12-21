(ns gesso.assurance.operational-publication
  "Bounded commit-bound publication observations for Operational packet 26."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

(def required-tests
  {"gesso.model.tx-outbox-test"
   #{"physical-model-command-and-pending-intent-commit-or-rollback-together"}
   "gesso.live.outbox.resource-pressure-test"
   #{"bounded-async-pressure-preserves-commit-and-authorization"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-commit-publication-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn history-report
  "Retain only EDN-portable fields consumed by the duty evaluator."
  [audit]
  (-> (select-keys audit [:profile :status :publication-expectation-profile :steps])
      (update :steps #(mapv (fn [step]
                             (select-keys step [:tx-id :classification :committed? :alternative
                                                :publication-expectation :publication-outbox
                                                :recorded-envelope])) %))))

(defn claim-history-matched?
  "Join retained writer observations to reconstructed publication expectations
   by originating transaction ID and committed alternative. Refusal has a declared empty
   publication; an aborted writer must be a stutter."
  [writer audit]
  (let [transactions (:transactions writer)
        steps (:steps audit)]
    (and (= :selected-mapped-ledger-coverage-v19 (:profile audit))
         (= :observed-interval-checked (:status audit))
         (= :declared (:publication-expectation-profile audit))
         (vector? transactions) (seq transactions) (vector? steps)
         (every? map? transactions) (every? map? steps)
         (every? #(and (integer? (:tx-id %))
                       (case (:classification %)
                         :verified-mapped-transition (true? (:committed? %))
                         :verified-infrastructure-transition (true? (:committed? %))
                         :observed-mapped-stutter (true? (:committed? %))
                         :aborted-stutter (false? (:committed? %))
                         false)) steps)
         (= (count transactions) (+ (count (:committed-alternatives writer))
                                    (count (:aborted-alternatives writer))))
         (= (count transactions) (count (set (map :tx-id transactions))))
         (= (count steps) (count (set (map :tx-id steps))))
         (= (into #{} (keep #(when (= :verified-mapped-transition (:classification %))
                               (:tx-id %))) steps)
            (into #{} (comp (filter :committed) (map :tx-id)) transactions))
         (= (:committed-alternatives writer) (into #{} (comp (filter :committed) (map :alternative)) transactions))
         (= (:aborted-alternatives writer) (into #{} (comp (remove :committed) (map :alternative)) transactions))
         (let [by-id (into {} (map (juxt :tx-id identity)) steps)]
           (every? (fn [{:keys [tx-id committed alternative]}]
                     (let [step (get by-id tx-id)]
                       (and (integer? tx-id) (boolean? committed)
                            (= committed (:committed? step))
                            (if committed
                              (and (= :verified-mapped-transition (:classification step))
                                   (qualified-keyword? alternative)
                                   (= alternative (:alternative step))
                                   (= :matched (:publication-expectation step)
                                      (:publication-outbox step) (:recorded-envelope step)))
                              (= :aborted-stutter (:classification step))))))
                   transactions)))))
