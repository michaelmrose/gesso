(ns gesso.assurance.reference-writer-temporal-coverage
  "Conditional finite diagonal-time coverage of a selected retained history."
  (:require [gesso.assurance.reference-temporal :as temporal]
            [gesso.assurance.reference-schema :as schema])
  (:import (java.time Instant)))

(def profile :conditional-selected-writer-temporal-coverage-v2)
(def ^:private original-replay temporal/replay-clocked)
(def ^:private original-schema schema/declarations)

(defn- reject! [reason]
  (throw (ex-info "Unqualified selected temporal coverage" {:reason reason})))

(defn- between? [^Instant from ^Instant to ^Instant point]
  (and point (.isBefore from point) (not (.isBefore to point))))

(defn check-selection!
  "Internal pure check over the exact retained inputs and classified suffix.
   A prior system snapshot must have no protected valid-time boundary in
   (prior transaction time, next transaction time]. Thus its protected row
   image is constant along the intervening diagonal, including the next
   prestate. This conservatively rejects even harmless boundary changes.
   No assertion about arbitrary historical queries, future times, provider
   truth, read-only observation exhaustiveness or supplied report authority."
  [inputs cut partition protected]
  (when-not (and (identical? original-replay temporal/replay-clocked)
                 (identical? original-schema schema/declarations))
    (reject! :temporal-replay-boundary-replaced))
  (when-not (vector? inputs) (reject! :temporal-selection-mismatch))
  (let [transactions (mapv :transaction inputs)
        ids (:transaction-ids cut)
        [prefix data] (split-with #(original-schema (:ops %)) transactions)
        offset (+ (count prefix) 2)
        schema-ids (mapv :tx-id prefix)]
    (when-not (and (vector? ids) (<= 2 (count data))
                   (= ids (mapv :tx-id transactions))
                   (every? integer? ids) (apply < ids)
                   (= (subvec ids offset) (mapv :tx-id partition))
                   (set? protected) (seq protected)
                   (every? #(instance? Instant (:system-time %)) transactions))
      (reject! :temporal-selection-mismatch))
    (let [replay (original-replay inputs)
          history (:history replay)]
      (when-not (and (= :predicted (:status replay))
                     (= ids (mapv :tx-id history))
                     (= (mapv :system-time transactions) (mapv :system-time history))
                     (every? #(= :execute (:clock-decision %)) history)
                     (= (into (vec (repeat offset true)) (map #(not= :aborted-attempt (:class %))) partition)
                        (mapv :committed? history)))
        (reject! :temporal-replay-or-commitment-mismatch))
      (let [intervals
            (mapv (fn [i step]
                    (let [prior (nth transactions (dec i)) tx (nth transactions i)
                          from (:system-time prior) to (:system-time tx)
                          protected-segments (select-keys (:segments (nth history (dec i))) protected)
                          schema (case (:class step)
                                   :committed-mapped :source-bound-committed-transition
                                   :aborted-attempt :aborted-stutter
                                   :committed-worker :maintenance-stutter
                                   (reject! :unknown-temporal-step-class))]
                      (when (some #(between? from to %)
                                  (for [rows (vals protected-segments), segments (vals rows)
                                        [a b] segments, boundary [a b]] boundary))
                        (reject! :intervening-protected-valid-time-boundary))
                      {:from-tx-id (:tx-id prior) :to-tx-id (:tx-id tx)
                       :from from :to to :schema schema
                       :intervening-protected-boundaries :none}))
                  (range offset (count transactions)) partition)]
        (when-not (and (identical? original-replay temporal/replay-clocked)
                   (identical? original-schema schema/declarations))
          (reject! :temporal-replay-boundary-replaced))
        {:profile profile :status :conditional-selected-diagonal-coverage
         :scope :initialization-through-last-selected-transaction
         :schema-tx-ids schema-ids
         :intervals intervals :protected-tables protected
         :replay-coverage :not-established :universal-refinement :not-established
         :proof-discharge :not-performed :authority :none :certificate :not-issued
         :remaining-conditions #{:faithful-retained-temporal-replay-and-provider-images
                                 :complete-retained-transaction-and-clock-history
                                 :faithful-classified-transition-schema-correspondence
                                 :complete-read-only-and-temporal-observation-coverage}}))))
