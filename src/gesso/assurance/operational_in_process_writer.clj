(ns gesso.assurance.operational-in-process-writer
  "Conditional selected in-process writer binding; not JVM sandboxing."
  (:require [gesso.assurance.operational-database-owner :as database-owner]
            [gesso.assurance.reference-writer-classification :as classification]
            [gesso.assurance.reference-writer-code :as code]
            [gesso.live.outbox.host :as host]))

(def premise :gesso.assurance.reference-writer-isolation/in-process-writer-exclusion)
(def duty [:writer-premise premise])
(def requirement
  {:proposition [:gesso.assurance.reference-writer-isolation/no-unmediated-raw-alternate-biff-or-diagnostic-writers]
   :dependencies #{database-owner/premise} :required-subject :exact-installed-deployment
   :required-interval :one-owned-generation-from-acquisition-through-close})

(defn original-duty? [assessment]
  (= requirement (get-in assessment [:requirements :writer-premises premise])))

(def ^:private original-observe code/observe!)
(def ^:private original-reviewed classification/checked-reviewed-sources!)
(def ^:private original-live host/read-in-process-writer-binding!)

(defn- reject! [reason]
  (throw (ex-info "Operational in-process writer binding refused." {:reason reason})))

(defn prepare! []
  (when-not (and (identical? original-observe code/observe!)
                 (identical? original-reviewed classification/checked-reviewed-sources!)
                 (identical? original-live host/read-in-process-writer-binding!))
    (reject! :in-process-writer-observer-replaced))
  {:reviewed-sources (original-reviewed) :code (original-observe)})

(defn prepared? []
  (try (boolean (prepare!)) (catch clojure.lang.ExceptionInfo _ false)))

(defn require-current! [expected]
  (when-not (and expected (= expected (prepare!)))
    (reject! :candidate-writer-code-changed))
  expected)

(defn require-live! [expected options owner observation]
  (let [bound (database-owner/require-live! options owner observation)
        _ (require-current! expected)
        live (original-live (:system owner))]
    (when-not (and (= :selected-current-in-process-writer (:scope live))
                   (= (:code expected) (:code live))
                   (= (:source-id options) (:source-id live))
                   (= (get-in bound [:observation :generation]) (:generation live))
                   (= :open (:policy-phase live))
                   (= :explicit-declaration-only (:premise-acceptance live))
                   (= :not-established (:writer-exclusion live) (:loaded-code-attestation live))
                   (= :none (:authority live)))
      (reject! :installed-in-process-writer-mismatch))
    live))
