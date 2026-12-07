(ns gesso.assurance.operational-external-writer
  "Conditional selected external provider/network boundary, not exclusion proof."
  (:require [gesso.assurance.operational-database-owner :as database-owner]
            [gesso.live.outbox.host :as host]))

(def premise :gesso.assurance.reference-writer-isolation/external-writer-exclusion)
(def duty [:writer-premise premise])
(def requirement
  {:proposition [:gesso.assurance.reference-writer-isolation/no-unmediated-external-provider-or-network-writers]
   :dependencies #{database-owner/premise} :required-subject :exact-installed-deployment
   :required-interval :one-owned-generation-from-acquisition-through-close})

(defn original-duty? [assessment]
  (= requirement (get-in assessment [:requirements :writer-premises premise])))

(def ^:private original-prepare host/observe-external-provider!)
(def ^:private original-live host/read-external-writer-binding!)

(defn- reject! [reason]
  (throw (ex-info "Operational external writer binding refused." {:reason reason})))

(defn prepare! [options]
  (when-not (and (identical? original-prepare host/observe-external-provider!)
                 (identical? original-live host/read-external-writer-binding!))
    (reject! :external-writer-observer-replaced))
  (let [owner (database-owner/prepare! options)
        provider (original-prepare (assoc (select-keys options [:source-id :writer-isolation :local-custody :xtdb-config])
                                          :mapped-writer-policy true))]
    {:owner owner :provider provider :external-exclusion :not-established}))

(defn prepared? [options]
  (try (boolean (prepare! options)) (catch clojure.lang.ExceptionInfo _ false)))

(defn require-live! [options owner observation]
  (let [expected (prepare! options)
        bound (database-owner/require-live! options owner observation)
        live (original-live (:system owner))
        provider (:provider expected) listeners (:listeners live)
        port? (fn [requested actual]
                (if (= -1 requested) (= -1 actual)
                    (and (integer? actual) (<= 1 actual 65535)
                         (or (zero? requested) (= requested actual)))))]
    (when-not (and (= :selected-current-external-writer (:scope live))
                   (= (:source-id options) (:source-id live))
                   (= (get-in bound [:observation :generation]) (:generation live))
                   (= provider (:provider live))
                   (= (get-in bound [:observation :active-network]) (:network live))
                   (= #{:read-write :read-only :flight-sql} (set (keys listeners)))
                   (port? (:port provider) (:read-write listeners))
                   (port? (:read-only-port provider) (:read-only listeners))
                   (= :disabled (:flight-sql listeners))
                   (= :explicit-declaration-only (:premise-acceptance live))
                   (= :not-established (:external-exclusion live)) (= :none (:authority live)))
      (reject! :installed-external-writer-mismatch))
    live))
