(ns gesso.assurance.operational-reservation-writer-boundary
  "Current selected writer boundaries; never infer isolation from a clean ledger."
  (:require [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.live.outbox.host :as host]))

(def ^:private selected-paths
  #{:model-plan :adapter :manifest :reservation-bootstrap :reservation-operation
    :lease :acknowledgment})

(defn observe!
  "Classify reviewed ingress for the exact current selected owner. An
   installed policy is an enforcing adapter boundary, not evidence that
   all calls reach it. Unselected paths are not proved unreachable."
  [system assembly delegate slot]
  (let [observed (ingress/observe! system assembly delegate)
        config (get system host/config-key)
        node (:xtdb/connectable system)
        token (::host/owned-policy-token system)
        selected? (and (= :current (:owner observed))
                       (= (reservation/publication-selection) (:assembled-publication config))
                       (= (reservation/publication-descriptor) (::host/publication-manifest system))
                       (physical/selected-policy-generation-matches? node slot token true))
        paths (into {}
                    (map (fn [[id {:keys [duty]}]]
                           [id {:duty duty
                                :status (cond
                                          (not selected?) :unobserved
                                          (contains? selected-paths id) :selected-policy-boundary-present
                                          (= id :mapped-initializer) :not-selected-not-excluded
                                          (and (= id :raw-provider)
                                               (= :present (:raw-owner-connectable observed))) :raw-owner-access-present
                                          :else :unqualified)}]))
                    (ingress/reviewed-entry-points))]
    {:scope :selected-reservation-current-writer-boundary-v1
     :owner (if selected? :matched :unobserved)
     :paths paths :open-duties (set (keys paths))
     :raw-provider-exclusion :not-established
     :provisioned-store-custody :not-established
     :in-process-code :unobserved
     :continuous-mediation :not-established
     :complete-writer-coverage :not-established
     :status :blocked :authority :none :certificate :not-issued}))

(defn require-writer-isolation!
  "Fail closed at a selected release qualification boundary. The current
   Reservation profile has no issued writer-isolation qualification; an
   installed adapter or reconciled history cannot substitute for it.
   Intended for a trusted host check, not ordinary diagnostic startup."
  [system assembly delegate slot]
  (let [observed (observe! system assembly delegate slot)
        report (if (= :matched (:owner observed))
                 (cond-> (assoc observed :in-process-code
                                  (physical/require-selected-policy-code! (:xtdb/connectable system) slot
                                                                         (::host/owned-policy-token system)))
                   (get-in system [host/config-key :local-custody])
                   (assoc :provisioned-store-custody (host/read-local-store-binding! system)))
                 observed)]
    (throw (ex-info "Selected Reservation writer isolation is not qualified."
                    {:error/type ::writer-isolation-unqualified
                     :reason (cond
                               (not= :matched (:owner report)) :selected-owner-unobserved
                               (= :raw-owner-access-present (get-in report [:paths :raw-provider :status]))
                               :raw-provider-exclusion-not-established
                               :else :writer-isolation-not-established)
                     :report report}))))
