(ns gesso.assurance.operational-reservation-writer-boundary
  "Current selected writer boundaries; never infer isolation from a clean ledger."
  (:require [clojure.java.io :as io]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.reference-writer-classification :as classification]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.live.outbox.host :as host])
  (:import [java.security MessageDigest] [java.util HexFormat]))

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

(def ^:private reviewed-reservation-sources
  ;; Additional source review, not an exhaustive executable census. The
  ;; model prepares domain plans; the selected policy consumes the exact
  ;; local submission scope. Assembly callbacks and raw provider access
  ;; remain trusted inputs, not proved unreachable paths.
  {"gesso/assurance/example/physical_single_node_proving.clj" "296b1dd66829c35d0560fbdc70100f50dd0bdfae42bc134c68c9faf303f14b88"
   "gesso/assurance/example/reservation_assembly.clj" "4c0ed48aa2911424771e6a54e67468fdb63c5e07d7f0152dc4096c300f05253c"
   "gesso/assurance/operational_writer_ingress.clj" "70565109770934acb4e4b19be5718837d491cd72310668652f02fb224be8813e"
   "gesso/model/tx.clj" "0270dffdbdbcca2c5dc1d17aaff423a6b139556de994a8d7539eca5dc46fde63"})

(def ^:private original-reviewed classification/checked-reviewed-sources!)
(def ^:private original-generation physical/selected-policy-generation-ref)
(def ^:private original-code physical/require-selected-policy-code!)
(def ^:private original-describe assumption/describe-assumption)
(def ^:private original-match assumption/match-premise!)

(defn- reject! [reason]
  (throw (ex-info "Unqualified Reservation writer premise" {:reason reason})))

(defn- reviewed-sources! []
  (when-not (and (identical? original-reviewed classification/checked-reviewed-sources!)
                 (identical? original-generation physical/selected-policy-generation-ref)
                 (identical? original-code physical/require-selected-policy-code!)
                 (identical? original-describe assumption/describe-assumption)
                 (identical? original-match assumption/match-premise!))
    (reject! :reservation-premise-boundary-replaced))
  (doseq [[path digest] reviewed-reservation-sources]
    (when-not (= digest (when-let [resource (io/resource path)]
                          (with-open [in (io/input-stream resource)]
                            (.formatHex (HexFormat/of)
                                        (.digest (MessageDigest/getInstance "SHA-256") (.readAllBytes in))))))
      (reject! :unreviewed-reservation-writer-source)))
  (merge (original-reviewed) reviewed-reservation-sources))

(defn- qualification-report! [system assembly delegate slot]
  (let [observed (observe! system assembly delegate slot)]
    (if (= :matched (:owner observed))
      (cond-> (assoc observed :in-process-code
                     (original-code (:xtdb/connectable system) slot (::host/owned-policy-token system)))
        (get-in system [host/config-key :local-custody])
        (assoc :provisioned-store-custody (host/read-local-store-binding! system)))
      observed)))

(defn- premise! [system assembly delegate slot report]
  (let [node (:xtdb/connectable system)
        token (::host/owned-policy-token system)
        generation (original-generation node slot token)]
    (when-not (and (= :matched (:owner report)) generation)
      (reject! :selected-owner-unobserved))
    (let [reviewed (reviewed-sources!)
          interface {:generation generation :slot slot
                     :source-id physical/outbox-source-id
                     :source-fingerprint (:source-fingerprint (reservation/describe!))
                     :publication-descriptor (reservation/publication-descriptor)
                     :in-process-code (:in-process-code report)
                     :reviewed-sources reviewed
                     :reviewed-ingress (:paths report)
                     :protected-store :entire-selected-database
                     :interval :acquisition-through-drain-and-close}
          obligation (original-describe
                      {:id ::in-process-writer-exclusion
                       :subject {:kind :runtime :id reservation/application-id :interface interface}
                       :scope {:kind :runtime :id reservation/application-id}
                       :proposition [::no-unmediated-in-process-writers]
                       :parameters {} :semantic-context {:profile :selected-reservation-writer-premise-v1}
                       :dependencies #{} :origin :environment
                       :implementation-boundary ::selected-owned-policy})]
      (when-not (and (= reviewed (reviewed-sources!))
                     (= generation (original-generation node slot token))
                     (host/installed-binding-matches? system assembly delegate))
        (reject! :reservation-premise-generation-changed))
      obligation)))

(defn prepare-in-process-premise!
  "Describe the exact current generation's open trust premise. No code
   observation, declaration or matching fingerprint establishes exclusion."
  [system assembly delegate slot]
  (premise! system assembly delegate slot (qualification-report! system assembly delegate slot)))

(defn- match-premise! [required expected]
  (when-not (and (map? expected) (not (record? expected)) (nil? (meta expected))
                 (= #{:assumption :premise-fingerprint} (set (keys expected)))
                 (= (:premise-fingerprint required) (:premise-fingerprint expected)))
    (reject! :reservation-release-premise-mismatch))
  (original-match (:assumption required) (:assumption expected))
  {:status :current-release-premise-matched
   :premise-fingerprint (:premise-fingerprint required)
   :discharge-state :open :premise-acceptance :not-performed
   :writer-exclusion :not-established :release-authority :none})

(defn match-current-release-premise!
  "Applicability only. Re-derive the required premise from the live owner;
   never use an offered declaration as evidence or as an activation token."
  [system assembly delegate slot expected]
  (match-premise! (prepare-in-process-premise! system assembly delegate slot) expected))

(defn require-writer-isolation!
  "Fail closed at a selected release qualification boundary. Even a
   current matching release premise is not proof or accepted trust."
  ([system assembly delegate slot]
   (require-writer-isolation! system assembly delegate slot nil))
  ([system assembly delegate slot expected]
   (let [report (qualification-report! system assembly delegate slot)
         report (if (some? expected)
                  (assoc report :release-premise
                         (match-premise! (premise! system assembly delegate slot report) expected))
                  report)]
     (throw (ex-info "Selected Reservation writer isolation is not qualified."
                     {:error/type ::writer-isolation-unqualified
                      :reason (cond
                                (not= :matched (:owner report)) :selected-owner-unobserved
                                (= :raw-owner-access-present (get-in report [:paths :raw-provider :status]))
                                :raw-provider-exclusion-not-established
                                :else :writer-isolation-not-established)
                      :report report})))))
