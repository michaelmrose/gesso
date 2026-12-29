(ns gesso.assurance.operational-reservation-writer-boundary
  "Current selected writer boundaries; never infer isolation from a clean ledger."
  (:require [clojure.java.io :as io]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.writer-isolation-requirements :as requirements]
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
  ;; v3351 adds original command inventory and v3352 checks invariants
  ;; before submission. v3359 checks the retained seed at acquisition.
  ;; v3431 reviews the source-owned reader and callback checks and public
  ;; browser build added since v3359. None adds a submission branch.
  ;; v3440 shares callback comparison with Claim; Reservation still checks
  ;; every explicit configuration callback with no checker exclusion.
  ;; v3441 extracts the shared identity comparator; raw Claim input does
  ;; not yet contain generated publication rules. Reservation is unchanged.
  ;; v3482 reviews v3465/v3471/v3473/v3474: exact reader response and
  ;; inventory, no extra settlement or HTTP status contract. These narrow
  ;; existing preparation checks; no new submission branch or callback.
  ;; v3502 checks the complete current selected slot at retained acquisition;
  ;; only a read-side predicate changes, without a new submission branch.
  ;; v3686 declares the diagnostic fresh schema before the guarded seed.
  ;; v3819 checks retained slot revision order on the existing acquisition
  ;; read. No submission branch or writer footprint changed.
  {"gesso/assurance/example/physical_single_node_proving.clj" "ad0b2aab3b8ddb61c5af8f2e194595cae45e1fe17d8137457f0b65c449eb3479"
   "gesso/assurance/example/reservation_assembly.clj" "59319ae6a7d55e8aca8a5534bd2fb7f71b02da2e31521679d23c4b0c9b54a07a"
   ;; v3442 binds the original selected verifier; no new writer branch.
   "gesso/assurance/operational_writer_ingress.clj" "5c3d0e1e1ea117fff09b900c969a8faf790277d55591a54ae27ea261eafcb665"
   "gesso/model/tx.clj" "0270dffdbdbcca2c5dc1d17aaff423a6b139556de994a8d7539eca5dc46fde63"})

(def ^:private original-reviewed classification/checked-reviewed-sources!)
(def ^:private original-generation physical/selected-policy-generation-ref)
(def ^:private original-code physical/require-selected-policy-code!)
(def ^:private original-describe assumption/describe-assumption)
(def ^:private original-match assumption/match-premise!)
(def ^:private original-requirements requirements/describe!)
(def ^:private original-specifications requirements/specifications)

(defn- reject! [reason]
  (throw (ex-info "Unqualified Reservation writer premise" {:reason reason})))

(defn- source-digest [path]
  (when-let [resource (io/resource path)]
    (with-open [in (io/input-stream resource)]
      (.formatHex (HexFormat/of)
                  (.digest (MessageDigest/getInstance "SHA-256") (.readAllBytes in))))))

(defn- reviewed-sources! []
  (when-not (and (identical? original-reviewed classification/checked-reviewed-sources!)
                 (identical? original-generation physical/selected-policy-generation-ref)
                 (identical? original-code physical/require-selected-policy-code!)
                 (identical? original-describe assumption/describe-assumption)
                 (identical? original-match assumption/match-premise!)
                 (identical? original-requirements requirements/describe!)
                 (identical? original-specifications requirements/specifications))
    (reject! :reservation-premise-boundary-replaced))
  (doseq [[path digest] reviewed-reservation-sources]
    (let [observed (source-digest path)]
      (when-not (= digest observed)
        (throw (ex-info "Unqualified Reservation writer premise"
                        {:reason :unreviewed-reservation-writer-source
                         :path path :expected-digest digest :observed-digest observed})))))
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

(defn- release-premises! [system assembly delegate slot report]
  (let [single (premise! system assembly delegate slot report)
        interface (get-in single [:assumption :subject :interface])
        custody (:provisioned-store-custody report)
        subject {:kind :runtime :id reservation/application-id
                 :interface (assoc interface :provisioned-store
                                   (if (= :matched-local-store-owner (:status custody))
                                     (select-keys custody [:source-id :deployment-ids :generation
                                                           :directory-identities :manifest])
                                     :not-established))}
        obligations (original-requirements original-describe subject
                                           :selected-reservation-writer-release-v1
                                           ::selected-owned-policy)]
    (when-not (and (= (:reviewed-sources interface) (reviewed-sources!))
                   (= (:generation interface)
                      (original-generation (:xtdb/connectable system) slot (::host/owned-policy-token system)))
                   (host/installed-binding-matches? system assembly delegate))
      (reject! :reservation-premise-generation-changed))
    obligations))

(defn prepare-release-premises!
  "Derive the canonical five open premises for this selected owner. Native
   and lifecycle exclusion remain open even when point custody matches."
  [system assembly delegate slot]
  (release-premises! system assembly delegate slot (qualification-report! system assembly delegate slot)))

(defn- match-release-premises! [required expected]
  (let [by-id (into {} (map (juxt #(get-in % [:assumption :id]) identity)) required)
        ids (set (keys by-id))]
    (when-not (and (vector? expected) (nil? (meta expected))
                   (= (count ids) (count expected))
                   (= ids (set (map #(get-in % [:assumption :id]) expected))))
      (reject! :reservation-release-premise-set-mismatch))
    (doseq [offered expected]
      (match-premise! (get by-id (get-in offered [:assumption :id])) offered))
    {:status :current-release-premises-matched
     :required-premise-ids ids :open-premise-ids ids
     :premise-fingerprints (set (map :premise-fingerprint required))
     :native-confinement :not-established :lifecycle-isolation :not-established
     :discharge-state :open :premise-acceptance :not-performed
     :writer-exclusion :not-established :release-authority :none}))

(defn match-current-release-premises!
  "Check the complete exact selection; never accept a subset or issue authority."
  [system assembly delegate slot expected]
  (match-release-premises! (prepare-release-premises! system assembly delegate slot) expected))

(defn require-writer-isolation!
  "Fail closed at the selected private activation boundary. A supplied
   release selection must contain all five canonical open premises. Even
   exact applicability is not proof or accepted trust."
  ([system assembly delegate slot]
   (require-writer-isolation! system assembly delegate slot nil))
  ([system assembly delegate slot expected]
   (let [report (assoc (qualification-report! system assembly delegate slot)
                       :required-premise-ids (set (map first (original-specifications))))
         report (if (some? expected)
                  (assoc report :release-premises
                         (match-release-premises! (release-premises! system assembly delegate slot report) expected))
                  report)]
     (throw (ex-info "Selected Reservation writer isolation is not qualified."
                     {:error/type ::writer-isolation-unqualified
                      :reason (cond
                                (not= :matched (:owner report)) :selected-owner-unobserved
                                (= :raw-owner-access-present (get-in report [:paths :raw-provider :status]))
                                :raw-provider-exclusion-not-established
                                :else :writer-isolation-not-established)
                      :report report})))))
