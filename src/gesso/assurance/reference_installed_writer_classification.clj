(ns gesso.assurance.reference-installed-writer-classification
  "Bind the reviewed classification to one current mapped-policy generation.
   The result is diagnostic, not a durable capability or physical closure."
  (:require [gesso.assurance.reference-writer-classification :as classification]
            [gesso.assurance.reference-mapped-decoder :as decoder]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.writer-policy :as policy]
            [gesso.model.inductive-plan :as induction]))

(def profile :conditional-installed-writer-classification-v1)
(def ^:private original-classification classification/derive!)
(def ^:private original-decoder decoder/compare-issued-closed!)
(def ^:private original-admission induction/require-current-mapped-admission!)
(def ^:private original-init induction/check-mapped-initialization!)
(def ^:private original-token xtdb/current-submission-policy-token)
(def ^:private original-root policy/activated-policy-root)
(def ^:private original-owned-state xtdb/owned-submission-policy-state)

(defn- boundaries! []
  (when-not (and (identical? original-classification classification/derive!)
                 (identical? original-decoder decoder/compare-issued-closed!)
                 (identical? original-admission induction/require-current-mapped-admission!)
                 (identical? original-init induction/check-mapped-initialization!)
                 (identical? original-token xtdb/current-submission-policy-token)
                 (identical? original-root policy/activated-policy-root)
                 (identical? original-owned-state xtdb/owned-submission-policy-state))
    (throw (ex-info "Substituted installed classification boundary" {:reason :installed-classification-boundary-replaced}))))

(defn- reject! [reason]
  (throw (ex-info "Unqualified installed writer classification" {:reason reason})))

(defn- ingress-account [classified description initializer]
  ;; Review the known ingress, not an exhaustive capability census. Include
  ;; infrastructure outside the abstract invariant in the store boundary.
  (let [domain (:protected-tables classified)
        mapped-tables (disj domain :gesso_commands)
        seed-tables (into #{} (map second) initializer)
        infrastructure #{:gesso_initializations :gesso_publication_manifests
                         :gesso_transition_evidence :gesso_live_outbox}
        premise #(keyword "gesso.assurance.reference-writer-isolation" (name %))
        local (premise :in-process-writer-exclusion)
        external (premise :external-writer-exclusion)
        storage (premise :storage-and-log-writer-exclusion)]
    {:status :deployment-isolation-required
     :inventory-scope :reviewed-ingress-not-exhaustive
     :protected-store-tables (into (into domain infrastructure) seed-tables)
     :mediated {:alternatives (:journal-writing-alternatives classified)
                :read-only-alternatives (:read-only-alternatives classified)
                :policy-branches (:reviewed-policy-branches classified)
                :submission :exact-registered-node-or-issued-adapter
                :initializer {:seed-write-tables seed-tables
                              :write-tables (conj seed-tables :gesso_initializations)
                              :empty-table-guards (into (into mapped-tables seed-tables)
                                                       #{:gesso_commands :gesso_live_outbox :gesso_transition_evidence})
                              :restart :exact-retained-root-not-reinitialization}
                :auxiliary-tables (:auxiliary-tables description)}
     :unmediated-paths
     {:raw-provider {:status :known-owner-bypass :premise local}
      :alternate-connectable {:status :known-owner-bypass :premise local}
      :biff-execute {:status :known-owner-bypass :premise local}
      :biff-submit {:status :known-owner-bypass :premise local}
      :diagnostic-provider-calls {:status :reviewed-not-excluded :premise local}
      :external-provider-clients {:status :not-excluded :premise external}
      :storage-log-restore {:status :not-excluded :premise storage}}
     :required-open-premises #{local external storage (premise :database-owner-binding)
                               (premise :lifecycle-isolation)}
     :premise-interval :acquisition-through-drain-and-close
     :closure :not-established :authority :none}))

(defn derive!
  "Recheck the exact issued admission, registered decoder and mapping, then
   match the live policy's captured manifest/initializer cut. Recheck the
   open owned generation after the derivation. A fenced registration is
   not an open writer policy. No independent retained-history survey,
   future activation guarantee, or proof of absence of bypass writers."
  [node admission source declarations fingerprint cases]
  (let [base {:profile profile :authority :none :certificate :not-issued
              :proof-discharge :not-performed :writer-coverage :not-established
              :universal-refinement :not-established}]
    (try
      (boundaries!)
      (let [token (original-token node)
            {:keys [observation root] :as activation} (when token (original-root node admission token))]
        (when-not activation (reject! :missing-current-mapped-activation))
        (when-not (= :open (:phase (original-owned-state node token)))
          (reject! :installed-owned-policy-not-open))
        (let [description (original-admission admission source)
              decoded (original-decoder admission source declarations)
              classified (original-classification source declarations fingerprint cases)
              mappings (:operation-mappings description)
              identities (:alternative-identities classified)
              {:keys [initializer descriptor]} root
              {:keys [source-id manifest-tx-id initialization-tx-id system-time]} observation
              checked (original-init admission initializer)]
          (when-not (and (= :conditional-declared-writer-classification (:status classified))
                         (= :complete (:declared-alternative-coverage classified))
                         (= :matched (:status decoded))
                         (= :matched-issued-closed-construction (:closed-decoder-binding decoded))
                         (= fingerprint (:catalog-fingerprint description) (:catalog-fingerprint classified)
                            (:catalog-fingerprint decoded) (:catalog-fingerprint observation))
                         (= (:induction-fingerprint description) (:induction-fingerprint decoded))
                         (= (:target-map source) (:target-map description))
                         (= (set (keys mappings)) (set (keys identities)))
                         (every? (fn [[id m]]
                                   (and (= (:fingerprint m) (get-in identities [id :mapping-fingerprint]))
                                        (= (:transition-fingerprint m) (get-in identities [id :transition-fingerprint])))) mappings)
                         (= (:protected-tables classified) (conj (:tables checked) :gesso_commands))
                         (every? #{:gesso_live_outbox} (:auxiliary-tables description)))
            (reject! :installed-catalog-or-footprint-mismatch))
          (when-not (and (= :matched (:manifest-envelope observation) (:initialization-envelope observation))
                         (= :checked-supplied-projection (:physical-correspondence observation))
                         (string? source-id) (seq source-id) (string? descriptor) (seq descriptor)
                         (integer? manifest-tx-id) (integer? initialization-tx-id)
                         (<= 0 manifest-tx-id) (< manifest-tx-id initialization-tx-id)
                         (instance? java.time.Instant system-time)
                         (= (select-keys checked [:catalog-fingerprint :case-fingerprint :initialization-fingerprint])
                            (select-keys observation [:catalog-fingerprint :case-fingerprint :initialization-fingerprint])))
            (reject! :installed-initialization-root-mismatch))
          (boundaries!)
          (when-not (and (identical? token (original-token node))
                         (= activation (original-root node admission token)))
            (reject! :installed-generation-changed))
          (when-not (= :open (:phase (original-owned-state node token)))
            (reject! :installed-owned-policy-not-open))
          (merge base {:status :conditional-current-installed-writer-classification
                       :scope :one-current-local-mapped-policy-generation
                       :owned-policy-phase :open
                       :lifecycle-evidence :open-owned-generation-at-qualification
                       :continuous-mediation :not-established
                       :catalog-fingerprint fingerprint :induction-fingerprint (:induction-fingerprint description)
                       :declared-alternative-coverage :complete
                       :alternative-identities identities :protected-tables (:protected-tables classified)
                       :reviewed-policy-branches (:reviewed-policy-branches classified)
                       :reviewed-sources (:reviewed-sources classified)
                       :ingress-account (ingress-account classified description initializer)
                       :activation-root (select-keys observation [:source-id :manifest-tx-id :initialization-tx-id
                                                                  :system-time :initialization-fingerprint])
                       :remaining-conditions (into (:remaining-conditions classified)
                                                   #{:faithful-captured-activation-and-retained-root
                                                     :complete-post-initialization-transaction-and-observation-coverage
                                                     :continued-exact-policy-mediation})})))
      (catch clojure.lang.ExceptionInfo e
        (assoc base :status :not-established :reason (or (:reason (ex-data e)) :unqualified-installed-classification))))))
