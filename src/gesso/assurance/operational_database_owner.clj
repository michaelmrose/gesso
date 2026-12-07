(ns gesso.assurance.operational-database-owner
  "Selected candidate readiness and live owner binding, not continuous exclusion."
  (:require [clojure.string :as str]
            [gesso.assurance.writer-isolation-requirements :as requirements]
            [gesso.live.outbox.host :as host]))

(def premise :gesso.assurance.reference-writer-isolation/database-owner-binding)
(def duty [:writer-premise premise])
(def requirement
  {:proposition [:gesso.assurance.reference-writer-isolation/declared-owner-and-database-match-actual-protected-store]
   :dependencies #{} :required-subject :exact-installed-deployment
   :required-interval :one-owned-generation-from-acquisition-through-close})

(defn original-duty? [assessment]
  (= requirement (get-in assessment [:requirements :writer-premises premise])))

(defn- reject! [reason]
  (throw (ex-info "Operational database-owner binding refused." {:reason reason})))

(defn prepare! [options]
  (let [{:keys [source-id writer-isolation local-custody xtdb-config]} options
        config {:source-id source-id :writer-isolation writer-isolation
                :local-custody local-custody :xtdb-config xtdb-config
                :mapped-writer-policy true}]
    (when-not (and (string? source-id) (not (str/blank? source-id))
                   (= (set (map first (requirements/specifications))) (:premise-ids writer-isolation)))
      (reject! :invalid-owner-declaration))
    (let [network (host/observe-deployment-store! config)]
      (when-not (= {:uid (:uid local-custody) :gid (:gid local-custody)
                    :network-namespace (:network-namespace local-custody)
                    :confinement :matched :topology :loopback-only :external-exclusion :not-established}
                   network)
        (reject! :owner-network-observation-mismatch))
      {:scope :selected-database-owner-readiness :source-id source-id
       :writer-isolation writer-isolation :local-custody local-custody
       :xtdb-config xtdb-config :live-binding :not-observed})))

(defn prepared? [options]
  (try (boolean (prepare! options))
       (catch clojure.lang.ExceptionInfo _ false)))

(defn require-live!
  "Reobserve the actual registered host under its owner lock. The database
   label is the accepted deployment declaration, bound to the actual local
   directory and initialization identities; not an external attestation."
  [options owner observation]
  (let [system (:system owner)
        config (get system host/config-key)
        declaration (select-keys options [:source-id :writer-isolation :local-custody :xtdb-config])
        live (host/read-local-store-binding! system)
        root (get-in observation [:installation :initialization-root])
        generation (or (:worker-ref observation) (get-in observation [:activation :worker-ref]))
        custody (:local-custody options)]
    (when-not (and (= declaration (select-keys config (keys declaration)))
                   (= :trust-open-premises (get-in declaration [:writer-isolation :acceptance]))
                   (= :matched-local-store-owner (:status live))
                   (string? generation) (not (str/blank? generation)) (= generation (:generation live))
                   (= (:source-id options) (:source-id live) (:source-id root))
                   (= (get-in options [:writer-isolation :deployment-id]) (get-in live [:deployment-ids :writer-isolation]))
                   (= (:directory-identities custody) (:directory-identities live))
                   (= {:uid (:uid custody) :gid (:gid custody) :network-namespace (:network-namespace custody)
                       :confinement :matched :topology :loopback-only :external-exclusion :not-established}
                      (:active-network live))
                   (= :selected-initialization-root (:scope root))
                   (= :matched (:manifest-envelope root) (:initialization-envelope root))
                   (= (select-keys root [:source-id :manifest-tx-id :initialization-tx-id :system-time :initialization-fingerprint])
                      (:initialization live))
                   (= :none (:authority live)) (= :not-issued (:certificate live))
                   (= :not-established (:continuous-isolation live)))
      (reject! :installed-database-owner-mismatch))
    {:scope :selected-live-database-owner :database-id (get-in declaration [:writer-isolation :database-id])
     :observation live :premise-acceptance :explicit-declaration-only :proof-discharge :not-performed}))
