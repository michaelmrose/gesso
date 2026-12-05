(ns gesso.assurance.operational-writer-ingress
  "Reviewed selected writer entry points and owner-local callback inventory.
   Source review and a current installation snapshot are not writer exclusion."
  (:require [clojure.set :as set]
            [gesso.live.outbox.host :as host]
            [gesso.live.consistency.xtdb :as xtdb]))

;; The dispositions describe duties of the selected deployment, not proved
;; reachability or authorization. Retain lifecycle and bypass entries even
;; when a particular host has no such callback configured.
(def ^:private reviewed
  {:model-plan {:sources '[gesso.model.tx/transact! gesso.model.tx/transact-with-outbox!]
                :phase :operation :duty :mediate}
   :adapter {:sources '[gesso.live.consistency.xtdb/execute-tx!
                       gesso.live.consistency.xtdb/submit-tx!
                       gesso.live.consistency.xtdb/execute-tx-from!
                       gesso.live.consistency.xtdb/submit-tx-from!
                       gesso.live.consistency.xtdb/execute-tx-task
                       gesso.live.consistency.xtdb/submit-tx-task]
             :phase :operation :duty :mediate}
   :manifest {:sources '[gesso.live.outbox.publication-manifest/require-compatible!]
              :phase :startup :duty :mediate}
   :mapped-initializer {:sources '[gesso.live.outbox.writer-policy/activate-policy!
                                  gesso.live.outbox.initialization/initialize-and-readback!]
                        :phase :startup :duty :mediate}
   :reservation-bootstrap {:sources '[gesso.assurance.example.physical-single-node-proving/initialize-slot!
                                     gesso.assurance.example.physical-single-node-proving/selected-submission-policy!]
                           :phase :startup :duty :mediate-or-exclude}
   :reservation-operation {:sources '[gesso.assurance.example.physical-single-node-proving/execute-slot!
                                     gesso.assurance.example.physical-single-node-proving/selected-submission-policy!]
                           :phase :operation :duty :mediate}
   :lease {:sources '[gesso.live.outbox.acquisition/acquire-pending!
                     gesso.live.outbox.acquisition/reclaim-expired!]
           :phase :worker :duty :mediate}
   :acknowledgment {:sources '[gesso.live.outbox.acknowledgment/acknowledge-dispatch!]
                     :phase :worker :duty :mediate}
   :owner-lifecycle {:sources '[gesso.live.outbox.host/start-xtdb!
                               gesso.live.outbox.host/stop-xtdb!
                               gesso.live.outbox.biff/stop-module!
                               gesso.live.outbox.biff/recover-module!]
                     :phase :lifecycle :duty :qualify-continuous-mediation}
   :history-callbacks {:sources '[gesso.live.outbox.history-controller/start!
                                 gesso.live.outbox.host/audit-history!]
                       :phase :lifecycle :duty :exclude-unmediated-callback-writes}
   :raw-provider {:sources '[xtdb.api/execute-tx xtdb.api/submit-tx]
                  :phase :any :duty :exclude-unmediated-access}
   :alternate-jdbc {:sources '[java.sql.Connection javax.sql.DataSource]
                    :phase :any :duty :exclude-unmediated-access}
   :biff-provider {:sources '[com.biffweb.xtdb/execute-tx com.biffweb.xtdb/submit-tx]
                   :phase :any :duty :exclude-unmediated-access}
   :mediated-diagnostic {:sources '[gesso.model.resolution-observation/execute-physical!]
                         :phase :any :duty :mediate}
   :diagnostic-provider {:sources '[gesso.model.tx-refinement-xtdb/execute-definitively!
                                  gesso.assurance.proof.xtdb-restricted-submission-gateway/prepare-one-shot!
                                  gesso.assurance.proof.issued-executor-ledger-join/observe-issued-ledger-join!]
                         :phase :any :duty :exclude-unmediated-access}
   :external-storage {:sources [] :phase :any :duty :exclude-external-writers}})

(defn reviewed-entry-points [] reviewed)

(defn- callback-bindings
  "Only explicit function-valued leaves in selected map/vector configuration.
   Opaque objects, Vars, closure captures and dependency effects remain open."
  [path value]
  (cond
    (fn? value) [[path value]]
    (map? value) (mapcat (fn [[k v]] (callback-bindings (conj path k) v)) value)
    (vector? value) (mapcat (fn [i v] (callback-bindings (conj path i) v)) (range) value)
    :else []))

(defn- compare-callback-bindings [expected-config actual-config excluded-paths]
  (let [required (apply dissoc (into {} (callback-bindings [] expected-config)) excluded-paths)
        actual (apply dissoc (into {} (callback-bindings [] actual-config)) excluded-paths)
        r (set (keys required)) a (set (keys actual))]
    {:required r :observed a
     :missing (set/difference r a) :unexpected (set/difference a r)
     :mismatched (into #{} (remove #(identical? (get required %) (get actual %)))
                       (set/intersection r a))}))

(defn- matched-callbacks? [{:keys [missing unexpected mismatched]}]
  (and (empty? missing) (empty? unexpected) (empty? mismatched)))

(defn compare-claim-startup-config!
  "Compare the actual raw host input before acquisition to the original
   selected Claim deployment. No publication-generated rules exist yet.
   The trusted pre-traffic checker is outside this comparison; private
   activation is not. Never call the observed functions."
  [expected-config actual-config]
  (when-not (map? expected-config)
    (throw (ex-info "Expected original deployment configuration."
                    {:error/type ::invalid-callback-config})))
  (let [excluded #{[:pre-traffic-check!]}
        profile-matched? (and (map? actual-config)
                              (= (:assembled-publication expected-config)
                                 (:assembled-publication actual-config)))
        bindings (compare-callback-bindings expected-config actual-config excluded)]
    (assoc bindings
           :phase :pre-acquisition :owner :not-acquired
           :scope :selected-claim-deployment-callbacks :excluded-paths excluded
           :publication-selection (if profile-matched? :matched :unobserved-or-mismatched)
           :status (if (and profile-matched? (matched-callbacks? bindings))
                     :matched :incomplete-or-mismatched)
           :callback-body-exclusion :not-established :authority :none :certificate :not-issued)))

(defn- compare-config-callbacks* [system assembly delegate expected-config excluded-paths]
  (when-not (map? expected-config)
    (throw (ex-info "Expected original deployment configuration."
                    {:error/type ::invalid-callback-config})))
  (let [owned? (host/installed-binding-matches? system assembly delegate)
        config (when owned? (get system host/config-key))
        profile-matched? (= (:assembled-publication expected-config) (:assembled-publication config))
        explicit-config (if (and profile-matched? (:assembled-publication config)
                                 (not (contains? (:live-options expected-config) :rules)))
                          (update config :live-options dissoc :rules)
                          config)
        bindings (compare-callback-bindings expected-config (when owned? explicit-config) excluded-paths)]
    (assoc bindings
           :owner (if owned? :current :unobserved)
           :publication-selection (if (and owned? profile-matched?) :matched :unobserved-or-mismatched)
           :status (if (and owned? profile-matched? (matched-callbacks? bindings))
                     :matched :incomplete-or-mismatched)
           :callback-body-exclusion :not-established :authority :none :certificate :not-issued)))

(defn compare-config-callbacks!
  "Compare explicit installed configuration callbacks to original trusted
   deployment inputs. Exclude generated publication rules only for the
   matching selected profile. Never invoke or return executable values."
  [system assembly delegate expected-config]
  (compare-config-callbacks* system assembly delegate expected-config #{}))

(defn compare-claim-config-callbacks!
  "Compare Claim's deployment configuration during its pre-traffic check.
   The invoking checker itself is outside this observation, not qualified.
   The independent private activation callback remains in scope. This does
   not establish that startup callbacks were never invoked before checking."
  [system assembly delegate expected-config]
  (let [excluded #{[:pre-traffic-check!]}]
    (assoc (compare-config-callbacks* system assembly delegate expected-config excluded)
           :scope :selected-claim-deployment-callbacks
           :excluded-paths excluded)))

(defn observe!
  "Inventory selected entry points on the exact current host. No callbacks
   are invoked. A retired or copied owner supplies no installation evidence."
  [system assembly delegate]
  (let [owned? (host/installed-binding-matches? system assembly delegate)
        config (when owned? (get system host/config-key))
        server (when owned? (get-in assembly [:operation-acquisition-assembly :execution-assembly :server]))
        node (when owned? (:xtdb/connectable system))
        token (when owned? (:gesso.live.outbox.host/mapped-policy-token system))
        mapped? (and token (:mapped-writer-policy config)
                     (identical? token (xtdb/current-submission-policy-token node))
                     (= :open (:phase (xtdb/owned-submission-policy-state node token))))]
    {:scope :selected-protected-writer-ingress
     :owner (if owned? :current :unobserved)
     :reviewed-entry-points reviewed
     :operation-executors (if owned? (set (keys (:operations server))) #{})
     :explicit-config-callbacks (if owned? (into #{} (map first) (callback-bindings [] config)) #{})
     :principal-callback (if (and owned? (fn? (:principal-fn server))) :present :unobserved)
     :delegate-callback (if owned? :present :unobserved)
     :adapter-policy (cond (not owned?) :unobserved
                           mapped? :current-mapped
                           (xtdb/current-submission-policy-token node) :other-registered
                           :else :unregistered)
     :raw-owner-connectable (if (and owned? node) :present :unobserved)
     :bootstrap (cond (not owned?) :unobserved mapped? :mapped-initializer
                      :else :unqualified)
     :callback-body-exclusion :not-established
     :continuous-mediation :not-established
     :complete-writer-coverage :not-established
     :authority :none :certificate :not-issued}))
