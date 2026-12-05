(ns gesso.assurance.operational-installation-inventory
  "Selected owner-local installation review, not physical dispatch proof."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.invalidation :as invalidation]
            [gesso.live.model :as live-model]
            [gesso.live.progression :as progression]
            [gesso.live.source :as live-source]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.writer-policy :as writer]
            [gesso.model.inductive-plan :as induction]))

(def ^:private route-selectors
  {:command-route :assembled-operations
   :fragment-route :assembled-fragments
   :stream-route :assembled-sse})

(defn- observe-routes [app system assembly delegate]
  (let [prepared (source/compare-prepared-routes! app
                  (:operation-acquisition-assembly assembly))
        required (:required-routes prepared)
        owned? (host/installed-binding-matches? system assembly delegate)
        config (when owned? (get system host/config-key))
        observed (if owned?
                   (into {} (filter (fn [[[_ kind _] _]]
                                      (contains? config (route-selectors kind))))
                         (:observed-routes prepared)) {})
        missing (set/difference (set (keys required)) (set (keys observed)))
        unexpected (set/difference (set (keys observed)) (set (keys required)))
        mismatched (into #{} (filter #(not= (get required %) (get observed %)))
                         (set/intersection (set (keys required)) (set (keys observed))))]
    {:application app :scope :selected-owner-local-installation
     :host (if owned? :matched :unobserved)
     :required-routes required :observed-routes observed
     :missing missing :unexpected unexpected :mismatched mismatched
     :status (if (and owned? (= required observed))
               :selected-installation-matched :incomplete-or-mismatched)
     :physical-dispatch :not-observed :complete-writer-coverage :not-established
     :authority :none :certificate :not-issued}))

(defn require-effect-bindings!
  "Compare selected installed effects to original trusted deployment inputs.
   This is identity correspondence, not proof of callback behavior."
  [system assembly delegate {:keys [executors principal-fn compiled transport-options mapped-policy]}]
  (let [owned? (host/installed-binding-matches? system assembly delegate)
        product (:operation-acquisition-assembly assembly)
        server (get-in product [:execution-assembly :server])
        acquisition (:acquisition-assembly product)
        config (get system host/config-key)
        actual-executors (into {} (map (fn [[op entry]] [op (:execute! entry)])) (:operations server))
        transport-keys [:assembled-operations :assembled-fragments :assembled-sse]
        matches {:executor (and owned? (seq executors)
                                (= (set (keys executors)) (set (keys actual-executors)))
                                (every? (fn [[op executor]]
                                          (and (fn? executor) (identical? executor (get actual-executors op)))) executors))
                 :principal (and owned? (fn? principal-fn) (identical? principal-fn (:principal-fn server)))
                 :reader (and owned? (some? compiled) (identical? compiled (:live-app acquisition))
                              (seq (:realizations acquisition))
                              (every? #(identical? compiled (:live-app %)) (vals (:realizations acquisition))))
                 :dispatch (and owned? (= (set transport-keys) (set (keys transport-options)))
                                (= transport-options (select-keys config transport-keys)))
                 :initializer (and owned? (= mapped-policy (:mapped-writer-policy config)))}
        report {:status (if (every? true? (vals matches)) :matched :incomplete-or-mismatched)
                :bindings (into {} (map (fn [[k v]] [k (if v :matched :unobserved-or-mismatched)])) matches)
                :initializer-scope (if mapped-policy :selected-mapped-policy :no-mapped-initializer)
                :authority :none :certificate :not-issued}]
    (when-not (= :matched (:status report))
      (throw (ex-info "Selected installed effect bindings differ from their declarations."
                      {:error/type ::effect-binding-mismatch :report report})))
    report))

(defn require-claim-acquisition-bindings!
  "Compare the exact selected assembly and delegate at the raw host entry.
   This is identity correspondence, not proof of either implementation."
  [expected-assembly expected-delegate actual-assembly actual-delegate]
  (let [mismatched (cond-> #{}
                     (not (and (some? expected-assembly)
                               (identical? expected-assembly actual-assembly))) (conj :assembly)
                     (not (and (fn? expected-delegate)
                               (identical? expected-delegate actual-delegate))) (conj :delegate))]
    (when (seq mismatched)
      (throw (ex-info "Selected Claim acquisition bindings differ from their declaration."
                      {:error/type ::acquisition-binding-mismatch
                       :report {:scope :selected-claim-acquisition-bindings :phase :pre-acquisition
                                :owner :not-acquired :status :incomplete-or-mismatched
                                :mismatched mismatched :authority :none :certificate :not-issued}})))
    true))

(defn require-claim-source-id!
  "Require the original source identifier before acquisition. The installed
   source, durable manifest and initialization root are checked separately."
  [expected actual]
  (when-not (and (string? expected) (not (str/blank? expected)) (= expected actual))
    (throw (ex-info "Selected Claim source identifier differs from its declaration."
                    {:error/type ::source-config-mismatch
                     :report {:scope :selected-claim-source-id :phase :pre-acquisition
                              :owner :not-acquired :status :incomplete-or-mismatched
                              :authority :none :certificate :not-issued}})))
  true)

(defn require-claim-provider-config!
  "Compare the selected raw XTDB configuration with the original deployment
   input. This is configuration correspondence, not physical store identity,
   effective provider configuration, or a proof of retained-root custody."
  [expected actual phase]
  (let [matched? (and (map? expected) (map? actual) (= expected actual))
        report {:scope :selected-claim-provider-config :phase phase
                :status (if matched? :matched :incomplete-or-mismatched)
                :physical-provider-correspondence :not-established
                :authority :none :certificate :not-issued}]
    (when-not matched?
      (throw (ex-info "Selected Claim provider configuration differs from its declaration."
                      {:error/type ::provider-config-mismatch :report report})))
    report))

(defn require-claim-deployment-config!
  "Compare the entire selected raw configuration, including presence of keys.
   At installed observation only, omit the rules generated by the host from
   the selected publication profile. Callback identities are independently
   checked; equality is not effective configuration or behavior proof."
  [expected actual phase]
  (let [generated? (and (= :installed-config phase)
                        (map? expected) (map? actual)
                        (contains? expected :assembled-publication)
                        (= (:assembled-publication expected) (:assembled-publication actual))
                        (not (contains? (:live-options expected) :rules))
                        (vector? (get-in actual [:live-options :rules])))
        observed (if generated? (update actual :live-options dissoc :rules) actual)
        fields (set/union (if (map? expected) (set (keys expected)) #{}) (if (map? observed) (set (keys observed)) #{}))
        different (into #{} (remove #(and (= (and (map? expected) (contains? expected %)) (and (map? observed) (contains? observed %)))
                                         (= (get expected %) (get observed %)))) fields)
        matched? (and (map? expected) (map? observed) (empty? different)
                      (or (not= :installed-config phase) generated?))
        report {:scope :selected-claim-deployment-config :phase phase
                :status (if matched? :matched :incomplete-or-mismatched)
                :different-fields different
                :generated-publication-rules (if generated? :excluded :not-excluded)
                :effective-config-correspondence :not-established
                :authority :none :certificate :not-issued}]
    (when-not matched?
      (throw (ex-info "Selected Claim deployment configuration differs from its declaration."
                      {:error/type ::deployment-config-mismatch :report report})))
    report))

(defn require-claim-worker-bindings!
  "Observe the original managed lifecycle's captured inputs on the exact
   installed owner. This is root binding correspondence, not a proof of
   scheduler execution, successor correctness or physical dispatch."
  [system assembly delegate]
  (let [owned? (host/installed-binding-matches? system assembly delegate)
        config (when owned? (get system host/config-key))
        handle (when owned? (get system managed/handle-key))
        lifecycle? (instance? gesso.live.outbox.lifecycle.Lifecycle handle)
        ^gesso.live.outbox.lifecycle.Lifecycle root (when lifecycle? handle)
        members (when lifecycle? (lifecycle/managed-lineage-members root))
        ctx (:rules-context config)
        expected-opts (when (and owned? (map? (:worker-options config)))
                        (lifecycle/effective-worker-options (:worker-options config)))
        matches {:owner owned?
                 :managed-root (and lifecycle? (seq members))
                 :node (and lifecycle? (some? (:xtdb/connectable system))
                            (identical? (:xtdb/connectable system) (.-node root)))
                 :live-runtime (and lifecycle? (some? (:gesso.live/system system))
                                    (identical? (:gesso.live/system system) (.-system root)))
                 :rules-context (and lifecycle? (map? ctx)
                                     (identical? ctx (get system managed/context-key))
                                     (identical? ctx (.-ctx root)))
                 :source (and lifecycle? (string? (:source-id config))
                              (= (:source-id config) (get system managed/source-id-key)
                                 (.-expected-source-id root)))
                 :worker-id (and lifecycle? (string? (get-in config [:worker-options :worker-id]))
                                 (= (get-in config [:worker-options :worker-id])
                                    (:worker-id (lifecycle/status root))
                                    (:worker-id (.-options root))))
                 :worker-options (and lifecycle? expected-opts
                                      (= expected-opts (.-options root))
                                      (= expected-opts (lifecycle/effective-worker-options
                                                        (get system managed/options-key))))}
        mismatched (into #{} (keep (fn [[field matched?]] (when-not matched? field))) matches)
        report {:scope :selected-claim-worker-root :phase :installed-config
                :status (if (empty? mismatched) :matched :incomplete-or-mismatched)
                :mismatched mismatched :physical-dispatch :not-observed
                :authority :none :certificate :not-issued}]
    (when (seq mismatched)
      (throw (ex-info "Selected Claim worker captured different installation inputs."
                      {:error/type ::worker-binding-mismatch :report report})))
    report))

(defn- publication-rule-refusal! [failure]
  (throw (ex-info "Selected Claim publication rules differ from the installed Live expansion."
                  {:error/type ::publication-rule-mismatch
                   :report {:scope :selected-claim-publication-rules
                            :phase :installed-config :status :incomplete-or-mismatched
                            :failure failure :authority :none :certificate :not-issued}})))

(defn- rejects-publication-change? [runtime ctx change reason]
  (try
    (live/expand runtime ctx change)
    false
    (catch clojure.lang.ExceptionInfo e
      ;; The canonical invalidation layer wraps rule expansion exceptions.
      (let [data (some-> e ex-cause ex-data)]
        (and (= :gesso.live.outbox/invalid-model-publication (:error/type data))
             (= reason (:reason data)))))))

(defn- require-publication-source! [runtime configured]
  ;; The selected host owns its source. Compare the effective settings used
  ;; by source admission and fanout, not just the core configuration copy.
  (let [expected (merge live-source/default-options (:source-options configured))
        source (:source runtime)
        settings (disj (set (keys live-source/default-options)) :id :on-error)]
    (when-not (and (= (live/prepare-options! configured) (:options runtime))
                   (true? (get-in runtime [:owned :source]))
                   (nil? (get-in runtime [:options :source]))
                   (map? source) (instance? clojure.lang.IDeref (:closed? source))
                   (not (live-source/closed? source))
                   (some? (:id source))
                   (or (nil? (:id expected)) (= (:id expected) (:id source)))
                   (= (select-keys expected settings) (select-keys source settings))
                   (contains? source :on-error)
                   (identical? (:on-error expected) (:on-error source)))
      (publication-rule-refusal! :effective-source))))

(defn require-claim-publication-rules!
  "Observe the actual current owner's compiled Live rules and sample their
   expansion against the original selected graph. No invalidations are emitted.
   Finite synthetic probes are not proof of arbitrary callback behavior."
  [system assembly delegate compiled publication]
  (when-not (host/installed-binding-matches? system assembly delegate)
    (publication-rule-refusal! :owner))
  (let [runtime (:gesso.live/system system)
        raw (get-in system [host/config-key :live-options :rules])
        effective (:rules runtime)
        subjects (:subject-keys publication)
        ctx (get-in system [host/config-key :rules-context])]
    (when-not (and (map? runtime) (instance? clojure.lang.IDeref (:closed? runtime))
                   (not (live/closed? runtime))
                   (vector? raw) (= 1 (count raw))
                   (= #{:when :expand} (set (keys (first raw))))
                   (every? fn? (vals (first raw)))
                   (invalidation/compiled-rules? effective)
                   (= raw effective (get-in runtime [:options :rules]))
                   (every? #(identical? (get (first raw) %) (get (first effective) %))
                           [:when :expand]))
      (publication-rule-refusal! :effective-rules))
    (require-publication-source! runtime (get-in system [host/config-key :live-options]))
    (when-not (and (seq subjects) (= (set (keys subjects)) (set (keys (:graph compiled)))))
      (publication-rule-refusal! :original-topics))
    (let [ids ["gesso-publication-probe" :gesso.assurance/probe 42
               (java.util.UUID/fromString "00000000-0000-0000-0000-000000000042")]
          requirement (progression/requirement {:source :publication-probe :tx-id "42"})
          unknown (first (remove #(contains? subjects %)
                                 (map #(keyword "gesso.assurance.publication-probe" (str %)) (range))))]
      (doseq [[topic field] subjects id ids]
        (let [change {:topic topic :id id :progression requirement :change/kind :updated}
              expected (mapv #(assoc % :progression requirement)
                             (live-model/expand-change compiled ctx (assoc change field id)))
              actual (try (live/expand runtime ctx change)
                          (catch clojure.lang.ExceptionInfo _ ::expansion-failed))]
          (when-not (and (seq expected) (= expected actual))
            (publication-rule-refusal! :known-expansion))))
      (when-not (rejects-publication-change? runtime ctx {:topic unknown :id (first ids)} :unknown-change-topic)
        (publication-rule-refusal! :unknown-topic))
      (doseq [[topic field] subjects]
        (when-not (rejects-publication-change? runtime ctx {:topic topic :id ""} :invalid-subject)
          (publication-rule-refusal! :invalid-subject))
        ;; A declaration using :id itself has no separate conflicting field.
        (when (and (not= :id field)
                   (not (rejects-publication-change? runtime ctx
                          (assoc {:topic topic :id (first ids)} field "different") :conflicting-subject-field)))
          (publication-rule-refusal! :conflicting-subject)))
      {:scope :selected-claim-publication-rules :phase :installed-config
       :status :matched :effective-rules :matched-compiled-callbacks
       :effective-source :matched-owned-options
       :known-topics (set (keys subjects)) :positive-probes (* (count subjects) (count ids))
       :negative-probes (+ 1 (count subjects) (count (remove #{:id} (vals subjects))))
       :progression :matched-synthetic-requirement :physical-dispatch :not-observed
       :authority :none :certificate :not-issued})))

(defn require-claim-startup-config!
  "Require the original callback bindings before any host acquisition.
   This check has no owner, and grants no release or installation authority."
  [expected-config actual-config]
  (let [report (ingress/compare-claim-startup-config! expected-config actual-config)]
    (when-not (= :matched (:status report))
      (throw (ex-info "Selected Claim startup callbacks differ from their declarations."
                      {:error/type ::config-callback-mismatch :report report})))
    report))

(defn require-claim-config-callbacks!
  "Require original explicit deployment callbacks on the current Claim owner.
   The original selected pre-traffic checker is included in this observation."
  [system assembly delegate expected-config]
  (let [report (ingress/compare-claim-config-callbacks! system assembly delegate expected-config)]
    (when-not (= :matched (:status report))
      (throw (ex-info "Selected Claim configuration callbacks differ from their declarations."
                      {:error/type ::config-callback-mismatch :report report})))
    report))

(defn observe-claim!
  "Inspect the exact current owner, assembly and delegate, not a copied
   configuration or a prepared backbone alone. The host installs the selected
   wrappers before its owner check. No route or writer is invoked. This is a
   snapshot, not a lease, and cannot establish exclusion of other writers."
  [system assembly delegate admission]
  (let [original (model/model-source)
        routes (observe-routes requirements/application-id system assembly delegate)
        owned? (= :matched (:host routes))
        node (when owned? (:xtdb/connectable system))
        token (when owned? (:gesso.live.outbox.host/mapped-policy-token system))
        current? (and owned? (some? token)
                      (identical? admission (:gesso.live.outbox.host/mapped-admission system))
                      (= :open (:phase (xtdb/owned-submission-policy-state node token)))
                      (some? (writer/activated-policy-root node admission token)))
        targets (if current? (:target-map (induction/describe-mapped-admission admission)) {})
        expected (:target-map original)
        matched? (and (= :selected-installation-matched (:status routes))
                      current? (= expected targets))]
    (assoc routes
           :source-fingerprint (:source-fingerprint (requirements/describe! original))
           :writer-generation (if current? :current-mapped :unobserved)
           :required-targets expected :observed-targets targets
           :writer-ingress (ingress/observe! system assembly delegate)
           :status (if matched? :selected-installation-matched :incomplete-or-mismatched))))

(defn require-claim!
  "Fail closed at the selected Claim pre-traffic boundary. Return only the
   diagnostic snapshot; never an activation credential."
  [system assembly delegate admission]
  (let [report (observe-claim! system assembly delegate admission)]
    (when-not (= :selected-installation-matched (:status report))
      (throw (ex-info "Selected Claim installation inventory is incomplete."
                      {:error/type ::incomplete-installation :report report})))
    report))

(defn observe-reservation!
  "Inspect the selected Reservation routes on the exact owner. Reservation
   currently uses trusted example executors, not Claim's mapped admission.
   Route installation agreement does not establish a writer inventory."
  [system assembly delegate]
  (let [{:keys [application-id source-fingerprint operation-ids]} (reservation/describe!)]
    (assoc (observe-routes application-id system assembly delegate)
           :source-fingerprint source-fingerprint
           :required-writer-operations operation-ids
           :bootstrap-writer :required-unqualified
           :writer-generation :not-established
           :observed-writer-operations #{}
           :writer-ingress (ingress/observe! system assembly delegate))))

(defn require-reservation-routes!
  "Require selected route agreement before activation. No writer or release
   authority follows from this check."
  [system assembly delegate]
  (let [report (observe-reservation! system assembly delegate)]
    (when-not (= :selected-installation-matched (:status report))
      (throw (ex-info "Selected Reservation installation inventory is incomplete."
                      {:error/type ::incomplete-installation :report report})))
    report))

(defn require-reservation-deployment!
  "Require selected original Reservation callbacks on the current owner.
   Check actual reader leaves, private scope and configuration callback
   inventory. Trusted pre-traffic check, not proof of callback bodies,
   bootstrap execution, raw writer exclusion or release authority."
  [system assembly delegate {:keys [authorized? query render] :as expected} expected-config]
  (let [effects (require-effect-bindings! system assembly delegate expected)
        _ (reservation/require-reader-requirements!
           (get-in assembly [:operation-acquisition-assembly :acquisition-assembly]))
        fragment (:fragment reservation/surface)
        compiled (get-in assembly [:operation-acquisition-assembly :acquisition-assembly :live-app])
        scope (get-in compiled [:scopes fragment])
        reader (get-in compiled [:fragments fragment])
        same-callback? (fn [a b] (and (fn? a) (identical? a b)))
        checks {:scope (and (= fragment (:scope reader)) (not (true? (:public? scope))))
                :authorized? (same-callback? authorized? (:authorized? scope))
                :query (same-callback? query (:query reader))
                :render (same-callback? render (:render reader))}
        callbacks (ingress/compare-config-callbacks! system assembly delegate expected-config)
        report (assoc effects
                      :reader-callbacks (into {} (map (fn [[k v]] [k (if v :matched :unobserved-or-mismatched)])) checks)
                      :config-callbacks callbacks
                      :status (if (and (every? true? (vals checks)) (= :matched (:status callbacks)))
                                :matched :incomplete-or-mismatched)
                      :complete-writer-coverage :not-established)]
    (when-not (= :matched (:status report))
      (throw (ex-info "Selected Reservation deployment callbacks differ from their declarations."
                      {:error/type ::deployment-binding-mismatch :report report})))
    report))
