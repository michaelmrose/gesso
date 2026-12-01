(ns gesso.assurance.operational-installation-inventory
  "Selected Claim owner-local installation review, not physical dispatch proof."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.writer-policy :as writer]
            [gesso.model.inductive-plan :as induction]))

(def ^:private route-selectors
  {:command-route :assembled-operations
   :fragment-route :assembled-fragments
   :stream-route :assembled-sse})

(defn observe-claim!
  "Inspect the exact current owner, assembly and delegate, not a copied
   configuration or a prepared backbone alone. The host installs the selected
   wrappers before its owner check. No route or writer is invoked. This is a
   snapshot, not a lease, and cannot establish exclusion of other writers."
  [system assembly delegate admission]
  (let [original (model/model-source)
        prepared (source/compare-prepared-routes! requirements/application-id
                  (:operation-acquisition-assembly assembly))
        required (:required-routes prepared)
        owned? (host/installed-binding-matches? system assembly delegate)
        config (when owned? (get system host/config-key))
        observed (if owned?
                   (into {} (filter (fn [[[_ kind _] _]]
                                      (contains? config (route-selectors kind))))
                         (:observed-routes prepared)) {})
        node (when owned? (:xtdb/connectable system))
        token (when owned? (:gesso.live.outbox.host/mapped-policy-token system))
        current? (and owned? (some? token)
                      (identical? admission (:gesso.live.outbox.host/mapped-admission system))
                      (= :open (:phase (xtdb/owned-submission-policy-state node token)))
                      (some? (writer/activated-policy-root node admission token)))
        targets (if current? (:target-map (induction/describe-mapped-admission admission)) {})
        expected (:target-map original)
        missing (set/difference (set (keys required)) (set (keys observed)))
        unexpected (set/difference (set (keys observed)) (set (keys required)))
        mismatched (into #{} (filter #(not= (get required %) (get observed %)))
                         (set/intersection (set (keys required)) (set (keys observed))))
        matched? (and owned? current? (= expected targets) (= required observed))]
    {:application requirements/application-id :scope :selected-owner-local-installation
     :source-fingerprint (:source-fingerprint (requirements/describe! original))
     :host (if owned? :matched :unobserved)
     :required-routes required :observed-routes observed
     :missing missing :unexpected unexpected :mismatched mismatched
     :writer-generation (if current? :current-mapped :unobserved)
     :required-targets expected :observed-targets targets
     :status (if matched? :selected-installation-matched :incomplete-or-mismatched)
     :physical-dispatch :not-observed :complete-writer-coverage :not-established
     :authority :none :certificate :not-issued}))

(defn require-claim!
  "Fail closed at the selected Claim pre-traffic boundary. Return only the
   diagnostic snapshot; never an activation credential."
  [system assembly delegate admission]
  (let [report (observe-claim! system assembly delegate admission)]
    (when-not (= :selected-installation-matched (:status report))
      (throw (ex-info "Selected Claim installation inventory is incomplete."
                      {:error/type ::incomplete-installation :report report})))
    report))
