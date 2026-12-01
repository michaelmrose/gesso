(ns gesso.assurance.example.claim-release-evidence
  "Selected release diagnostic for a current candidate and collected profile.
   Only the candidate phase has an observer in this adapter."
  (:require [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.release.decision :as decision]))

;; Fixed selected scope, independent of observed results. The candidate gate
;; consumes the full original profile inventory, not a smaller replacement.
;; Later IDs describe required observations, not observed subjects.
(def ^:private specifications
  {:candidate [[:release-check/current-profile-candidate :release-requirement/candidate :positive :qualification nil]]
   :installation [[:release-check/installed-correspondence :release-requirement/installation :positive :physical nil]]
   :activation [[:release-check/activated-boundary :release-requirement/activation :positive :runtime nil]]
   :completion [[:release-check/required-behavior :release-requirement/completion :positive :product nil]
                [:release-check/forbidden-effect-refusal :release-requirement/completion :negative :physical :boundary/http-admission]]})
(def ^:private capability :capability/selected-claim-release)
(def ^:private premises
  #{:claim-premise/trusted-selected-test-code
    :claim-premise/trusted-shard-collection
    :claim-premise/trusted-wrapper-runtime
    :claim-premise/trusted-loaded-candidate-code
    :claim-premise/discrete-checkout-observations})

(defn- inventory []
  {:capabilities #{capability}
   :requirements (into #{} (map second) (mapcat val specifications))
   :gates (into #{} (map first) (mapcat val specifications))})

(defn- intent [binding]
  (let [scope (inventory)
        id (:run-fingerprint binding)]
    {:claim-id :release-claim/selected-claim-current-candidate
     :application-id (:application-id binding)
     :milestone :milestone/single-node
     :profile-id :release-profile/selected-claim-current-candidate-v1
     :capabilities (:capabilities scope)
     :requirements (zipmap (:requirements scope) (repeat capability))
     :subjects (into {} (map (fn [phase]
                              [phase (str id "/" (name phase))])) decision/phases)
     :gates (into {} (map (fn [[phase rows]]
                            [phase (mapv (fn [[id requirement kind class boundary]]
                                           {:id id :requirement requirement :kind kind :class class
                                            :mechanism :mechanism/claim-release-evidence
                                            :mechanism-version "selected-v1"
                                            :scope :scope/selected-current-claim
                                            :allowed-premises premises :expected-boundary boundary}) rows)]))
                  specifications)}))

(defn assess!
  "Evaluate a fixed four-phase scope using a freshly reconstructed candidate
   assessment. No caller supplies a release intent, subject IDs or gate
   callbacks. Later phase slots deliberately have no subject observer; even
   a passing candidate cannot admit installation or activation. No effects."
  [root bound attempt options]
  (let [current! #(candidate/assess! root bound attempt options)
        initial (current!)
        requested (intent (:binding initial))
        claim-id (:claim-id requested)
        subject! (fn [phase]
                   (when-not (= :candidate phase)
                     (throw (ex-info "Installed release subject not observed." {:phase phase})))
                   (when (= initial (current!))
                     {:phase phase :claim-id claim-id
                      :subject-id (get-in requested [:subjects phase])}))
        gate! (fn [{:keys [phase gate subject]}]
                (cond
                  (not= :candidate phase) {:status :unavailable}
                  (not= :selected-checks-passed-only (:status initial)) {:status :incomplete}
                  :else {:status :passed :claim-id claim-id :phase phase
                         :gate-id (:id gate) :requirement-id (:requirement gate)
                         :subject-id (:subject-id subject)
                         :mechanism (:mechanism gate) :mechanism-version (:mechanism-version gate)
                         :scope (:scope gate)
                         :evidence-id (str (get-in initial [:binding :run-fingerprint]) "/candidate-assessment")
                         :premises premises :observed-boundary nil :forbidden-effects nil}))
        result (decision/assess! {:intent requested :discover! inventory
                                  :subject! subject! :run-gate! gate!})]
    {:format :gesso.assurance/claim-release-evidence :version 1
     :candidate-evidence initial :release-evaluation result
     :phase-observers {:candidate :selected-diagnostic :installation :unavailable
                       :activation :unavailable :completion :unavailable}
     :status (:status result) :release-authority :none
     :runtime-effect-permission :none :certificate :not-issued}))
