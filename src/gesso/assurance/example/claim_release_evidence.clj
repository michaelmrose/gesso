(ns gesso.assurance.example.claim-release-evidence
  "Selected release diagnostic for a current candidate and collected profile.
   Installation and activation require explicit owned host probes."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.release.decision :as decision]
            [gesso.assurance.operational-review :as review]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-requirements :as claim-requirements]
            [gesso.assurance.example.claim-model :as model]))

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
  (review/require-release! specifications)
  {:capabilities #{capability}
   :requirements (into #{} (map second) (mapcat val specifications))
   :gates (into #{} (map first) (mapcat val specifications))})

(defn- intent [binding installed]
  (let [scope (inventory)
        id (:run-fingerprint binding)]
    {:claim-id :release-claim/selected-claim-current-candidate
     :application-id (:application-id binding)
     :milestone :milestone/single-node
     :profile-id :release-profile/selected-claim-current-candidate-v1
     :capabilities (:capabilities scope)
     :requirements (zipmap (:requirements scope) (repeat capability))
     :subjects (into {} (map (fn [phase]
                              [phase (if (and (#{:installation :activation :completion} phase) installed)
                                       (str id "/" (name phase) "/" (:id installed))
                                       (str id "/" (name phase)))])) decision/phases)
     :gates (into {} (map (fn [[phase rows]]
                            [phase (mapv (fn [[id requirement kind class boundary]]
                                           {:id id :requirement requirement :kind kind :class class
                                            :mechanism :mechanism/claim-release-evidence
                                            :mechanism-version "selected-v1"
                                            :scope :scope/selected-current-claim
                                            :allowed-premises premises :expected-boundary boundary}) rows)]))
                  specifications)}))

(defn- installation-matches? [initial installed]
  (and (some? installed)
       (= (:candidate initial) (:candidate-report installed))
       (= (get-in initial [:binding :artifact-binding :receipt]) (:browser-receipt installed))
       (= (get-in initial [:binding :source-fingerprint]) (:source-fingerprint installed))
       (= (get-in initial [:candidate :artifact]) (get-in installed [:installation :artifact]))
       (= {:ring-status 503 :worker-status :waiting-for-activation :cycles 0} (:fence installed))))

(defn- activation-matches? [installed activated]
  (and (some? installed) (some? activated)
       (some? (get-in installed [:installation :artifact]))
       (= (get-in installed [:installation :artifact])
          (get-in installed [:installation :static-assets "/claim-assets/runtime.js"]))
       (= {:id (:id installed) :worker-ref (:worker-ref installed)
           :source-id (get-in installed [:installation :source-id])
           :artifact (get-in installed [:installation :artifact])
           :static-assets (get-in installed [:installation :static-assets])
           :http-status 200 :completed-cycle? true}
          activated)))

(defn- completion-matches? [installed completed]
  (= {:id (:id installed)
      :positive {:http-status 200 :fragment-status 200 :projection {:status :claimed :helper "helper-1"}
                 :journal-count 1 :assignment-count 1}
      :negative {:http-status 403 :observed-boundary :boundary/http-admission
                 :protected-rows-unchanged? true :retained-history-unchanged? true}}
     completed))

(defn- historical-fixture-evidence [initial id]
  ;; Describe only the reconstructed attempt's correlated fixture result.
  ;; Retired fixture generations cannot authorize this installation.
  (let [combined (get-in initial [:execution-summary :combined-selected])
        required? (contains? (:required-supplement-jobs combined) id)
        status (cond
                 (nil? combined) :not-selected
                 (not required?) :required-job-missing
                 :else (get (:supplement-job-blockers combined) id :matched-historical-fixture))]
    {:job-id id :status status
     :run-fingerprint (get-in initial [:binding :run-fingerprint])
     :scope :historical-installed-fixture-only
     :current-deployment :not-qualified
     :live-scope-match :not-performed
     :premise-acceptance :not-performed
     :qualification :not-performed :release-authority :none
     :runtime-effect-permission :none :certificate :not-issued}))

(defn- assess-current! [current! initial observe!]
  (let [{installed :installation activated :activation completed :completion :as observation} (when observe! (observe!))
        requested (intent (:binding initial) installed)
        claim-id (:claim-id requested)
        subject! (fn [phase]
                   (let [matched? (case phase
                                    :candidate (= initial (current!))
                                    :installation (if installed
                                                    (and (installation-matches? initial installed)
                                                         (= observation (observe!)))
                                                    (throw (ex-info "Installed release subject not observed." {:phase phase})))
                                    :activation (if activated
                                                  (and (activation-matches? installed activated)
                                                       (= observation (observe!)))
                                                  (throw (ex-info "Activated release subject not observed." {:phase phase})))
                                                                        :completion (if completed
                                                  (and (completion-matches? installed completed)
                                                       (= observation (observe!)))
                                                  (throw (ex-info "Completion subject not observed." {:phase phase}))))]
                     (when matched?
                       {:phase phase :claim-id claim-id
                        :subject-id (get-in requested [:subjects phase])})))
        gate! (fn [{:keys [phase gate subject]}]
                (cond
                  (not (#{:candidate :installation :activation :completion} phase)) {:status :unavailable}
                  (not= :selected-checks-passed-only (:status initial)) {:status :incomplete}
                  (and (= :installation phase) (not (installation-matches? initial installed))) {:status :incomplete}
                  (and (= :activation phase) (not (activation-matches? installed activated))) {:status :incomplete}
                  (and (= :completion phase) (not (completion-matches? installed completed))) {:status :incomplete}
                  :else {:status :passed :claim-id claim-id :phase phase
                         :gate-id (:id gate) :requirement-id (:requirement gate)
                         :subject-id (:subject-id subject)
                         :mechanism (:mechanism gate) :mechanism-version (:mechanism-version gate)
                         :scope (:scope gate)
                         :evidence-id (str (:subject-id subject) "/assessment")
                         :premises premises :observed-boundary (:expected-boundary gate)
                         :forbidden-effects (when (= :negative (:kind gate)) :absent)}))
        result (decision/assess! {:intent requested :discover! inventory
                                  :subject! subject! :run-gate! gate!})]
    {:format :gesso.assurance/claim-release-evidence :version 1
     :candidate-evidence initial :release-evaluation result
     :writer-isolation-evidence (historical-fixture-evidence initial :operational-job/writer-isolation-lifecycle)
     :reservation-acceptance-evidence (historical-fixture-evidence initial :operational-job/reservation-installed)
     :installation-evidence installed :activation-evidence activated :completion-evidence completed
     :phase-observers {:candidate :selected-diagnostic
                       :installation (if installed :fenced-installation-probe :unavailable)
                       :activation (if activated :owned-activation-probe :unavailable) :completion (if completed :owned-http-completion-probe :unavailable)}
     :status (:status result) :release-authority :none
     :runtime-effect-permission :none :certificate :not-issued}))

(defn assess!
  "Evaluate the fixed scope without starting a host. No later observer."
  [root bound attempt options]
  (let [current! #(candidate/assess! root bound attempt options)]
    (assess-current! current! (current!) nil)))

(defn assess-installation!
  "Explicitly install the selected host for a fenced diagnostic, then retire
   it without activation. A blocked candidate never starts the probe. The
   supplied store may retain initialization effects. No release authority."
  [root bound attempt options]
  (let [current! #(candidate/assess! root bound attempt options)
        initial (current!)]
    (if (= :selected-checks-passed-only (:status initial))
      (assoc (boot/probe-installation! options
                                       (fn [observe!] (assess-current! current! initial
                                                                     (fn [] {:installation (observe!)}))))
             :probe-lifecycle :retired-before-activation)
      (assess-current! current! initial nil))))


(defn- qualify-probe!
  "Check current selected evidence at the actual fenced installation, and
   again before the completion probe performs its command. This admits only
   the explicit diagnostic, not a release or production authority."
  [current! initial observe!]
  (let [{:keys [installation activation] :as observation} (observe!)]
    (and (= :selected-checks-passed-only (:status initial))
         (= initial (current!))
         (installation-matches? initial installation)
         (or (nil? activation) (activation-matches? installation activation))
         (= observation (observe!)))))

(defn assess-activation!
  "Explicit owned installation and activation diagnostic. Use a dedicated
   store; no completion is observed and the host is retired before return.
   No release authority is issued."
  [root bound attempt options]
  (let [current! #(candidate/assess! root bound attempt options)
        initial (current!)]
    (if (= :selected-checks-passed-only (:status initial))
      (assoc (boot/probe-activation! options #(assess-current! current! initial %)
                                      #(qualify-probe! current! initial %))
             :probe-lifecycle :retired-after-activation)
      (assess-current! current! initial nil))))


(defn assess-completion!
  "Explicit selected HTTP and durable completion probe on a fresh dedicated
   store with trusted request headers. Never grants a release credential."
  [root bound attempt options headers]
  (let [current! #(candidate/assess! root bound attempt options)
        initial (current!)]
    (if (= :selected-checks-passed-only (:status initial))
      (assoc (boot/probe-completion! options headers #(assess-current! current! initial %)
                                      #(qualify-probe! current! initial %))
             :probe-lifecycle :retired-after-completion)
      (assess-current! current! initial nil))))

(defn assess-operational-admission!
  "Precheck independent qualification evidence against the original O floor
   and the actual current candidate. No installation or authority is issued.
   Selected diagnostic checks cannot substitute for independent qualification."
  [root bound attempt options submitted]
  (let [origin (.getCanonicalPath (io/file root))
        current (candidate/assess! origin bound attempt options)]
    (requirements/assess-submission! current origin
                                     (get-in attempt [:attempt-input :operational-markers]) submitted)))

(defn original-candidate-floor-matched?
  "Check the original release denominator and freshly reconstructed precheck.
   Later phases describe future subjects, not observations of this candidate."
  [assessment]
  (try
    (let [{:keys [binding origin submitted-evidence candidate-evidence]} assessment
          report (:candidate candidate-evidence)
          receipt (get-in binding [:artifact-binding :receipt])
          original (claim-requirements/describe! (model/model-source))
          requested (intent binding nil)
          gates (:gates requested)
          expected (requirements/assess-submission!
                    candidate-evidence origin
                    (get-in candidate-evidence [:collected-attempt :attempt-input :operational-markers])
                    submitted-evidence)]
      (and (= assessment expected)
           (= 45 (count (get-in assessment [:requirements :required-evidence])))
           (= 32 (count (get-in assessment [:requirements :packets])))
           (= 8 (count (get-in assessment [:requirements :source-duties])))
           (= 5 (count (get-in assessment [:requirements :writer-premises])))
           (= (:operational-inventory-fingerprint binding)
              (get-in assessment [:requirements :operational-inventory-fingerprint]))
           (= (:operational-source-fingerprint binding)
              (get-in assessment [:requirements :source-inventory-fingerprint])
              (get-in candidate-evidence [:source-inventory-evidence :fingerprint]))
           (= :description-matched (get-in candidate-evidence [:source-inventory-evidence :status]))
           (every? #(= #{} (get-in candidate-evidence [:source-inventory-evidence %]))
                   [:missing :unexpected :mismatched])
           (= #{} (:missing assessment) (:unexpected assessment))
           (empty? (get-in assessment [:blockers :evidence-subject-mismatches]))
           (= :managed-recollected (get-in assessment [:collection-evidence :status]))
           (= {:profile :operational-release-qualification-required :workspace :not-observed}
              (:candidate-blockers assessment))
           (= decision/phases [:candidate :installation :activation :completion])
           (= (set decision/phases) (set (keys gates)) (set (keys (:subjects requested))))
           (= 4 (count (set (vals (:subjects requested)))))
           (= 5 (count (mapcat val gates)))
           (= (review/require-release! specifications)
              (get-in assessment [:requirements :selected-phase-gates]))
           (= :selected-checks-passed-only (:status report))
           (= (zipmap [:candidate/original-source :candidate/current-induction
                       :candidate/browser-artifact :candidate/application-assembly] (repeat :checked))
              (:requirements report))
           (= (:application-id binding) (:application-id report) claim-requirements/application-id)
           (= (:source-fingerprint binding) (:source-fingerprint report) (:source-fingerprint original))
           (= (:requirements original) (:original-requirements report))
           (= (:artifact receipt) (:artifact report)) (= (:stamp receipt) (:browser-stamp report))
           (some? (:artifact receipt)) (some? (:stamp receipt))
           (= :none (:authority report) (:release-authority assessment) (:release-authority candidate-evidence))
           (= :not-issued (:certificate report) (:certificate assessment) (:certificate candidate-evidence)
              (:candidate-admission assessment) (:candidate-admission candidate-evidence))))
    (catch Exception _ false)))
