(ns gesso.assurance.operational-acceptance-jobs
  "Selected O observation job requirements. Neither an execution receipt nor
   a complete O job inventory; matching caller reports grants no authority."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as claim]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-inventory :as operational]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-browser-inventory :as browser]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-acquisition-inventory :as acquisition-inventory]
            [gesso.assurance.operational-reservation-browser-inventory :as reservation-browser]
            [gesso.assurance.operational-recovery-inventory :as recovery]
            [gesso.assurance.operational-concurrent-recovery :as concurrent]
            [gesso.assurance.subject :as subject]))

(def required-job-ids
  #{:operational-job/claim-orders :operational-job/claim-acquisition
    :operational-job/reservation-installed :operational-job/portable-rules :operational-job/claim-browser recovery/job-id :operational-job/writer-isolation-lifecycle})

;; Explicit relevance, not a coverage proof. In particular, a job's successful
;; report cannot establish a capability outside its selected observation contract.
(def ^:private capability-links
  {:operational/rules
   {:jobs #{portable/job-id}
    :selected "Selected typed rule corpus independently executed in JVM and Node."
    :remaining #{:complete-portable-language-coverage :portable-wire-codec :checker-soundness}}
   :operational/construction
   {:jobs #{:operational-job/claim-orders :operational-job/reservation-installed}
    :selected "Original Claim alternatives and Reservation lifecycle correspondence."
    :remaining #{:complete-supported-construction-inventory :knowledge-dependency-admission}}
   :operational/authority
   {:jobs #{:operational-job/claim-orders :operational-job/claim-acquisition :operational-job/reservation-installed :operational-job/writer-isolation-lifecycle}
    :selected "Mapped Claim transaction observations, retained Reservation rows, reader denials and selected isolation lifecycle scope checks."
    :remaining #{:complete-writer-exclusion :first-forbidden-effect-refusal :deployment-isolation}}
   :operational/commit-recovery
   {:jobs #{:operational-job/claim-orders recovery/job-id}
    :selected "Both competing orders, exact replay, response loss, retained restart, conflicting replay and revoked disclosure."
    :remaining #{:complete-recovery-coverage :unresolved-command-browser-recovery}}
   :operational/browser
   {:jobs #{browser/job-id}
    :selected "Selected Chromium competition, wrong-target refusal, held command, settled reload, unresolved recovery histories, selected reader continuity, successive Refresh and obsolete target refusal with current acquisition, and the installed Reservation lifecycle with reader refusal."
    :remaining #{:unresolved-command-reload :full-continuity :obsolete-effect-refusal :reservation-browser}}
   :operational/live
   {:jobs #{:operational-job/claim-acquisition :operational-job/reservation-installed}
    :selected "Authorized SSE and progression-aware fragment observations, reader denials and acknowledged disconnect/reacquisition."
    :remaining #{:complete-mutation-to-intent-coverage :interest-retirement :dom-adoption :interrupted-delivery}}
   :operational/host
   {:jobs #{:operational-job/claim-orders :operational-job/reservation-installed :operational-job/writer-isolation-lifecycle}
    :selected "Owner-local installed writer, retained snapshot and isolation scope retirement observations."
    :remaining #{:complete-installed-boundary-coverage :failed-activation :cleanup-and-stop-retry}}
   :operational/acceptance
   {:jobs (disj required-job-ids portable/job-id)
    :selected "Selected installed behavior of two independently specified applications."
    :remaining #{:complete-representative-acceptance :actual-browser-acceptance}}
   :operational/release
   {:jobs #{} :remaining #{:current-release-decision :generation-compatibility :rollback :retirement}}
   :operational/execution
   {:jobs #{} :remaining #{:managed-ygg-dispatch :exact-checkout-and-observer-qualification :complete-execution-denominator}}
   :operational/envelope
   {:jobs #{} :remaining #{:bounded-load :fault-recovery :security-envelope :resource-cleanup}}
   :operational/build
   {:jobs #{browser/job-id portable/job-id}
    :selected "Observed compiler inputs and artifact identities for the selected fresh browser and portable builds."
    :remaining #{:fresh-browser-artifact :exact-dependency-basis :reproducible-release-inputs}}})

(defn- capability-inventory! [original jobs]
  (let [rows (:capabilities original)]
    (when-not (and (= (set (keys rows)) (set (keys capability-links)))
                   (every? (fn [{:keys [jobs remaining selected]}]
                             (and (set? jobs) (set/subset? jobs required-job-ids)
                                  (seq remaining) (every? keyword? remaining)
                                  (= (boolean (seq jobs)) (boolean (seq selected)))))
                           (vals capability-links))
                   (= (set (keys jobs)) (into #{} (mapcat :jobs) (vals capability-links))))
      (throw (ex-info "Selected Operational capability crosswalk drift."
                      {:error/type ::inventory-drift})))
    (into {} (map (fn [[id row]]
                    [id (assoc (capability-links id) :original row)])) rows)))

(defn- review-capabilities [inventory matched]
  (into {} (map (fn [[id {:keys [jobs] :as row}]]
                  (let [observed (set/intersection jobs matched)]
                    [id (assoc row :matched-jobs observed :missing-jobs (set/difference jobs observed)
                               :status (cond (empty? jobs) :no-selected-job
                                             (= jobs observed) :selected-descriptions-matched
                                             :else :incomplete-selected-observations)
                               :qualification :not-performed)]))) inventory))

(defn describe! []
  (let [{:keys [application-id source-fingerprint requirements]}
        (claim/describe! (model/model-source))
        original (operational/describe!)
        alternatives (:claim/alternatives requirements)
        reader (:claim/reader requirements)
        command #{[application-id :command-route (:claim/operation requirements)]}
        acquisition #{[application-id :fragment-route (:fragment reader)]
                      [application-id :stream-route (:fragment reader)]}
        common {:source-fingerprint source-fingerprint :authority :none
                :certificate :not-issued :generation-correspondence :not-established
                :physical-refinement :not-established}
        order (fn [winner loser]
                (let [accept (model/alternative-id winner :accept)
                      refuse (model/alternative-id loser :refuse)
                      aborted (model/alternative-id loser :accept)]
                  {:writer (merge common
                                  {:scope :selected-claim-retained-writer-inventory
                                   :installed-alternatives alternatives
                                   :missing-installed-alternatives #{}
                                   :retained-cut :observed :unmatched-transactions #{}
                                   :committed-alternatives #{accept refuse}
                                   :aborted-alternatives #{aborted}})
                   :replay (merge common
                                  {:scope :selected-claim-replay-observation-comparison
                                   :observed-read-only #{(model/alternative-id winner :replay-accepted)
                                                         (model/alternative-id loser :replay-rejected)}
                                   :unmatched-sample-indices #{} :observed-dispatch command
                                   :observer-premise :trusted-same-host-sample})}))
        reservation-source (reservation/describe!)
        reservation-ops (:operation-ids reservation-source)
        reservation-writers (conj reservation-ops :initializer/bootstrap)
        reservation-app (:application-id reservation-source)
        reservation-fragment (get-in reservation-source [:surface :fragment])
        reservation-routes #{[reservation-app :fragment-route reservation-fragment]
                             [reservation-app :stream-route reservation-fragment]}
        reservation-common (assoc common :source-fingerprint (:source-fingerprint reservation-source)
                                  :observer-premise :trusted-same-host-sample)
        lifecycle-match {:status :current-release-scope-matched
                         :qualification :not-performed :release-authority :none
                         :premise-acceptance :not-performed :proof-discharge :not-performed
                         :authority :none :certificate :not-issued}
        restart-report {:cut {:status :observed :domain-matched-count 3 :worker-matched-count 4
                                          :schema-matched? true :manifest-matched? true :matched-count 9 :unexplained-count 0
                                          :complete-writer-coverage :not-established :authority :none}
                                    :raw-bypass {:unexplained-count 1 :original-matches-preserved? true}
                                    :activation {:reason :raw-provider-exclusion-not-established
                                                 :premises :current-release-premises-matched :open-count 5
                                                 :http-status 503 :worker-cycles 0 :history-preserved? true
                                                 :authority :none}
                                    :successor {:distinct-generation? true :http-status 200 :resolution :confirmed
                                                :retained-intents-preserved? true :intent-count 3
                                                :predecessor-captures-excluded? true}}
        jobs {:operational-job/writer-isolation-lifecycle
              {:namespace "gesso.assurance.reference-mapped-host-lifecycle-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:lifecycle {:fresh lifecycle-match :retained lifecycle-match
                                     :fresh-retired :writer-isolation-generation-not-open
                                     :retained-retired :writer-isolation-generation-not-open
                                     :distinct-scope-refs? true :distinct-premise-fingerprints? true
                                     :retained-history-matched? true
                                     :bypass-history :unclassified-steps
                                     :unclassified-count 4
                                     :release-authority :none}}}
              recovery/job-id
              {:namespace "gesso.assurance.operational-recovery-inventory-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:recovery (recovery/required-report)
                         :concurrent-recovery (concurrent/required-report)}}
              browser/job-id
              {:namespace "gesso.assurance.operational-claim-browser-job"
               :lane :chromium :artifact :fresh-advanced :entry :main
               :command ["clojure" "-M:dev:outbox-browser" "-m" "gesso.assurance.operational-claim-browser-job"]
               :reports {:browser (browser/required-report) :pending-reload (browser/pending-required-report)
                         :unresolved-reload (browser/unresolved-required-report)
                         :reservation-browser (reservation-browser/required-report)
                         :build-inputs (inputs/required-report :browser)}}
              portable/job-id
              {:namespace "gesso.assurance.operational-portable-rule-job"
               :lane :node :artifact :fresh-node :entry :main
               :command ["clojure" "-M:dev:portable-rule-job" "-m" "gesso.assurance.operational-portable-rule-job"]
               :reports {:portable portable/required-report :build-inputs (inputs/required-report :node)}}
              :operational-job/claim-orders
              {:namespace "gesso.assurance.operational-replay-inventory-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:helper-1 (order "helper-1" "helper-2")
                         :helper-2 (order "helper-2" "helper-1")}}
              :operational-job/claim-acquisition
              {:namespace "gesso.assurance.operational-acquisition-inventory-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:reader {:acquisition (merge common
                                                     {:scope :selected-claim-acquisition-observation-comparison
                                                      :required-dispatch acquisition
                                                      :observed-dispatch acquisition
                                                      :observed-denials acquisition
                                                      :unobserved-dispatch #{} :unobserved-denials #{}
                                                      :observer-premise :trusted-same-host-sample
                                                      :browser-adoption :not-observed})}
                         :reconnect (acquisition-inventory/required-reconnect-report)
                         :interrupted-publication (acquisition-inventory/required-interrupted-publication-report)}}
              :operational-job/reservation-installed
              {:namespace "gesso.assurance.example.reservation-installed-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:lifecycle
                         {:writer (merge reservation-common
                                         {:scope :selected-reservation-retained-writer-inventory-v2
                                          :required-writers reservation-writers :observed-writers reservation-writers
                                          :missing-writers #{} :unmatched-sample-indices #{}
                                          :retained-snapshot :observed :unmatched-version-times 0
                                          :unmatched-version-rows 0 :missing-version-rows 0
                                          :complete-writer-coverage :not-established})
                          :acquisition (merge reservation-common
                                              {:scope :selected-reservation-acquisition-observation-comparison
                                               :required-operations reservation-ops
                                               :observed-publications reservation-ops
                                               :observed-fragment-operations reservation-ops
                                               :missing-publications #{} :missing-fragment-operations #{}
                                               :required-dispatch reservation-routes :observed-dispatch reservation-routes
                                               :observed-denials reservation-routes
                                               :unobserved-dispatch #{} :unobserved-denials #{}
                                               :browser-adoption :not-observed})
                          :unmediated-controls {:same-transaction-unmatched-rows 1 :outside-unmatched-rows 2}
                          :owned {:generation :matched-selected-current :adapter-refusal :submission-policy-refused
                                  :provider-api-calls 0 :frontier-unchanged? true :acknowledged 2
                                  :retired :owned-submission-retired}
                          :restart restart-report
                          :provisioned (assoc restart-report
                                        :custody {:status :matched-local-store-owner :initialization :not-established
                                                  :continuous-isolation :not-established :authority :none
                                                  :native-observations :substituted}
                                        :lifetime {:provisioning-and-manifest-preserved? true
                                                   :generation-transition-matched? true
                                                   :current-owner-observations? true
                                                   :retained-substitution
                                                   (zipmap [:log :storage]
                                                           (repeat {:distinct-directory? true
                                                                    :reason :local-custody-directory-identity-mismatch
                                                                    :provider-starts 0 :rollback :drained}))})}}}}
        description {:scope :selected-operational-observation-jobs
                     :profile-id (:profile-id original)
                     :operational-fingerprint (:fingerprint original)
                     :source-fingerprint source-fingerprint
                     :reservation-source-fingerprint (:source-fingerprint reservation-source)
                     :required-capabilities (set (keys (:capabilities original)))
                     :capability-inventory (capability-inventory! original jobs)
                     :jobs jobs}]
    (when-not (and (= required-job-ids (set (keys jobs)))
                   (= alternatives
                      (into #{} (mapcat (fn [r] (concat (get-in r [:writer :committed-alternatives])
                                                       (get-in r [:replay :observed-read-only]))))
                            (vals (get-in jobs [:operational-job/claim-orders :reports])))))
      (throw (ex-info "Selected Operational job inventory drift." {:error/type ::inventory-drift})))
    (assoc description :fingerprint
           (:fingerprint (subject/describe-subject {:kind :application
                                                    :id :operational-profile/selected-jobs-v1
                                                    :interface description})))))

(defn report-matches?
  "Compare a required diagnostic shape; matching is not authentication."
  [required offered]
  (if (map? required)
    (and (map? offered)
         (every? (fn [[k v]] (and (contains? offered k) (report-matches? v (get offered k)))) required))
    (= required offered)))

(defn review!
  "Compare caller-supplied diagnostic reports by job and execution role.
   A job exit code, copied fingerprint or successful subset is insufficient.
   Reports are not authenticated here. Even agreement with every selected
   report leaves full Operational qualification explicitly unperformed."
  ([offered] (review! offered nil))
  ([offered binding]
    (when-not (map? offered)
      (throw (ex-info "Expected job-indexed observation reports." {:error/type ::invalid-reports})))
    (let [{:keys [jobs required-capabilities capability-inventory] :as original} (describe!)
          present (set (keys offered))
          missing (set/difference required-job-ids present)
          unexpected (set/difference present required-job-ids)
          recovery-report (get-in offered [recovery/job-id :recovery])
          recovery-origin (when binding (recovery/origin-diagnostics binding (:origin recovery-report)))
          mismatched (into #{} (remove #(and (report-matches? (get-in jobs [% :reports]) (get offered %))
                                              (or (not= recovery/job-id %) (nil? binding)
                                                  (= :matched-local-store-observations (:status recovery-origin)))
                                              (or (nil? binding)
                                                  (case %
                                                    :operational-job/claim-browser (inputs/matches-report? binding :browser (get offered %))
                                                    :operational-job/portable-rules (inputs/matches-report? binding :node (get offered %))
                                                    true))))
                           (set/intersection present required-job-ids))
          matched (set/difference required-job-ids missing mismatched)]
      (assoc original :required-job-ids required-job-ids :matched-jobs matched
             :missing-jobs missing :unexpected-jobs unexpected :mismatched-jobs mismatched
             :selected-status (if (every? empty? [missing unexpected mismatched])
                                :descriptions-matched :incomplete-or-mismatched)
             :capability-coverage (review-capabilities capability-inventory matched)
             :recovery-diagnostics (merge (select-keys (when (map? recovery-report) recovery-report)
                                                      [:missing-scenarios :mismatched-scenarios :unexpected-scenarios])
                                          {:report-status (cond (missing recovery/job-id) :unobserved
                                                                (mismatched recovery/job-id) :mismatched
                                                                :else :matched)
                                           :origin (or recovery-origin {:status :not-run-bound})})
             :unqualified-capabilities required-capabilities
             :qualification :not-performed :authority :none :certificate :not-issued))))
