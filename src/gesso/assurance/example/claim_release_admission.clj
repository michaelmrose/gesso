(ns gesso.assurance.example.claim-release-admission
  "Owner of the Operational candidate-to-private-installation decision.
   Production qualification is incomplete. No caller-supplied
   verifier, report or fixture credential can open this entry. Like the
   other in-process issuers, this boundary assumes trusted JVM code."
  (:require [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.assurance.operational-semantic-inventory :as semantics]
            [gesso.assurance.operational-construction :as construction]
            [gesso.assurance.operational-choreo :as choreo]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-recovery-inventory :as recovery]
            [gesso.assurance.operational-browser-inventory :as browser]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-backend-commitment :as backend]
            [gesso.assurance.operational-worker-recovery :as worker]
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.operational-live-acquisition :as acquisition]
            [gesso.assurance.operational-browser-settlement :as settlement]
            [gesso.assurance.operational-browser-adapter :as adapter]
            [gesso.assurance.operational-role-execution :as role]
            [gesso.assurance.operational-submission :as submission]
            [gesso.assurance.operational-atomic-frame :as atomic-frame]
            [gesso.assurance.operational-request-authority :as authority]
            [gesso.assurance.operational-host-lifecycle :as host-lifecycle]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-installed-adoption :as adoption]
            [gesso.assurance.operational-application-inventory :as app-inventory]
            [gesso.assurance.operational-release-build :as release-build]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.operational-release-decisions :as release-decisions]
            [gesso.assurance.operational-release-applicability :as applicability]
            [gesso.assurance.operational-release-lifecycle :as release-lifecycle]
            [gesso.assurance.operational-generation :as generation]
            [gesso.assurance.operational-release-completion :as release-completion]
            [gesso.assurance.operational-constructor-source :as constructor-source]
            [gesso.assurance.operational-role-source :as role-source]
            [gesso.assurance.operational-rendered-source :as rendered-source]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.operational-claim-deployment :as claim-deployment]
            [gesso.assurance.operational-claim-writers :as claim-writers]
            [gesso.assurance.operational-reservation-deployment :as reservation-deployment]
            [gesso.assurance.operational-reservation-writers :as reservation-writers]
            [gesso.assurance.operational-reservation-initializer :as reservation-initializer]
            [gesso.assurance.operational-database-owner :as database-owner]
            [gesso.assurance.operational-in-process-writer :as in-process-writer]
            [gesso.assurance.operational-external-writer :as external-writer]))

(def ^:private operational-scope :release-scope/operational)
(deftype ^:private CandidateAdmission [])
(def ^:private issued (java.util.WeakHashMap.))
(def ^:private installed (java.util.WeakHashMap.))

(defn- refuse! [reason & [data]]
  (throw (ex-info "Claim release candidate admission refused."
                  (merge {:error/type ::admission-refused :reason reason}
                         data))))

(defn- require-eligible-candidate! [scope assessment]
  (let [operational? (= operational-scope scope)
        collection (:collection-evidence assessment)
        managed? (= :managed-recollected (:status collection))
        selected {:profile :operational-release-qualification-required}
        ;; A genuine managed collection deliberately cannot mark its own
        ;; workspace custody as observed. Only the independent issuer may
        ;; discharge that blocker, and only in addition to the original floor.
        custody-pending? (and operational? managed? (:managed-source collection)
                              (= :not-observed (get-in collection [:boundary :workspace]))
                              (= (assoc selected :workspace :not-observed)
                                 (:candidate-blockers assessment)))]
    (when (or (seq (:missing assessment)) (seq (:unexpected assessment))
              (seq (get-in assessment [:blockers :evidence-subject-mismatches]))
              (not (or custody-pending? (= selected (:candidate-blockers assessment)))))
      (refuse! :candidate-incomplete {:assessment assessment}))
    (when (and operational? (not managed?))
      (refuse! :managed-collection-required {:assessment assessment}))
    ;; Managed recollection must not claim its own workspace qualification.
    ;; A test-only or standalone path cannot substitute a cleared blocker.
    (when (and operational? (not custody-pending?))
      (refuse! :candidate-incomplete {:assessment assessment})))
  assessment)

(defn- require-qualified! [scope assessment qualify!]
  (require-eligible-candidate! scope assessment)
  (let [operational? (= operational-scope scope)
        required (get-in assessment [:requirements :required-evidence])
        writer-duties (if operational? (into #{} (filter #(= :writer-premise (first %))) required) #{})
        expected (cond-> {:scope scope :assessment assessment
                          :qualified-duties (reduce disj required writer-duties)}
                   operational? (assoc :workspace-custody :independently-qualified
                                       :prepared-writer-premises writer-duties))
        qualification (qualify! assessment)]
    (when-not (and (seq required) (= qualification expected))
      (refuse! :qualification-incomplete
               (cond-> {:assessment assessment
                        :qualified-duties (or (:qualified-duties qualification) #{})
                        :workspace-custody (or (:workspace-custody qualification) :unqualified)
                        :prepared-writer-premises (or (:prepared-writer-premises qualification) #{})}
                 (:custody-refusal qualification)
                 (assoc :custody-refusal (:custody-refusal qualification))))))
  assessment)

(defn- require-current-qualified! [scope assessment current! qualify! reason]
  (when-not (= assessment (current!)) (refuse! reason))
  (require-qualified! scope assessment qualify!)
  ;; Qualification may involve expensive observations. Its decision applies
  ;; to the exact assessment, not a successor observed during that work.
  (when-not (= assessment (current!)) (refuse! reason))
  assessment)

(defn- issue! [scope current! qualify! options]
  ;; The initial observation is itself current. Bracket qualification with
  ;; that observation and a fresh recheck, rather than reconstructing the
  ;; same candidate twice before doing any qualification work. Consumption
  ;; still compares against the earlier issued assessment.
  (let [assessment (current!)
        _ (require-qualified! scope assessment qualify!)
        _ (when-not (= assessment (current!)) (refuse! :candidate-changed))
        writer-code (when (= scope operational-scope) (in-process-writer/prepare!))
        handle (CandidateAdmission.)]
    (locking issued
      (.put issued handle {:scope scope :assessment assessment
                           :current! current! :qualify! qualify! :options options :writer-code writer-code}))
    handle))

(defn- expected-candidate [assessment]
  {:report (:candidate-report assessment)
   :receipt (get-in assessment [:binding :artifact-binding :receipt])})

(defn- retire-after-refusal! [owner error]
  (try (boot/stop! owner)
       (catch Throwable cleanup
         (let [failure (ex-info "Admitted private installation cleanup is blocked."
                                {:cleanup/stop! #(boot/stop! owner)} error)]
           (.addSuppressed failure cleanup)
           (throw failure))))
  (throw error))

(defn- consume! [scope handle]
  (when-not (instance? CandidateAdmission handle) (refuse! :unissued-admission))
  (let [entry (locking issued
                (let [entry (.get issued handle)]
                  (when-not entry (refuse! :unissued-admission))
                  (when-not (= scope (:scope entry)) (refuse! :wrong-admission-scope))
                  ;; A failed or successful acquisition requires a new decision.
                  (.remove issued handle)
                  entry))
        {:keys [assessment current! qualify! options writer-code]} entry]
    (require-current-qualified! scope assessment current! qualify! :candidate-changed)
    (when (= scope operational-scope) (in-process-writer/require-current! writer-code))
    (let [expected (expected-candidate assessment)
          owner-ref (atom nil)
          activation-check! (fn []
                              (require-current-qualified! scope assessment current! qualify!
                                                          :candidate-changed-at-activation)
                              (when (= scope operational-scope)
                                (let [owner (some-> ^java.lang.ref.WeakReference @owner-ref .get)
                                      observed (boot/read-private-installation! owner)
                                      matched (when (and (in-process-writer/require-live! writer-code options owner observed)
                                                         (external-writer/require-live! options owner observed))
                                                #{database-owner/duty in-process-writer/duty external-writer/duty})
                                      required (into #{} (filter #(= :writer-premise (first %)))
                                                     (get-in assessment [:requirements :required-evidence]))]
                                  (when-not (= required matched)
                                    (refuse! :live-writer-premises-incomplete {:matched matched}))))
                              true)
          owner (boot/install-private! options expected activation-check!)]
      (try
        (let [observed (boot/read-private-installation! owner)]
          (when-not (and (= (:report expected) (:candidate observed))
                         (= (:receipt expected) (:browser-receipt owner)))
            (refuse! :installed-candidate-mismatch))
          (require-current-qualified! scope assessment current! qualify!
                                      :candidate-changed-after-installation)
          (when (= scope operational-scope)
            (in-process-writer/require-live! writer-code options owner observed)
            (external-writer/require-live! options owner observed))
          (reset! owner-ref (java.lang.ref.WeakReference. owner))
          (locking installed
            (.put installed (:private-installation-token owner)
                  {:scope scope :owner (java.lang.ref.WeakReference. owner)
                   :assessment assessment :current! current! :qualify! qualify! :options options :writer-code writer-code}))
          owner)
        (catch Throwable error (retire-after-refusal! owner error))))))

(defn- require-installed! [scope owner]
  (let [entry (locking installed (.get installed (:private-installation-token owner)))]
    (when-not (and entry (identical? owner (.get ^java.lang.ref.WeakReference (:owner entry))))
      (refuse! :unissued-admitted-installation))
    (when-not (= scope (:scope entry)) (refuse! :wrong-admission-scope))
    entry))

(defn- activate! [scope owner]
  (require-installed! scope owner)
  ;; The actual owner lock runs the acquisition-captured issuer check.
  (boot/activate-private-for-probe! owner))

(defn activate-admitted!
  "Activate the exact privately installed Operational owner only after its
   original issuer requalifies it inside the host's activation boundary.
   Does not declare Operational completion."
  [owner]
  (activate! operational-scope owner))

(defn- complete! [scope owner headers]
  (let [{:keys [assessment current! qualify! options writer-code]} (require-installed! scope owner)
        require-current! (fn []
                           (require-current-qualified! scope assessment current! qualify!
                                                       :candidate-changed-at-completion))
        observe! (fn []
                   (require-current!)
                   (let [observed (boot/read-active-private-installation! owner)]
                     (when (= scope operational-scope)
                       (in-process-writer/require-live! writer-code options owner observed)
                       (external-writer/require-live! options owner observed))
                     (when-not (= (:candidate-report assessment) (:candidate observed))
                       (refuse! :completion-candidate-mismatch))
                     ;; The physical observation can take time. Do not use
                     ;; the earlier qualification to authorize a later effect.
                     (require-current!)
                     observed))
        before (observe!)
        reobserve! (completion/exercise! (:system owner) headers)
        ;; Finish the durable reobservation before the final qualification
        ;; and active-generation check, not after the decision.
        result (reobserve!)
        after (observe!)]
    (when-not (= before after) (refuse! :completion-generation-changed))
    {:status :selected-completion-matched :scope scope :binding (:binding assessment)
     :generation (:activation after) :completion result
     :operational-completion :not-issued :release-authority :none :certificate :not-issued}))

(defn complete-admitted!
  "Run selected completion checks on the exact active Operational owner.
   Effectful: requires a fresh dedicated Claim store and trusted access
   headers. Not a general completion certificate; an error after execution
   does not imply that the command was rolled back."
  [owner headers]
  (complete! operational-scope owner headers))

(defn- current-job-reports [assessment job]
  ;; The candidate owner already reconstructed and rechecked the exact run.
  (let [candidate (:candidate-evidence assessment)
        attempt (:collected-attempt candidate)
        markers (get-in attempt [:attempt-input :operational-markers
                                 (str (namespace job) "-" (name job))])
        row (first markers)
        combined (get-in candidate [:execution-summary :combined-selected])]
    (when (and (= :selected-checks-passed-only (:status combined))
           (= (:binding assessment) (:binding candidate) (:binding attempt) (:binding row))
           (= 1 (count markers))
           (= job (:job-id row))
           (contains? (:required-supplement-jobs combined) job)
           (not (contains? (:supplement-job-blockers combined) job))
           (= {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}
              (get-in attempt [:operational-exits :jobs job]))
           (map? (:reports row)))
      (:reports row))))

(defn- current-portable-report [assessment]
  (let [report (:portable (current-job-reports assessment portable/job-id))]
    (when (portable/complete-report? report) report)))

(defn- original-inventory-matched? [assessment report]
  (let [binding (:binding assessment)
        requirements (:requirements assessment)
        source (get-in assessment [:candidate-evidence :source-inventory-evidence])
        source-id (:operational-source-fingerprint binding)
        inventory-id (:operational-inventory-fingerprint binding)]
    (and (= :description-matched (:status source))
         (every? #(= #{} (get source %)) [:missing :unexpected :mismatched])
         (= source-id (:fingerprint source) (:source-inventory-fingerprint requirements))
         (= inventory-id (:operational-inventory-fingerprint requirements))
         (readers/complete-report? (:reader-regressions report))
         (semantics/complete-report? (:semantic-inventory report) source-id inventory-id))))

(defn- original-construction-matched? [assessment]
  (let [source-id (get-in assessment [:binding :operational-source-fingerprint])
        source (get-in assessment [:candidate-evidence :source-inventory-evidence])
        claim-job :operational-job/claim-orders
        reservation-job :operational-job/reservation-installed
        claim (current-job-reports assessment claim-job)
        reservation (current-job-reports assessment reservation-job)]
    (and (string? source-id)
         (= :description-matched (:status source))
         (every? #(= #{} (get source %)) [:missing :unexpected :mismatched])
         (= source-id (:fingerprint source)
            (get-in assessment [:requirements :source-inventory-fingerprint]))
         (construction/complete-report? (:construction claim) source-id)
         (some? reservation)
         (let [required (:jobs (jobs/describe!))]
           (and (jobs/report-matches? (get-in required [claim-job :reports]) claim)
                (jobs/report-matches? (get-in required [reservation-job :reports]) reservation))))))

(defn- original-choreo-matched? [assessment]
  (and (original-construction-matched? assessment)
       (choreo/complete-report?
        (:choreo (current-job-reports assessment :operational-job/claim-orders))
        (get-in assessment [:binding :operational-source-fingerprint]))))

(defn- original-command-recovery-matched? [assessment]
  ;; The selected recovery contract includes conflicting replay, retained
  ;; restart, revocation, concurrent worker recovery and actual unresolved
  ;; browser reload. Require all three reports on this same managed run.
  (let [binding (:binding assessment)
        order-id :operational-job/claim-orders
        orders (current-job-reports assessment order-id)
        recovered (current-job-reports assessment recovery/job-id)
        browsed (current-job-reports assessment browser/job-id)]
    (and orders recovered browsed
         (let [required (:jobs (jobs/describe!))]
           (and (every? (fn [[id offered]]
                          (let [floor (get-in required [id :reports])]
                            (and (seq floor) (jobs/report-matches? floor offered))))
                        [[order-id orders] [recovery/job-id recovered] [browser/job-id browsed]])
                (= :matched-local-store-observations
                   (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
                (inputs/matches-report? binding :browser browsed))))))

(defn- original-backend-commitment-matched? [assessment]
  (let [binding (:binding assessment)
        order-id :operational-job/claim-orders
        orders (current-job-reports assessment order-id)
        recovered (current-job-reports assessment recovery/job-id)]
    (and orders recovered
         (let [required (:jobs (jobs/describe!))]
           (and (every? (fn [[id offered]]
                          (let [floor (get-in required [id :reports])]
                            (and (seq floor) (jobs/report-matches? floor offered))))
                        [[order-id orders] [recovery/job-id recovered]])
                (= :matched-local-store-observations
                   (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
                (backend/complete-report? (:backend-commitment recovered) binding))))))

(defn- original-worker-recovery-matched? [assessment]
  (let [binding (:binding assessment)
        recovered (current-job-reports assessment recovery/job-id)
        required (get-in (jobs/describe!) [:jobs recovery/job-id :reports])]
    (and recovered (seq required)
         (jobs/report-matches? required recovered)
         (= :matched-local-store-observations
            (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
         (worker/complete-report? (:worker-recovery recovered) binding))))

(defn- original-publication-matched? [assessment]
  (let [binding (:binding assessment)
        ids [:operational-job/claim-orders :operational-job/claim-acquisition
             :operational-job/reservation-installed]
        [orders acquisition reservation] (mapv #(current-job-reports assessment %) ids)
        required (:jobs (jobs/describe!))]
    (and (every? (fn [[id report]]
                   (let [floor (get-in required [id :reports])]
                     (and (seq floor) (jobs/report-matches? floor report))))
                 (map vector ids [orders acquisition reservation]))
         (every? (fn [order]
                   (publication/claim-history-matched? (:writer order) (:publication-history order)))
                 (map orders [:helper-1 :helper-2]))
         (publication/complete-report? (:commit-publication acquisition) binding))))

(defn- original-live-acquisition-matched? [assessment]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        attempt (:collected-attempt candidate)
        ids [:operational-job/claim-acquisition :operational-job/reservation-installed]
        [claim reservation] (mapv #(current-job-reports assessment %) ids)
        required (:jobs (jobs/describe!))]
    (and (= (:profile candidate) (:gate-report attempt))
         (acquisition/aleph-gate-matched? binding (:profile candidate)
                                        (get-in candidate [:execution-summary :combined-selected]))
         (every? (fn [[id report]]
                   (let [floor (get-in required [id :reports])]
                     (and (seq floor) (jobs/report-matches? floor report))))
                 (map vector ids [claim reservation]))
         (acquisition/complete-report? (:live-acquisition claim) binding))))

(defn- original-browser-effects-matched? [assessment]
  ;; The original Claim matrix checks wrong target and obsolete connected
  ;; target refusal; the framework scenarios exercise retired generations
  ;; and real managed-response permissions. Both must be current.
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        attempt (:collected-attempt candidate)
        combined (get-in candidate [:execution-summary :combined-selected])
        framework-id inputs/framework-job-id
        shard-id (str (namespace framework-id) "-" (name framework-id))
        rows (get-in attempt [:attempt-input :operational-markers shard-id])
        row (first rows)
        execution (get-in attempt [:jobs shard-id])
        profile (:profile candidate)
        browsed (current-job-reports assessment browser/job-id)
        floor (get-in (jobs/describe!) [:jobs browser/job-id :reports])]
    (and (= 1 (count rows)) (= framework-id (:job-id row))
         (= binding (:binding row) (:binding profile))
         (= profile (:gate-report attempt))
         (= :selected-checks-passed-only (:status profile))
         (contains? (:required-claim-jobs combined) framework-id)
         (contains? (:required-job-ids profile) framework-id)
         (not (contains? (:claim-job-blockers combined) framework-id))
         (= {:status :passed :lane :chromium :selected? true
             :correlation :correlated-exit :receipt-status :passed}
            (select-keys (get-in profile [:job-gates framework-id])
                         [:status :lane :selected? :correlation :receipt-status]))
         (= :correlated-exit (:status execution))
         (= :passed (get-in execution [:receipt :status]))
         (= 0 (get-in execution [:receipt :exit-code]))
         (= binding (get-in execution [:observation :binding]))
         (seq floor) (jobs/report-matches? floor browsed)
         (inputs/matches-report? binding :browser browsed)
         (let [join (inputs/browser-join binding browsed (get-in row [:reports :framework-browser]))]
           (and (= :matched (:status join)) (= join (:browser-join combined)))))))

(defn- original-live-convergence-matched? [assessment]
  ;; Packet 29 adds physical recovery and authorized acquisition to actual
  ;; browser adoption. Do not require those unrelated duties for packet 23.
  (and (original-browser-effects-matched? assessment)
       (original-live-acquisition-matched? assessment)
       (original-worker-recovery-matched? assessment)
       (publication/complete-report?
        (:commit-publication (current-job-reports assessment :operational-job/claim-acquisition))
        (:binding assessment))))

(defn- original-browser-settlement-matched? [assessment]
  (and (original-browser-effects-matched? assessment)
       (settlement/complete-report?
        (:optimistic-settlement (current-job-reports assessment browser/job-id))
        (:binding assessment))))

(defn- original-browser-adapter-matched? [assessment]
  (and (original-browser-effects-matched? assessment)
       (adapter/complete-report?
        (:pure-adapter (current-job-reports assessment browser/job-id))
        (:binding assessment))))

(defn- original-role-execution-matched? [assessment report]
  (and (role/complete-report? (:role-execution report) (:binding assessment))
       (inputs/matches-report? (:binding assessment) :node (current-job-reports assessment portable/job-id))
       (original-browser-effects-matched? assessment)))

(defn- original-submission-matched? [assessment]
  ;; Source-relative retained envelopes, selected Reservation writers and
  ;; the current installed ingress/retirement controls are distinct evidence.
  (let [ids [:operational-job/claim-orders :operational-job/reservation-installed
             :operational-job/writer-isolation-lifecycle]
        [orders reservation lifecycle] (mapv #(current-job-reports assessment %) ids)
        required (:jobs (jobs/describe!))]
    (and (every? (fn [[id report]]
                   (let [floor (get-in required [id :reports])]
                     (and (seq floor) (jobs/report-matches? floor report))))
                 (map vector ids [orders reservation lifecycle]))
         (every? (fn [order]
                   (publication/claim-history-matched? (:writer order) (:publication-history order)))
                 (map orders [:helper-1 :helper-2]))
         (submission/complete-report? (:immutable-submission lifecycle) (:binding assessment)))))

(defn- original-atomic-frame-matched? [assessment]
  ;; The selected guarded images require the original installed writer
  ;; contracts and the physical multi-document executor, not just a plan.
  ;; Actual deployment writer exclusion remains a separate premise.
  (and (original-submission-matched? assessment)
       (original-backend-commitment-matched? assessment)
       (atomic-frame/complete-report?
        (:atomic-frame (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-request-authority-matched? [assessment]
  ;; Require original selected command dispatch and authorized reader
  ;; routes, together with the actual installed principal and context tests.
  ;; This does not authenticate an arbitrary deployment's principal issuer.
  (let [ids [:operational-job/claim-orders :operational-job/claim-acquisition
             :operational-job/reservation-installed]
        [orders acquisition reservation] (mapv #(current-job-reports assessment %) ids)
        required (:jobs (jobs/describe!))]
    (and (every? (fn [[id report]]
                   (let [floor (get-in required [id :reports])]
                     (and (seq floor) (jobs/report-matches? floor report))))
                 (map vector ids [orders acquisition reservation]))
         (authority/complete-report? (:request-authority acquisition) (:binding assessment)))))

(defn- original-host-reports-matched? [assessment]
  ;; Shared original installed lifecycle and Reservation report floor.
  (let [ids [:operational-job/writer-isolation-lifecycle :operational-job/reservation-installed]
        [lifecycle reservation] (mapv #(current-job-reports assessment %) ids)
        required (:jobs (jobs/describe!))]
    (every? (fn [[id report]]
              (let [floor (get-in required [id :reports])]
                (and (seq floor) (jobs/report-matches? floor report))))
            (map vector ids [lifecycle reservation]))))

(defn- original-host-lifecycle-matched? [assessment]
  (and (original-host-reports-matched? assessment)
       (host-lifecycle/complete-report?
        (:host-lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-provider-profile-matched? [assessment]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        combined (get-in candidate [:execution-summary :combined-selected])
        lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle)
        node (current-job-reports assessment portable/job-id)
        browsed (current-job-reports assessment browser/job-id)]
    (and (original-host-reports-matched? assessment)
         (providers/complete-host-report? binding (:provider-profile lifecycle))
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (acquisition/aleph-gate-matched? binding profile combined)
         (providers/matches? binding :aleph
                             (get-in profile [:gates :claim-control/aleph-delivery :observation :facts :provider-profile]))
         (inputs/matches-report? binding :node node)
         (providers/compiler-matches? binding node)
         (original-browser-effects-matched? assessment)
         (providers/compiler-matches? binding browsed))))

(defn- original-installed-adoption-matched? [assessment]
  ;; Installed ownership, physical route dispatch and original request
  ;; callbacks must agree on the selected run. No exhaustive route census.
  (and (original-host-reports-matched? assessment)
       (original-request-authority-matched? assessment)
       (adoption/complete-report?
        (:installed-adoption (current-job-reports assessment :operational-job/claim-acquisition))
        (:binding assessment))))

(defn- original-application-inventory-matched? [assessment report]
  ;; The independently reviewed selected denominator must agree with the
  ;; current construction, installed adoption and protected ingress floor.
  ;; This does not discharge the eight separate source-enumeration duties.
  (and (original-inventory-matched? assessment report)
       (original-construction-matched? assessment)
       (original-installed-adoption-matched? assessment)
       (app-inventory/complete-report?
        (:application-inventory (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-installed-acceptance-matched? [assessment]
  ;; Both original applications must use the shared authoring boundary and
  ;; installed routes, retain originating publication, and exhibit the
  ;; positive and adverse browser histories with current artifacts and
  ;; recovery. These are bounded samples, not arbitrary application proof.
  (and (original-construction-matched? assessment)
       (original-installed-adoption-matched? assessment)
       (original-publication-matched? assessment)
       (original-live-convergence-matched? assessment)))

(defn- original-release-build-matched? [assessment]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        combined (get-in candidate [:execution-summary :combined-selected])
        gates (:profile candidate)
        node (current-job-reports assessment portable/job-id)
        browsed (current-job-reports assessment browser/job-id)
        receipt (get-in binding [:artifact-binding :receipt])
        controls (set (keys (:controls (profile/describe!))))
        floors (:jobs (jobs/describe!))]
    (and (= :selected-checks-passed-only (:status combined) (:status gates))
         (= claim-jobs/required-job-ids (:required-claim-jobs combined) (:required-job-ids gates))
         (= jobs/required-job-ids (:required-supplement-jobs combined))
         (= controls (:required-claim-controls combined) (:required-gates gates) (set (keys (:gates gates))))
         (= claim-jobs/required-job-ids (set (keys (:job-gates gates))))
         (every? #(= :passed (:status %)) (concat (vals (:gates gates)) (vals (:job-gates gates))))
         (every? (fn [id]
                   (let [floor (get-in floors [id :reports])]
                     (and (seq floor) (jobs/report-matches? floor (current-job-reports assessment id)))))
                 jobs/required-job-ids)
         (every? #(= {} (get combined %)) [:claim-job-blockers :claim-control-blockers :supplement-job-blockers])
         (= #{} (:boundary-blockers combined))
         (= binding (:binding gates))
         (= receipt (get-in gates [:gates :claim-control/current-installation :observation :facts :receipt])
            (get-in gates [:gates :claim-control/strict-browser-settlement :observation :facts :startup :receipt]))
         (= :selected-checks-passed-only (get-in candidate [:candidate :status]))
         (= (:artifact receipt) (get-in candidate [:candidate :artifact]))
         (= (:stamp receipt) (get-in candidate [:candidate :browser-stamp]))
         (inputs/matches-report? binding :node node)
         (providers/compiler-matches? binding node)
         (original-browser-effects-matched? assessment)
         (providers/compiler-matches? binding browsed)
         (release-build/matches? binding (:release-build candidate) node browsed))))

(defn- original-operating-envelope-matched? [assessment]
  (let [binding (:binding assessment)
        facts (get-in assessment [:candidate-evidence :profile :gates
                                  :claim-control/aleph-delivery :observation :facts])]
    (and (original-live-acquisition-matched? assessment)
         (original-worker-recovery-matched? assessment)
         (envelope/reference-matches? binding
          (:operating-envelope (current-job-reports assessment :operational-job/claim-acquisition)))
         (providers/matches? binding :aleph (:provider-profile facts))
         (envelope/aleph-matches? binding (:operating-envelope facts)))))

(defn- original-release-lifecycle-matched? [assessment]
  ;; The current startup control supplies the bound artifact; the separate
  ;; physical regression hosts exercise admission, fencing and rollback.
  ;; Neither is a claim about a future production installation.
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        gates (mapv #(get-in profile [:gates %])
                    [:claim-control/current-installation :claim-control/wrong-initializer])
        facts (mapv #(get-in % [:observation :facts]) gates)
        receipt (get-in binding [:artifact-binding :receipt])]
    (and (original-host-lifecycle-matched? assessment)
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (some? receipt)
         (apply = facts)
         (= receipt (:receipt (first facts)))
         (every? #(and (= :passed (:status %)) (= :observed-match (:control-status %))
                       (= binding (get-in % [:observation :binding]))) gates)
         (release-lifecycle/complete-report?
          binding (:release-lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle))))))

(defn- original-generation-matched? [assessment]
  (and (original-browser-effects-matched? assessment)
       (let [browsed (current-job-reports assessment browser/job-id)]
         (generation/matches? (:binding assessment) browsed (:generation-compatibility browsed)))))

(defn- original-release-completion-matched? [assessment]
  ;; The paired generations include the actual retained asset and client
  ;; controls; the submission report includes physical held-response
  ;; retirement. The completion regression uses a separate fixture owner.
  ;; Actual completion of this candidate remains a later decision.
  (and (original-release-lifecycle-matched? assessment)
       (original-generation-matched? assessment)
       (original-submission-matched? assessment)
       (release-completion/complete-report?
        (:binding assessment)
        (:release-completion (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))))

(defn- original-constructor-source-matched? [assessment report]
  (and (constructor-source/original-duty? (:requirements assessment))
       (original-application-inventory-matched? assessment report)
       (original-atomic-frame-matched? assessment)
       (constructor-source/complete-report?
        (:binding assessment)
        (:constructor-source (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))))

(defn- original-role-source-matched? [assessment report]
  (and (role-source/original-duty? (:requirements assessment))
       (role-source/matches? (:binding assessment)
                             (:role-source (current-job-reports assessment :operational-job/claim-orders)))
       (original-choreo-matched? assessment)
       (original-role-execution-matched? assessment report)
       (original-browser-adapter-matched? assessment)
       (original-command-recovery-matched? assessment)
       (original-request-authority-matched? assessment)
       (original-live-acquisition-matched? assessment)))

(defn- original-rendered-source-matched? [assessment]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        facts (get-in profile [:gates :claim-control/current-installation :observation :facts])]
    (and (rendered-source/original-duty? (:requirements assessment))
         (rendered-source/matches? binding (:rendered-source
                                          (current-job-reports assessment :operational-job/claim-acquisition)))
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (startup/matches? binding facts)
         (original-construction-matched? assessment)
         (original-installed-adoption-matched? assessment)
         (original-live-acquisition-matched? assessment)
         (original-browser-effects-matched? assessment)
         (original-command-recovery-matched? assessment))))

(defn- original-claim-deployment-matched? [assessment]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        gates (mapv #(get-in profile [:gates %])
                    [:claim-control/current-installation :claim-control/wrong-initializer])
        facts (mapv #(get-in % [:observation :facts]) gates)]
    (and (claim-deployment/original-duty? (:requirements assessment))
         (claim-deployment/matches? binding (:claim-deployment
                                  (current-job-reports assessment :operational-job/claim-acquisition)))
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (apply = facts)
         (every? #(and (= :passed (:status %)) (= :observed-match (:control-status %))
                       (= binding (get-in % [:observation :binding]))) gates)
         (startup/matches? binding (first facts))
         (original-construction-matched? assessment)
         (original-installed-adoption-matched? assessment)
         (original-host-lifecycle-matched? assessment))))

(defn- original-claim-writers-matched? [assessment]
  (and (claim-writers/original-duty? (:requirements assessment))
       (claim-writers/matches? (:binding assessment)
                              (:claim-writers (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (claim-writers/orders-match? (current-job-reports assessment :operational-job/claim-orders))
       (original-claim-deployment-matched? assessment)
       (original-atomic-frame-matched? assessment)
       (original-worker-recovery-matched? assessment)
       (original-publication-matched? assessment)))

(defn- original-reservation-deployment-matched? [assessment]
  (and (reservation-deployment/original-duty? (:requirements assessment))
       (reservation-deployment/matches?
        (:binding assessment)
        (:reservation-deployment (current-job-reports assessment :operational-job/claim-acquisition)))
       (original-construction-matched? assessment)
       (original-installed-adoption-matched? assessment)
       (original-live-acquisition-matched? assessment)
       (original-host-lifecycle-matched? assessment)))

(defn- original-reservation-writers-matched? [assessment]
  (and (reservation-writers/original-duty? (:requirements assessment))
       (reservation-writers/matches?
        (:binding assessment)
        (:reservation-writers (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (reservation-writers/retained-matches?
        (current-job-reports assessment :operational-job/reservation-installed))
       (original-reservation-deployment-matched? assessment)
       (original-submission-matched? assessment)
       (original-atomic-frame-matched? assessment)))

(defn- original-reservation-initializer-matched? [assessment]
  (and (reservation-initializer/original-duty? (:requirements assessment))
       (reservation-initializer/matches?
        (:binding assessment)
        (:reservation-initializer (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (reservation-initializer/retained-matches?
        (current-job-reports assessment :operational-job/reservation-installed))
       (original-reservation-writers-matched? assessment)))

(defn- qualify-operational! [assessment]
  ;; The independently qualified managed observer is a trusted premise,
  ;; not a proof of the runtime or of unrelated original duties.
  (let [decision (custody/qualify! assessment)
        custody? (= :independently-qualified (:workspace-custody decision))
        report (when custody? (current-portable-report assessment))
        required (get-in assessment [:requirements :required-evidence])
        managed-execution (delay (run/managed-execution-matched? assessment))]
    (cond-> {:scope operational-scope :assessment assessment
             :workspace-custody (:workspace-custody decision)
             :qualified-duties (cond-> #{}
                                 (and report (contains? required [:packet 5]))
                                 (conj [:packet 5])
                                 (and report (contains? required [:packet 3])
                                      (readers/complete-report? (:reader-regressions report)))
                                 (conj [:packet 3])
                                 (and report (contains? required [:packet 1])
                                      (original-inventory-matched? assessment report))
                                 (conj [:packet 1])
                                 (and custody? (contains? required [:packet 11])
                                      (original-construction-matched? assessment))
                                 (conj [:packet 11])
                                 (and custody? (contains? required [:packet 19])
                                      (original-choreo-matched? assessment))
                                 (conj [:packet 19])
                                 (and custody? (contains? required [:packet 12])
                                      (original-command-recovery-matched? assessment))
                                 (conj [:packet 12])
                                 (and custody? (contains? required [:packet 17])
                                      (original-backend-commitment-matched? assessment))
                                 (conj [:packet 17])
                                 (and custody? (contains? required [:packet 27])
                                      (original-worker-recovery-matched? assessment))
                                 (conj [:packet 27])
                                 (and custody? (contains? required [:packet 26])
                                      (original-publication-matched? assessment))
                                 (conj [:packet 26])
                                 (and custody? (contains? required [:packet 28])
                                      (original-live-acquisition-matched? assessment))
                                 (conj [:packet 28])
                                 (and custody? (contains? required [:packet 29])
                                      (original-live-convergence-matched? assessment))
                                 (conj [:packet 29])
                                 (and custody? (contains? required [:packet 23])
                                      (original-browser-effects-matched? assessment))
                                 (conj [:packet 23])
                                 (and custody? (contains? required [:packet 24])
                                      (original-browser-settlement-matched? assessment))
                                 (conj [:packet 24])
                                 (and custody? (contains? required [:packet 22])
                                      (original-browser-adapter-matched? assessment))
                                 (conj [:packet 22])
                                 (and report (contains? required [:packet 21])
                                      (original-role-execution-matched? assessment report))
                                 (conj [:packet 21])
                                 (and custody? (contains? required [:packet 14])
                                      (original-submission-matched? assessment))
                                 (conj [:packet 14])
                                 (and custody? (contains? required [:packet 15])
                                      (original-atomic-frame-matched? assessment))
                                 (conj [:packet 15])
                                 (and custody? (contains? required [:packet 10])
                                      (original-request-authority-matched? assessment))
                                 (conj [:packet 10])
                                 (and custody? (contains? required [:packet 9])
                                      (original-host-lifecycle-matched? assessment))
                                 (conj [:packet 9])
                                 (and custody? (contains? required [:packet 8])
                                      (original-provider-profile-matched? assessment))
                                 (conj [:packet 8])
                                 (and custody? (contains? required [:packet 31])
                                      (original-installed-adoption-matched? assessment))
                                 (conj [:packet 31])
                                 (and report (contains? required [:packet 30])
                                      (original-application-inventory-matched? assessment report))
                                 (conj [:packet 30])
                                 (and custody? (contains? required [:packet 34])
                                      (original-installed-acceptance-matched? assessment))
                                 (conj [:packet 34])
                                 (and custody? (contains? required [:packet 62])
                                      (original-release-build-matched? assessment))
                                 (conj [:packet 62])
                                 (and custody? (contains? required [:packet 59])
                                      @managed-execution)
                                 (conj [:packet 59])
                                 (and custody? (contains? required [:packet 61])
                                      (= :matched (:managed-retry decision)) @managed-execution)
                                 (conj [:packet 61])
                                 (and custody? (contains? required [:packet 60])
                                      (original-operating-envelope-matched? assessment))
                                 (conj [:packet 60])
                                 (and custody? (contains? required [:packet 35])
                                      @managed-execution
                                      (evidence/original-candidate-floor-matched? assessment)
                                      (release-decisions/complete-report?
                                       (:binding assessment)
                                       (:release-decisions (current-job-reports assessment :operational-job/writer-isolation-lifecycle))))
                                 (conj [:packet 35])
                                 (and custody? (contains? required [:packet 36])
                                      @managed-execution
                                      (original-release-build-matched? assessment)
                                      (applicability/matches?
                                       (:binding assessment) (:candidate-evidence assessment)
                                       (:release-applicability (current-job-reports assessment :operational-job/writer-isolation-lifecycle))))
                                 (conj [:packet 36])
                                 (and custody? (contains? required [:packet 37])
                                      @managed-execution
                                      (original-release-lifecycle-matched? assessment))
                                 (conj [:packet 37])
                                 (and custody? (contains? required [:packet 38]) @managed-execution
                                      (original-generation-matched? assessment))
                                 (conj [:packet 38])
                                 (and custody? (contains? required [:packet 39]) @managed-execution
                                      (original-release-completion-matched? assessment))
                                 (conj [:packet 39])
                                 (and report (contains? required [:source-duty constructor-source/duty])
                                      @managed-execution
                                      (original-constructor-source-matched? assessment report))
                                 (conj [:source-duty constructor-source/duty])
                                 (and report (contains? required [:source-duty role-source/duty])
                                      @managed-execution
                                      (original-role-source-matched? assessment report))
                                 (conj [:source-duty role-source/duty])
                                 (and custody? (contains? required [:source-duty rendered-source/duty])
                                      @managed-execution
                                      (original-rendered-source-matched? assessment))
                                 (conj [:source-duty rendered-source/duty])
                                 (and custody? (contains? required [:source-duty claim-deployment/duty])
                                      @managed-execution
                                      (original-claim-deployment-matched? assessment))
                                 (conj [:source-duty claim-deployment/duty])
                                 (and custody? (contains? required [:source-duty claim-writers/duty])
                                      @managed-execution
                                      (original-claim-writers-matched? assessment))
                                 (conj [:source-duty claim-writers/duty])
                                 (and custody? (contains? required [:source-duty reservation-deployment/duty])
                                      @managed-execution
                                      (original-reservation-deployment-matched? assessment))
                                 (conj [:source-duty reservation-deployment/duty])
                                 (and custody? (contains? required [:source-duty reservation-writers/duty])
                                      @managed-execution
                                      (original-reservation-writers-matched? assessment))
                                 (conj [:source-duty reservation-writers/duty])
                                 (and custody? (contains? required [:source-duty reservation-initializer/duty])
                                      @managed-execution
                                      (original-reservation-initializer-matched? assessment))
                                 (conj [:source-duty reservation-initializer/duty]))}
      (:custody-refusal decision) (assoc :custody-refusal (:custody-refusal decision)))))

(defn- qualify-operational-candidate! [assessment options]
  (let [qualified (qualify-operational! assessment)]
    (assoc qualified :prepared-writer-premises
           (cond-> #{}
             (and (= :independently-qualified (:workspace-custody qualified))
                  (contains? (get-in assessment [:requirements :required-evidence]) database-owner/duty)
                  (database-owner/original-duty? assessment)
                  (run/managed-execution-matched? assessment)
                  (original-claim-deployment-matched? assessment)
                  (database-owner/prepared? options))
             (conj database-owner/duty)
             (and (= :independently-qualified (:workspace-custody qualified))
                  (contains? (get-in assessment [:requirements :required-evidence]) in-process-writer/duty)
                  (in-process-writer/original-duty? assessment)
                  (database-owner/original-duty? assessment)
                  (contains? (get-in assessment [:requirements :required-evidence]) database-owner/duty)
                  (run/managed-execution-matched? assessment)
                  (original-claim-writers-matched? assessment)
                  (database-owner/prepared? options)
                  (in-process-writer/prepared?))
             (conj in-process-writer/duty)
             (and (= :independently-qualified (:workspace-custody qualified))
                  (contains? (get-in assessment [:requirements :required-evidence]) external-writer/duty)
                  (external-writer/original-duty? assessment)
                  (database-owner/original-duty? assessment)
                  (contains? (get-in assessment [:requirements :required-evidence]) database-owner/duty)
                  (run/managed-execution-matched? assessment)
                  (original-claim-deployment-matched? assessment)
                  (original-host-lifecycle-matched? assessment)
                  (external-writer/prepared? options))
             (conj external-writer/duty)))))

(defn request-managed-custody-review!
  "Recollect the current candidate through the original admission precheck
   and obtain the unsigned subject for independent managed-execution review.
   Neither this request nor a matching signature alone qualifies any duty."
  [root bound attempt options submitted]
  (let [current! #(evidence/assess-operational-admission! root bound attempt options submitted)
        assessment (current!)]
    (require-eligible-candidate! operational-scope assessment)
    (let [request (custody/review-request! assessment)]
      (when-not (= assessment (current!)) (refuse! :candidate-changed))
      request)))

(defn request-managed-retry-custody-review!
  "Request the unsigned v2 owner review; retain the original stopped adverse
   basket separately. No retry evidence is imported into the current run."
  [root bound attempt options submitted previous-attempt stopped-at]
  (let [current! #(evidence/assess-operational-admission! root bound attempt options submitted)
        assessment (current!)]
    (require-eligible-candidate! operational-scope assessment)
    (let [request (custody/retry-review-request! assessment previous-attempt stopped-at)]
      (when-not (= assessment (current!)) (refuse! :candidate-changed))
      request)))

(defn admit-operational!
  "Reconstruct the actual candidate and require independent qualification.
   Throws typed refusal before acquiring a host until qualification exists."
  [root bound attempt options submitted]
  (issue! operational-scope
          #(evidence/assess-operational-admission! root bound attempt options submitted)
          #(qualify-operational-candidate! % options) options))

(defn install-admitted!
  "Consume an exact, current Operational admission once. Acquisition uses
   the captured options, not caller replacements, and remains private.
   This entry neither activates the owner nor declares Operational completion."
  [handle]
  (consume! operational-scope handle))
