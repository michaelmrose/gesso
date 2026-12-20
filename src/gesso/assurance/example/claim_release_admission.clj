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
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.operational-live-acquisition :as acquisition]
            [gesso.assurance.operational-role-execution :as role]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-application-inventory :as app-inventory]
            [gesso.assurance.operational-release-build :as release-build]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.operational-release-applicability :as applicability]
            [gesso.assurance.operational-generation :as generation]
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
            [gesso.assurance.operational-external-writer :as external-writer]
            [gesso.live.outbox.host :as host]))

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
                        :unqualified-duties (reduce disj (:qualified-duties expected) (:qualified-duties qualification))
                        :unprepared-writer-premises (reduce disj writer-duties (:prepared-writer-premises qualification))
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

(def ^:private lifecycle-premise
  :gesso.assurance.reference-writer-isolation/lifecycle-isolation)
(def ^:private lifecycle-duty [:writer-premise lifecycle-premise])
(def ^:private lifecycle-dependencies
  #{database-owner/duty in-process-writer/duty external-writer/duty database-owner/storage-duty})
(def ^:private lifecycle-requirement
  {:proposition [:gesso.assurance.reference-writer-isolation/exclusion-through-acquisition-activation-operation-drain-and-close]
   :dependencies (set (map second lifecycle-dependencies))
   :required-subject :exact-installed-deployment
   :required-interval :one-owned-generation-from-acquisition-through-close})

(defn- require-live-writer-premises! [assessment writer-code options owner observed read-current!]
  ;; Each original validator checks the exact registered generation. The
  ;; enclosing phase also checks its original fence/active observation on
  ;; both sides; activation holds the host retirement lock throughout.
  ;; These are point checks, not continuous isolation or historical proof.
  (let [matched (when (and (in-process-writer/require-live! writer-code options owner observed)
                          (external-writer/require-live! options owner observed)
                          (database-owner/require-storage-live! options owner observed)
                          (= observed (read-current! owner)))
                  (conj lifecycle-dependencies lifecycle-duty))
        required (into #{} (filter #(= :writer-premise (first %)))
                       (get-in assessment [:requirements :required-evidence]))]
    (when-not (and (= required matched)
                   (= lifecycle-requirement (get-in assessment [:requirements :writer-premises lifecycle-premise])))
      (refuse! :live-writer-premises-incomplete {:matched matched}))
    matched))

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
                                      observed (boot/read-private-installation! owner)]
                                  (require-live-writer-premises! assessment writer-code options owner observed
                                                                 boot/read-private-installation!)))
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
            (require-live-writer-premises! assessment writer-code options owner observed
                                           boot/read-private-installation!))
          (reset! owner-ref (java.lang.ref.WeakReference. owner))
          (locking installed
            (.put installed (:private-installation-token owner)
                  {:scope scope :owner (java.lang.ref.WeakReference. owner)
                   :assessment assessment :current! current! :qualify! qualify! :options options :writer-code writer-code
                   :completion-record (atom nil) :closed-review (atom nil)}))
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

(defn- observe-completion-owner! [scope owner {:keys [assessment current! qualify! options writer-code]}]
  (let [require-current! #(require-current-qualified! scope assessment current! qualify!
                                                      :candidate-changed-at-completion)]
    (require-current!)
    (let [observed (boot/read-active-private-installation! owner)
          writers (when (= scope operational-scope)
                    (require-live-writer-premises! assessment writer-code options owner observed
                                                   boot/read-active-private-installation!))]
      (when-not (= (:candidate-report assessment) (:candidate observed))
        (refuse! :completion-candidate-mismatch))
      ;; Requalification and physical observations must bracket the decision.
      (require-current!)
      {:owner observed :matched-writer-premises writers})))

(defn- complete! [scope owner headers]
  (let [{:keys [assessment completion-record] :as entry} (require-installed! scope owner)
        operational? (= scope operational-scope)
        before (observe-completion-owner! scope owner entry)
        submission-started? (volatile! false)]
    ;; Reserve the effectful exercise before entering it. In particular, two
    ;; callers must not both pass the fresh-store check before either records
    ;; completion. Preserve the active-owner check even for a recorded owner.
    (when operational?
      (let [[prior _] (swap-vals! completion-record #(if (nil? %) ::completion-in-progress %))]
        (when prior
          (refuse! (case prior
                     ::completion-in-progress :completion-in-progress
                     ::completion-outcome-unresolved :completion-outcome-unresolved
                     :completion-already-recorded)))))
    (try
      (let [exercise!
            (fn []
              (let [reobserve! (if operational?
                                 (completion/exercise! (:system owner) headers true
                                                       #(vreset! submission-started? true))
                                 (completion/exercise! (:system owner) headers))
                    result (reobserve!)
                    after (observe-completion-owner! scope owner entry)]
                (when-not (= before after) (refuse! :completion-generation-changed))
                (when operational?
                  ;; Only the original registered owner retains a successful witness.
                  ;; No authority follows from this cut.
                  (when-not (compare-and-set! completion-record ::completion-in-progress
                                             {:observation after :result result :reobserve! reobserve!
                                              :completed-at (str (java.time.Instant/now))})
                    (refuse! :completion-reservation-changed)))
                {:status :selected-completion-matched :scope scope :binding (:binding assessment)
                 :generation (get-in after [:owner :activation]) :completion result
                 :operational-completion :not-issued :release-authority :none :certificate :not-issued}))]
        (if operational?
          (host/with-private-exercise! (:system owner) exercise!)
          (exercise!)))
      (finally
        ;; A failed POST may still be running on the server. A fresh-store
        ;; read cannot prove it did not commit or will not commit later.
        ;; Only failures before the submission boundary permit another try.
        (when operational?
          (compare-and-set! completion-record ::completion-in-progress
                            (when @submission-started? ::completion-outcome-unresolved)))))))

(defn complete-admitted!
  "Run selected completion checks on the exact active Operational owner.
   Effectful: requires a fresh dedicated Claim store and trusted access
   headers. Not a general completion certificate. After a failed attempt
   that may have submitted a command, retire this owner without certification;
   neither retry nor rollback is established by an error."
  [owner headers]
  (complete! operational-scope owner headers))

(defn request-operational-completion-review!
  "Reobserve the retained completion on the original active owner without
   submitting another command. This unsigned review subject is not release
   authority. The five original deployment premises still require independent
   review, including the acquisition-through-close interval."
  [owner]
  (let [{:keys [assessment options completion-record writer-code] :as entry}
        (require-installed! operational-scope owner)
        {:keys [observation result reobserve! completed-at] :as retained} @completion-record]
    (when (= ::completion-in-progress retained) (refuse! :completion-in-progress))
    (when (= ::completion-outcome-unresolved retained) (refuse! :completion-outcome-unresolved))
    (when-not retained (refuse! :completion-not-recorded))
    (let [before (observe-completion-owner! operational-scope owner entry)
          _ (when-not (= observation before) (refuse! :completion-generation-changed))
          current-result (reobserve!)
          after (observe-completion-owner! operational-scope owner entry)]
      (when-not (= result current-result) (refuse! :completion-witness-changed))
      (when-not (= observation after) (refuse! :completion-generation-changed))
      {:status :independent-review-required
       :decision-format custody/completion-decision-format
       :review-scope custody/completion-review-scope
       :subject {:completed-at completed-at :binding (:binding assessment)
                 ;; The checked initialization root contains an actual JVM
                 ;; Instant. Preserve its full precision as ISO-8601 text
                 ;; in this EDN review format, not a #object printout.
                 :active-owner (cond-> (:owner after)
                                 (get-in after [:owner :installation :initialization-root])
                                 (update-in [:installation :initialization-root :system-time] str))
                 :deployment (select-keys options [:source-id :writer-isolation :local-custody])
                 :writer-code writer-code
                 :completion result
                 :required-evidence (get-in assessment [:requirements :required-evidence])
                 :matched-writer-premises (:matched-writer-premises after)
                 :required-writer-premises (get-in assessment [:requirements :writer-premises])}
       :continuous-isolation :not-established
       :operational-completion :not-issued :release-authority :none :certificate :not-issued})))

(defn approve-operational-completion!
  "Consume the independent deployment owner's signed review of the retained
   completion. Reobserve and reverify on the same owner. Approval of this
   prefix is conditional and does not discharge the acquisition-through-close
   premises or grant release authority."
  [owner]
  (let [before (request-operational-completion-review! owner)
        decision (custody/qualify-completion! (:subject before))]
    (when-not (= :independently-approved (:deployment-review decision))
      (refuse! :deployment-review-incomplete {:custody-refusal (:custody-refusal decision)}))
    (let [after (request-operational-completion-review! owner)]
      (when-not (= before after) (refuse! :completion-review-changed))
      (when-not (= decision (custody/qualify-completion! (:subject after)))
        (refuse! :deployment-decision-changed))
      (assoc after :status :independent-completion-review-matched
             :deployment-approval decision))))

(defn close-admitted-for-review!
  "Requalify the signed active prefix and drain the original owner under
   its retirement lock. Retain the exact closed subject for external review.
   A failed drain leaves cleanup to the ordinary same-owner stop path and
   does not issue a closed subject or a release decision."
  [owner]
  (let [{:keys [closed-review]} (require-installed! operational-scope owner)
        {:keys [review retirement]}
        (host/retire-private-with-observation!
         (:system owner) #(approve-operational-completion! owner))
        prefix (:subject review)
        activation (get-in prefix [:active-owner :activation])]
    (when-not (and (= (:source-id activation) (:source-id retirement))
                   (= (:worker-ref activation) (:worker-ref retirement))
                   (= :selected-drain-and-close-observed (:status retirement))
                   (= :drained (:listener retirement))
                   (not (.isBefore (java.time.Instant/parse (:began-at retirement))
                                   (java.time.Instant/parse (:completed-at prefix))))
                   (not (.isBefore (java.time.Instant/parse (:closed-at retirement))
                                   (java.time.Instant/parse (:began-at retirement)))))
      (refuse! :closed-completion-witness-mismatch))
    (let [result {:status :closed-deployment-review-required
                  :decision-format custody/closed-decision-format
                  :review-scope custody/closed-review-scope
                  :subject {:active-prefix prefix :prefix-approval (:deployment-approval review)
                            :retirement retirement}
                  :continuous-isolation :not-established
                  :operational-completion :not-issued :release-authority :none :certificate :not-issued}]
      (when-not (compare-and-set! closed-review nil result)
        (refuse! :closed-completion-already-recorded))
      result)))

(defn request-operational-closed-review!
  "Read the retained closed subject of the original registered owner only."
  [owner]
  (let [{:keys [closed-review]} (require-installed! operational-scope owner)]
    (or @closed-review (refuse! :closed-completion-not-recorded))))

(defn approve-operational-closed-review!
  "Consume the independently signed full-interval decision for the original
   registered, retired owner. Qualify only its five writer premises, under
   the external reviewer's observation and key-custody assumptions. This
   is not an Operational release or authority to start another owner."
  [owner]
  (let [before (request-operational-closed-review! owner)
        decision (custody/qualify-closed! (:subject before))]
    (when-not (= :independently-approved (:deployment-review decision))
      (refuse! :closed-deployment-review-incomplete {:custody-refusal (:custody-refusal decision)}))
    (let [after (request-operational-closed-review! owner)]
      (when-not (= before after) (refuse! :closed-completion-review-changed))
      (when-not (= decision (custody/qualify-closed! (:subject after)))
        (refuse! :closed-deployment-decision-changed))
      (assoc after :status :independent-closed-review-matched
             :continuous-isolation :independently-qualified
             :qualified-writer-premises (get-in after [:subject :active-prefix :matched-writer-premises])
             :closed-deployment-approval decision))))

(defn finalize-operational-completion!
  "Compose the original candidate qualification with the signed full-interval
   review of its exact retired owner. The result certifies only that historical
   supported generation under the named external trust premises. It is not
   a runtime admission handle, nor permission to start a successor."
  [owner]
  (let [{:keys [assessment current! qualify! writer-code]} (require-installed! operational-scope owner)
        before (approve-operational-closed-review! owner)
        prefix (get-in before [:subject :active-prefix])
        floor (:requirements assessment)
        required (:required-evidence floor)
        writer-duties (into #{} (filter #(= :writer-premise (first %))) required)
        candidate-duties (reduce disj required writer-duties)]
    (when-not (and (= floor (requirements/describe!))
                   (= 45 (count required)) (= 40 (count candidate-duties))
                   (= 5 (count writer-duties))
                   (= required (:required-evidence prefix))
                   (= (:writer-premises floor) (:required-writer-premises prefix))
                   (= (:binding assessment) (:binding prefix))
                   (= writer-code (:writer-code prefix))
                   (= :independent-closed-review-matched (:status before))
                   (= :independently-qualified (:continuous-isolation before))
                   (= writer-duties (:qualified-writer-premises before)))
      (refuse! :operational-completion-floor-mismatch))
    ;; The actual candidate qualifier must still satisfy its entire original
    ;; non-writer floor. A closed signature cannot rescue stale or missing
    ;; managed evidence. Do not acquire or inspect a now-closed provider.
    (in-process-writer/require-current! writer-code)
    (require-current-qualified! operational-scope assessment current! qualify!
                                :candidate-changed-at-final-completion)
    (when-not (= before (approve-operational-closed-review! owner))
      (refuse! :closed-completion-review-changed))
    (in-process-writer/require-current! writer-code)
    {:status :operational-completion-qualified
     :scope operational-scope
     :certificate-scope :exact-retired-generation
     :profile-id (:profile-id floor)
     :binding (:binding assessment)
     :qualified-duties (into candidate-duties writer-duties)
     :candidate-duties candidate-duties
     :qualified-writer-premises writer-duties
     :closed-deployment (:subject before)
     :closed-deployment-approval (:closed-deployment-approval before)
     :trust-premises #{:independently-provisioned-managed-execution-owner
                       :independently-provisioned-deployment-owner
                       :trusted-loaded-candidate-code}
     :operational-completion :issued :certificate :issued
     :release-authority :none :runtime-effect-permission :none}))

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

(defn- qualification-evaluation [assessment]
  ;; Only immutable report comparisons are shared. The original job floor
  ;; is reconstructed lazily for each decision, inside the current! checks.
  ;; Nothing here is retained in an admission or installed owner. Custody,
  ;; writer preparation, source freshness and live checks remain separate.
  (let [floors (delay (:jobs (jobs/describe!)))]
    {:assessment assessment
     :managed-execution (delay (run/managed-execution-matched? assessment))
     :report-matches (atom {})
     :job-matches (into {}
                        (for [id jobs/required-job-ids]
                          [id (delay
                                (let [floor (get-in @floors [id :reports])]
                                  (and (seq floor)
                                       (jobs/report-matches? floor (current-job-reports assessment id)))))]))}))

(defn- job-floor-matched? [evaluation id]
  (when-let [match (get-in evaluation [:job-matches id])]
    @match))

(defn- shared-report-match? [evaluation predicate]
  ;; Call only for retained-report comparisons, never current source or
  ;; physical observations. Cache false/nil too, and only for this decision.
  (let [cache (:report-matches evaluation)
        result (delay (predicate evaluation))]
    @(get (swap! cache #(if (contains? % predicate) % (assoc % predicate result)))
          predicate)))

(defn- original-inventory-matched? [{:keys [assessment]} report]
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

(defn- original-construction-matched? [{:keys [assessment] :as evaluation}]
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
         (job-floor-matched? evaluation claim-job)
         (job-floor-matched? evaluation reservation-job))))

(defn- original-choreo-matched? [{:keys [assessment] :as evaluation}]
  (and (shared-report-match? evaluation #'original-construction-matched?)
       (choreo/complete-report?
        (:choreo (current-job-reports assessment :operational-job/claim-orders))
        (get-in assessment [:binding :operational-source-fingerprint]))))

(defn- original-command-recovery-matched? [{:keys [assessment] :as evaluation}]
  ;; The selected recovery contract includes conflicting replay, retained
  ;; restart, revocation, concurrent worker recovery and actual unresolved
  ;; browser reload. Require all three reports on this same managed run.
  (let [binding (:binding assessment)
        order-id :operational-job/claim-orders
        orders (current-job-reports assessment order-id)
        recovered (current-job-reports assessment recovery/job-id)
        browsed (current-job-reports assessment browser/job-id)]
    (and orders recovered browsed
         (every? #(job-floor-matched? evaluation %) [order-id recovery/job-id browser/job-id])
         (= :matched-local-store-observations
            (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
         (inputs/matches-report? binding :browser browsed))))

(defn- original-backend-commitment-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        order-id :operational-job/claim-orders
        orders (current-job-reports assessment order-id)
        recovered (current-job-reports assessment recovery/job-id)]
    (and orders recovered
         (every? #(job-floor-matched? evaluation %) [order-id recovery/job-id])
         (= :matched-local-store-observations
            (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
         (floors/complete-report? :reviewed-mapped-backend-commitment-v1 (:backend-commitment recovered) binding))))

(defn- original-worker-recovery-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        recovered (current-job-reports assessment recovery/job-id)]
    (and recovered (job-floor-matched? evaluation recovery/job-id)
         (= :matched-local-store-observations
            (:status (recovery/origin-diagnostics binding (get-in recovered [:recovery :origin]))))
         (floors/complete-report? :reviewed-outbox-worker-recovery-v1 (:worker-recovery recovered) binding))))

(defn- original-publication-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        ids [:operational-job/claim-orders :operational-job/claim-acquisition
             :operational-job/reservation-installed]
        orders (current-job-reports assessment :operational-job/claim-orders)
        acquisition (current-job-reports assessment :operational-job/claim-acquisition)]
    (and (every? #(job-floor-matched? evaluation %) ids)
         (every? (fn [order]
                   (publication/claim-history-matched? (:writer order) (:publication-history order)))
                 (map orders [:helper-1 :helper-2]))
         (publication/complete-report? (:commit-publication acquisition) binding))))

(defn- original-live-acquisition-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        attempt (:collected-attempt candidate)
        ids [:operational-job/claim-acquisition :operational-job/reservation-installed]
        claim (current-job-reports assessment :operational-job/claim-acquisition)]
    (and (= (:profile candidate) (:gate-report attempt))
         (acquisition/aleph-gate-matched? binding (:profile candidate)
                                        (get-in candidate [:execution-summary :combined-selected]))
         (every? #(job-floor-matched? evaluation %) ids)
         (acquisition/complete-report? (:live-acquisition claim) binding))))

(defn- original-browser-effects-matched? [{:keys [assessment] :as evaluation}]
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
        browsed (current-job-reports assessment browser/job-id)]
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
         (job-floor-matched? evaluation browser/job-id)
         (inputs/matches-report? binding :browser browsed)
         (let [join (inputs/browser-join binding browsed (get-in row [:reports :framework-browser]))]
           (and (= :matched (:status join)) (= join (:browser-join combined)))))))

(defn- original-live-convergence-matched? [{:keys [assessment] :as evaluation}]
  ;; Packet 29 adds physical recovery and authorized acquisition to actual
  ;; browser adoption. Do not require those unrelated duties for packet 23.
  (and (original-browser-effects-matched? evaluation)
       (shared-report-match? evaluation #'original-live-acquisition-matched?)
       (shared-report-match? evaluation #'original-worker-recovery-matched?)
       (publication/complete-report?
        (:commit-publication (current-job-reports assessment :operational-job/claim-acquisition))
        (:binding assessment))))

(defn- original-browser-settlement-matched? [{:keys [assessment] :as evaluation}]
  (and (original-browser-effects-matched? evaluation)
       (floors/complete-report? :reviewed-browser-settlement-v1
        (:optimistic-settlement (current-job-reports assessment browser/job-id))
        (:binding assessment))))

(defn- original-browser-adapter-matched? [{:keys [assessment] :as evaluation}]
  (and (original-browser-effects-matched? evaluation)
       (floors/complete-report? :reviewed-pure-browser-adapter-v1
        (:pure-adapter (current-job-reports assessment browser/job-id))
        (:binding assessment))))

(defn- original-role-execution-matched? [{:keys [assessment] :as evaluation} report]
  (and (role/complete-report? (:role-execution report) (:binding assessment))
       (inputs/matches-report? (:binding assessment) :node (current-job-reports assessment portable/job-id))
       (original-browser-effects-matched? evaluation)))

(defn- original-submission-matched? [{:keys [assessment] :as evaluation}]
  ;; Source-relative retained envelopes, selected Reservation writers and
  ;; the current installed ingress/retirement controls are distinct evidence.
  (let [ids [:operational-job/claim-orders :operational-job/reservation-installed
             :operational-job/writer-isolation-lifecycle]
        orders (current-job-reports assessment :operational-job/claim-orders)
        lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle)]
    (and (every? #(job-floor-matched? evaluation %) ids)
         (every? (fn [order]
                   (publication/claim-history-matched? (:writer order) (:publication-history order)))
                 (map orders [:helper-1 :helper-2]))
         (floors/complete-report? :reviewed-immutable-submission-v1 (:immutable-submission lifecycle) (:binding assessment)))))

(defn- original-atomic-frame-matched? [{:keys [assessment] :as evaluation}]
  ;; The selected guarded images require the original installed writer
  ;; contracts and the physical multi-document executor, not just a plan.
  ;; Actual deployment writer exclusion remains a separate premise.
  (and (shared-report-match? evaluation #'original-submission-matched?)
       (shared-report-match? evaluation #'original-backend-commitment-matched?)
       (floors/complete-report? :reviewed-atomic-frame-v1
        (:atomic-frame (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-request-authority-matched? [{:keys [assessment] :as evaluation}]
  ;; Require original selected command dispatch and authorized reader
  ;; routes, together with the actual installed principal and context tests.
  ;; This does not authenticate an arbitrary deployment's principal issuer.
  (let [ids [:operational-job/claim-orders :operational-job/claim-acquisition
             :operational-job/reservation-installed]
        acquisition (current-job-reports assessment :operational-job/claim-acquisition)]
    (and (every? #(job-floor-matched? evaluation %) ids)
         (floors/complete-report? :reviewed-request-authority-v1 (:request-authority acquisition) (:binding assessment)))))

(defn- original-host-reports-matched? [evaluation]
  ;; Shared original installed lifecycle and Reservation report floor.
  (every? #(job-floor-matched? evaluation %)
          [:operational-job/writer-isolation-lifecycle :operational-job/reservation-installed]))

(defn- original-host-lifecycle-matched? [{:keys [assessment] :as evaluation}]
  (and (shared-report-match? evaluation #'original-host-reports-matched?)
       (floors/complete-report? :reviewed-host-lifecycle-v1
        (:host-lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-provider-profile-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        combined (get-in candidate [:execution-summary :combined-selected])
        lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle)
        node (current-job-reports assessment portable/job-id)
        browsed (current-job-reports assessment browser/job-id)]
    (and (shared-report-match? evaluation #'original-host-reports-matched?)
         (providers/complete-host-report? binding (:provider-profile lifecycle))
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (acquisition/aleph-gate-matched? binding profile combined)
         (providers/matches? binding :aleph
                             (get-in profile [:gates :claim-control/aleph-delivery :observation :facts :provider-profile]))
         (inputs/matches-report? binding :node node)
         (providers/compiler-matches? binding node)
         (original-browser-effects-matched? evaluation)
         (providers/compiler-matches? binding browsed)
         ;; The retained host report must also apply to the admitting JVM.
         ;; A matched managed run cannot establish a different installation.
         (try
           (= (get-in lifecycle [:provider-profile :origins])
              (providers/observe! binding :host))
           (catch clojure.lang.ExceptionInfo _ false)))))

(defn- original-installed-adoption-matched? [{:keys [assessment] :as evaluation}]
  ;; Installed ownership, physical route dispatch and original request
  ;; callbacks must agree on the selected run. No exhaustive route census.
  (and (shared-report-match? evaluation #'original-host-reports-matched?)
       (shared-report-match? evaluation #'original-request-authority-matched?)
       (floors/complete-report? :reviewed-installed-adoption-v1
        (:installed-adoption (current-job-reports assessment :operational-job/claim-acquisition))
        (:binding assessment))))

(defn- original-application-inventory-matched? [{:keys [assessment] :as evaluation} report]
  ;; The independently reviewed selected denominator must agree with the
  ;; current construction, installed adoption and protected ingress floor.
  ;; This does not discharge the eight separate source-enumeration duties.
  (and (original-inventory-matched? evaluation report)
       (shared-report-match? evaluation #'original-construction-matched?)
       (shared-report-match? evaluation #'original-installed-adoption-matched?)
       (app-inventory/complete-report?
        (:application-inventory (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-installed-acceptance-matched? [evaluation]
  ;; Both original applications must use the shared authoring boundary and
  ;; installed routes, retain originating publication, and exhibit the
  ;; positive and adverse browser histories with current artifacts and
  ;; recovery. These are bounded samples, not arbitrary application proof.
  (and (shared-report-match? evaluation #'original-construction-matched?)
       (shared-report-match? evaluation #'original-installed-adoption-matched?)
       (shared-report-match? evaluation #'original-publication-matched?)
       (original-live-convergence-matched? evaluation)))

(defn- original-release-build-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        combined (get-in candidate [:execution-summary :combined-selected])
        gates (:profile candidate)
        node (current-job-reports assessment portable/job-id)
        browsed (current-job-reports assessment browser/job-id)
        receipt (get-in binding [:artifact-binding :receipt])
        controls (set (keys (:controls (profile/describe!))))]
    (and (= :selected-checks-passed-only (:status combined) (:status gates))
         (= claim-jobs/required-job-ids (:required-claim-jobs combined) (:required-job-ids gates))
         (= jobs/required-job-ids (:required-supplement-jobs combined))
         (= controls (:required-claim-controls combined) (:required-gates gates) (set (keys (:gates gates))))
         (= claim-jobs/required-job-ids (set (keys (:job-gates gates))))
         (every? #(= :passed (:status %)) (concat (vals (:gates gates)) (vals (:job-gates gates))))
         (every? #(job-floor-matched? evaluation %) jobs/required-job-ids)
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
         (original-browser-effects-matched? evaluation)
         (providers/compiler-matches? binding browsed)
         (release-build/matches? binding (:release-build candidate) node browsed))))

(defn- original-operating-envelope-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        facts (get-in assessment [:candidate-evidence :profile :gates
                                  :claim-control/aleph-delivery :observation :facts])]
    (and (shared-report-match? evaluation #'original-live-acquisition-matched?)
         (shared-report-match? evaluation #'original-worker-recovery-matched?)
         (envelope/reference-matches? binding
          (:operating-envelope (current-job-reports assessment :operational-job/claim-acquisition)))
         (providers/matches? binding :aleph (:provider-profile facts))
         (envelope/aleph-matches? binding (:operating-envelope facts)))))

(defn- original-release-lifecycle-matched? [{:keys [assessment] :as evaluation}]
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
    (and (shared-report-match? evaluation #'original-host-lifecycle-matched?)
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (some? receipt)
         (apply = facts)
         (= receipt (:receipt (first facts)))
         (every? #(and (= :passed (:status %)) (= :observed-match (:control-status %))
                       (= binding (get-in % [:observation :binding]))) gates)
         (floors/complete-report? :reviewed-release-lifecycle-v1
          (:release-lifecycle (current-job-reports assessment :operational-job/writer-isolation-lifecycle)) binding))))

(defn- original-generation-matched? [{:keys [assessment] :as evaluation}]
  (and (original-browser-effects-matched? evaluation)
       (let [browsed (current-job-reports assessment browser/job-id)]
         (generation/matches? (:binding assessment) browsed (:generation-compatibility browsed)))))

(defn- original-release-completion-matched? [{:keys [assessment] :as evaluation}]
  ;; The paired generations include the actual retained asset and client
  ;; controls; the submission report includes physical held-response
  ;; retirement. The completion regression uses a separate fixture owner.
  ;; Actual completion of this candidate remains a later decision.
  (and (shared-report-match? evaluation #'original-release-lifecycle-matched?)
       (original-generation-matched? evaluation)
       (shared-report-match? evaluation #'original-submission-matched?)
       (floors/complete-report? :reviewed-release-completion-v1
        (:release-completion (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
        (:binding assessment))))

(defn- original-constructor-source-matched? [{:keys [assessment] :as evaluation} report]
  (and (constructor-source/original-duty? (:requirements assessment))
       (original-application-inventory-matched? evaluation report)
       (shared-report-match? evaluation #'original-atomic-frame-matched?)
       (constructor-source/complete-report?
        (:binding assessment)
        (:constructor-source (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))))

(defn- original-role-source-matched? [{:keys [assessment] :as evaluation} report]
  (and (role-source/original-duty? (:requirements assessment))
       (role-source/matches? (:binding assessment)
                             (:role-source (current-job-reports assessment :operational-job/claim-orders)))
       (shared-report-match? evaluation #'original-choreo-matched?)
       (original-role-execution-matched? evaluation report)
       (original-browser-adapter-matched? evaluation)
       (original-command-recovery-matched? evaluation)
       (shared-report-match? evaluation #'original-request-authority-matched?)
       (shared-report-match? evaluation #'original-live-acquisition-matched?)))

(defn- original-rendered-source-matched? [{:keys [assessment] :as evaluation}]
  (let [binding (:binding assessment)
        candidate (:candidate-evidence assessment)
        profile (:profile candidate)
        facts (get-in profile [:gates :claim-control/current-installation :observation :facts])]
    (and (rendered-source/original-duty? (:requirements assessment))
         (rendered-source/matches? binding (:rendered-source
                                          (current-job-reports assessment :operational-job/claim-acquisition)))
         (= profile (get-in candidate [:collected-attempt :gate-report]))
         (startup/matches? binding facts)
         (shared-report-match? evaluation #'original-construction-matched?)
         (shared-report-match? evaluation #'original-installed-adoption-matched?)
         (shared-report-match? evaluation #'original-live-acquisition-matched?)
         (original-browser-effects-matched? evaluation)
         (original-command-recovery-matched? evaluation))))

(defn- original-claim-deployment-matched? [{:keys [assessment] :as evaluation}]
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
         (shared-report-match? evaluation #'original-construction-matched?)
         (shared-report-match? evaluation #'original-installed-adoption-matched?)
         (shared-report-match? evaluation #'original-host-lifecycle-matched?))))

(defn- original-claim-writers-matched? [{:keys [assessment] :as evaluation}]
  (and (claim-writers/original-duty? (:requirements assessment))
       (claim-writers/matches? (:binding assessment)
                              (:claim-writers (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (claim-writers/orders-match? (current-job-reports assessment :operational-job/claim-orders))
       (original-claim-deployment-matched? evaluation)
       (shared-report-match? evaluation #'original-atomic-frame-matched?)
       (shared-report-match? evaluation #'original-worker-recovery-matched?)
       (shared-report-match? evaluation #'original-publication-matched?)))

(defn- original-reservation-deployment-matched? [{:keys [assessment] :as evaluation}]
  (and (reservation-deployment/original-duty? (:requirements assessment))
       (reservation-deployment/matches?
        (:binding assessment)
        (:reservation-deployment (current-job-reports assessment :operational-job/claim-acquisition)))
       (shared-report-match? evaluation #'original-construction-matched?)
       (shared-report-match? evaluation #'original-installed-adoption-matched?)
       (shared-report-match? evaluation #'original-live-acquisition-matched?)
       (shared-report-match? evaluation #'original-host-lifecycle-matched?)))

(defn- original-reservation-writers-matched? [{:keys [assessment] :as evaluation}]
  (and (reservation-writers/original-duty? (:requirements assessment))
       (reservation-writers/matches?
        (:binding assessment)
        (:reservation-writers (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (reservation-writers/retained-matches?
        (current-job-reports assessment :operational-job/reservation-installed))
       (shared-report-match? evaluation #'original-reservation-deployment-matched?)
       (shared-report-match? evaluation #'original-submission-matched?)
       (shared-report-match? evaluation #'original-atomic-frame-matched?)))

(defn- original-reservation-initializer-matched? [{:keys [assessment] :as evaluation}]
  (and (reservation-initializer/original-duty? (:requirements assessment))
       (reservation-initializer/matches?
        (:binding assessment)
        (:reservation-initializer (current-job-reports assessment :operational-job/writer-isolation-lifecycle)))
       (reservation-initializer/retained-matches?
        (current-job-reports assessment :operational-job/reservation-installed))
       (shared-report-match? evaluation #'original-reservation-writers-matched?)))

(defn- qualify-operational!
  ([assessment] (qualify-operational! assessment (qualification-evaluation assessment)))
  ([assessment evaluation]
   (when-not (identical? assessment (:assessment evaluation))
     (refuse! :qualification-assessment-mismatch))
  ;; The independently qualified managed observer is a trusted premise,
  ;; not a proof of the runtime or of unrelated original duties.
  (let [decision (if-let [retry (:expected-retry evaluation)]
                   (custody/qualify! assessment retry)
                   (custody/qualify! assessment))
        custody? (= :independently-qualified (:workspace-custody decision))
        report (when custody? (current-portable-report assessment))
        required (get-in assessment [:requirements :required-evidence])
        managed-execution (:managed-execution evaluation)]
    (cond-> {:scope operational-scope :assessment assessment
             :workspace-custody (:workspace-custody decision)
             :qualified-duties (cond-> #{}
                                 (and report (contains? required [:packet 5]))
                                 (conj [:packet 5])
                                 (and report (contains? required [:packet 3])
                                      (readers/complete-report? (:reader-regressions report)))
                                 (conj [:packet 3])
                                 (and report (contains? required [:packet 1])
                                      (original-inventory-matched? evaluation report))
                                 (conj [:packet 1])
                                 (and custody? (contains? required [:packet 11])
                                      (shared-report-match? evaluation #'original-construction-matched?))
                                 (conj [:packet 11])
                                 (and custody? (contains? required [:packet 19])
                                      (shared-report-match? evaluation #'original-choreo-matched?))
                                 (conj [:packet 19])
                                 (and custody? (contains? required [:packet 12])
                                      (original-command-recovery-matched? evaluation))
                                 (conj [:packet 12])
                                 (and custody? (contains? required [:packet 17])
                                      (shared-report-match? evaluation #'original-backend-commitment-matched?))
                                 (conj [:packet 17])
                                 (and custody? (contains? required [:packet 27])
                                      (shared-report-match? evaluation #'original-worker-recovery-matched?))
                                 (conj [:packet 27])
                                 (and custody? (contains? required [:packet 26])
                                      (shared-report-match? evaluation #'original-publication-matched?))
                                 (conj [:packet 26])
                                 (and custody? (contains? required [:packet 28])
                                      (shared-report-match? evaluation #'original-live-acquisition-matched?))
                                 (conj [:packet 28])
                                 (and custody? (contains? required [:packet 29])
                                      (original-live-convergence-matched? evaluation))
                                 (conj [:packet 29])
                                 (and custody? (contains? required [:packet 23])
                                      (original-browser-effects-matched? evaluation))
                                 (conj [:packet 23])
                                 (and custody? (contains? required [:packet 24])
                                      (original-browser-settlement-matched? evaluation))
                                 (conj [:packet 24])
                                 (and custody? (contains? required [:packet 22])
                                      (original-browser-adapter-matched? evaluation))
                                 (conj [:packet 22])
                                 (and report (contains? required [:packet 21])
                                      (original-role-execution-matched? evaluation report))
                                 (conj [:packet 21])
                                 (and custody? (contains? required [:packet 14])
                                      (shared-report-match? evaluation #'original-submission-matched?))
                                 (conj [:packet 14])
                                 (and custody? (contains? required [:packet 15])
                                      (shared-report-match? evaluation #'original-atomic-frame-matched?))
                                 (conj [:packet 15])
                                 (and custody? (contains? required [:packet 10])
                                      (shared-report-match? evaluation #'original-request-authority-matched?))
                                 (conj [:packet 10])
                                 (and custody? (contains? required [:packet 9])
                                      (shared-report-match? evaluation #'original-host-lifecycle-matched?))
                                 (conj [:packet 9])
                                 (and custody? (contains? required [:packet 8])
                                      (original-provider-profile-matched? evaluation))
                                 (conj [:packet 8])
                                 (and custody? (contains? required [:packet 31])
                                      (shared-report-match? evaluation #'original-installed-adoption-matched?))
                                 (conj [:packet 31])
                                 (and report (contains? required [:packet 30])
                                      (original-application-inventory-matched? evaluation report))
                                 (conj [:packet 30])
                                 (and custody? (contains? required [:packet 34])
                                      (original-installed-acceptance-matched? evaluation))
                                 (conj [:packet 34])
                                 (and custody? (contains? required [:packet 62])
                                      (original-release-build-matched? evaluation))
                                 (conj [:packet 62])
                                 (and custody? (contains? required [:packet 59])
                                      @managed-execution)
                                 (conj [:packet 59])
                                 (and custody? (contains? required [:packet 61])
                                      (= :matched (:managed-retry decision)) @managed-execution)
                                 (conj [:packet 61])
                                 (and custody? (contains? required [:packet 60])
                                      (original-operating-envelope-matched? evaluation))
                                 (conj [:packet 60])
                                 (and custody? (contains? required [:packet 35])
                                      @managed-execution
                                      (evidence/original-candidate-floor-matched? assessment)
                                      (floors/complete-report? :reviewed-release-decisions-v1
                                       (:release-decisions (current-job-reports assessment :operational-job/writer-isolation-lifecycle))
                                       (:binding assessment)))
                                 (conj [:packet 35])
                                 (and custody? (contains? required [:packet 36])
                                      @managed-execution
                                      (original-release-build-matched? evaluation)
                                      (applicability/matches?
                                       (:binding assessment) (:candidate-evidence assessment)
                                       (:release-applicability (current-job-reports assessment :operational-job/writer-isolation-lifecycle))))
                                 (conj [:packet 36])
                                 (and custody? (contains? required [:packet 37])
                                      @managed-execution
                                      (shared-report-match? evaluation #'original-release-lifecycle-matched?))
                                 (conj [:packet 37])
                                 (and custody? (contains? required [:packet 38]) @managed-execution
                                      (original-generation-matched? evaluation))
                                 (conj [:packet 38])
                                 (and custody? (contains? required [:packet 39]) @managed-execution
                                      (original-release-completion-matched? evaluation))
                                 (conj [:packet 39])
                                 (and report (contains? required [:source-duty constructor-source/duty])
                                      @managed-execution
                                      (original-constructor-source-matched? evaluation report))
                                 (conj [:source-duty constructor-source/duty])
                                 (and report (contains? required [:source-duty role-source/duty])
                                      @managed-execution
                                      (original-role-source-matched? evaluation report))
                                 (conj [:source-duty role-source/duty])
                                 (and custody? (contains? required [:source-duty rendered-source/duty])
                                      @managed-execution
                                      (original-rendered-source-matched? evaluation))
                                 (conj [:source-duty rendered-source/duty])
                                 (and custody? (contains? required [:source-duty claim-deployment/duty])
                                      @managed-execution
                                      (original-claim-deployment-matched? evaluation))
                                 (conj [:source-duty claim-deployment/duty])
                                 (and custody? (contains? required [:source-duty claim-writers/duty])
                                      @managed-execution
                                      (original-claim-writers-matched? evaluation))
                                 (conj [:source-duty claim-writers/duty])
                                 (and custody? (contains? required [:source-duty reservation-deployment/duty])
                                      @managed-execution
                                      (shared-report-match? evaluation #'original-reservation-deployment-matched?))
                                 (conj [:source-duty reservation-deployment/duty])
                                 (and custody? (contains? required [:source-duty reservation-writers/duty])
                                      @managed-execution
                                      (shared-report-match? evaluation #'original-reservation-writers-matched?))
                                 (conj [:source-duty reservation-writers/duty])
                                 (and custody? (contains? required [:source-duty reservation-initializer/duty])
                                      @managed-execution
                                      (original-reservation-initializer-matched? evaluation))
                                 (conj [:source-duty reservation-initializer/duty]))}
      (:custody-refusal decision) (assoc :custody-refusal (:custody-refusal decision))))))

(defn- writer-checks [{:keys [assessment managed-execution] :as evaluation} options]
  ;; Return a reason for every failed check. Only the issuer below may
  ;; count matches as prepared, after independent custody qualification.
  (let [required (get-in assessment [:requirements :required-evidence])
        original? #(and (contains? required %1) (%2 assessment))
        owner? (original? database-owner/duty database-owner/original-duty?)
        host (delay (shared-report-match? evaluation #'original-host-lifecycle-matched?))
        owner-blocker (cond (not owner?) :owner-requirement
                            (not @managed-execution) :managed-execution
                            (not (original-claim-deployment-matched? evaluation)) :claim-deployment
                            (not (database-owner/prepared? options)) :database-owner)
        checks
        {database-owner/duty (or owner-blocker :matched)
         in-process-writer/duty
         (cond
           (not (original? in-process-writer/duty in-process-writer/original-duty?)) :writer-requirement
           (not owner?) :owner-requirement
           (not @managed-execution) :managed-execution
           (not (original-claim-writers-matched? evaluation)) :claim-writers
           owner-blocker owner-blocker
           (not (database-owner/prepared? options)) :database-owner
           :else (if (in-process-writer/prepared?) :matched :in-process-writer))
         external-writer/duty
         (or owner-blocker
             (cond
               (not (original? external-writer/duty external-writer/original-duty?)) :writer-requirement
               (not @host) :host-lifecycle
               :else (if (external-writer/prepared? options) :matched :external-writer)))
         database-owner/storage-duty
         (or owner-blocker
             (cond
               (not (original? database-owner/storage-duty database-owner/storage-original-duty?)) :writer-requirement
               (not @host) :host-lifecycle
               :else (if (database-owner/storage-prepared? options) :matched :storage-and-log)))}]
    (assoc checks lifecycle-duty
           (cond
             (not (every? #(= :matched (checks %)) lifecycle-dependencies))
             :writer-dependencies
             (not (and (contains? required lifecycle-duty)
                       (= lifecycle-requirement (get-in assessment [:requirements :writer-premises lifecycle-premise]))))
             :lifecycle-requirement
             :else (if (shared-report-match? evaluation #'original-release-lifecycle-matched?)
                     :matched :release-lifecycle)))))

(defn writer-submission
  "Locate matched readiness checks for custody review. No live observation,
   custody decision or admission. Never accept this result as a verdict."
  [assessment options]
  (let [checks (writer-checks (qualification-evaluation assessment) options)
        references {database-owner/duty "gesso.assurance.operational-database-owner/prepared?"
                    in-process-writer/duty "gesso.assurance.operational-in-process-writer/prepared?"
                    external-writer/duty "gesso.assurance.operational-external-writer/prepared?"
                    database-owner/storage-duty "gesso.assurance.operational-database-owner/storage-prepared?"
                    lifecycle-duty "gesso.assurance.example.claim-release-admission/original-release-lifecycle-matched?"}]
    (reduce (fn [out duty]
              (if (= :matched (checks duty))
                (assoc-in out [:submitted duty] (references duty))
                (assoc-in out [:unresolved duty] (get checks duty :unknown-writer-premise))))
            {:submitted {} :unresolved {}}
            (filter #(= :writer-premise (first %)) (get-in assessment [:requirements :required-evidence])))))

(defn- qualify-operational-candidate! [assessment options & [retry]]
  (let [evaluation (assoc (qualification-evaluation assessment) :expected-retry retry)
        qualified (qualify-operational! assessment evaluation)]
    (assoc qualified :prepared-writer-premises
           (if (= :independently-qualified (:workspace-custody qualified))
             (into #{} (keep (fn [[duty reason]] (when (= :matched reason) duty)))
                   (writer-checks evaluation options))
             #{}))))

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
   The retry arity pins the selected predecessor through handle consumption."
  ([root bound attempt options submitted]
   (admit-operational! root bound attempt options submitted nil))
  ([root bound attempt options submitted retry]
   (issue! operational-scope
           #(evidence/assess-operational-admission! root bound attempt options submitted)
           #(qualify-operational-candidate! % options retry) options)))

(defn install-admitted!
  "Consume an exact, current Operational admission once. Acquisition uses
   the captured options, not caller replacements, and remains private.
   This entry neither activates the owner nor declares Operational completion."
  [handle]
  (consume! operational-scope handle))
