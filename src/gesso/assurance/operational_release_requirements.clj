(ns gesso.assurance.operational-release-requirements
  "Original Operational release floor and submitted-evidence precheck.
   This is not an issuer: matching a collected observation is not qualification."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.operational-acceptance-jobs :as supplemental]
            [gesso.assurance.operational-inventory :as operational]
            [gesso.assurance.operational-review :as review]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.writer-isolation-requirements :as writer]))

;; Reviewed selected consumers, independently of submitted evidence and the
;; job inventory. These locators describe enforcement sites, not proof that
;; every supported use of a duty reaches them or that the duty is discharged.
(def ^:private source-duty-consumers
  {:supported-public-constructors
   ['gesso.live.application-authoring/require-source-application!
    'gesso.assurance.example.original-rule-requirements/require-original-rules!
    'gesso.assurance.example.physical-single-node-proving/checked-guard-plan!]
   :role-knowledge
   ['gesso.assurance.example.claim-choreo/require-construction!
    'gesso.assurance.example.reservation-assembly/require-command!
    'gesso.choreo.machine/resume
    'gesso.live.browser.adapter/step]
   :rendered-surfaces
   ['gesso.assurance.example.claim-boot/require-page-surface!
    'gesso.assurance.example.claim-boot/require-fragment-surface!
    'gesso.assurance.example.reservation-view/page-response
    'gesso.live.outbox.managed-html/admit-content!
    'gesso.live.application-preflight/checked-rendered-response!]
   :claim-deployment
   ['gesso.assurance.example.claim-boot/start-owned!
    'gesso.assurance.example.claim-boot/require-initialization-root!
    'gesso.assurance.operational-installation-inventory/require-effect-bindings!]
   :claim-writers
   ['gesso.live.outbox.writer-policy/build-policy!
    'gesso.live.outbox.writer-policy/managed-worker-maintenance-admission
    'gesso.live.outbox.worker-capture/qualify-installed-worker!]
   :reservation-deployment
   ['gesso.assurance.example.reservation-assembly/require-deployment-callbacks!
    'gesso.assurance.example.reservation-assembly/require-reader-requirements!
    'gesso.assurance.example.reservation-view/page-response
    'gesso.assurance.operational-installation-inventory/require-reservation-deployment!]
   :reservation-writers
   ['gesso.assurance.example.physical-single-node-proving/execute-slot!
    'gesso.assurance.example.physical-single-node-proving/selected-submission-policy!
    'gesso.live.outbox.maintenance-policy/admit]
   :reservation-initializer
   ['gesso.assurance.example.physical-single-node-proving/initialize-slot!
    'gesso.assurance.example.physical-single-node-proving/require-retained-bootstrap!]})

(defn- require-duty-consumers! [duties]
  (let [required (set (keys duties))
        reviewed (set (keys source-duty-consumers))]
    (when-not (and (= required reviewed) (every? seq (vals source-duty-consumers)))
      (throw (ex-info "Original source duty consumer review is incomplete."
                      {:error/type ::incomplete-source-duty-review
                       :missing (set/difference required reviewed)
                       :unexpected (set/difference reviewed required)})))
    source-duty-consumers))

(defn describe!
  "Retain original packet numbers, source duties and selected phase gates.
   Candidate qualification evidence is distinct from future observations of
   this candidate's installation, activation and completion."
  []
  (let [original (operational/describe!)
        supplement (supplemental/describe!)
        reviewed (review/require-original! (profile/describe!) (jobs/jobs)
                                           original supplement)
        sources (source/describe!)
        packets (into {}
                      (for [[capability [ids boundary owner]] review/capabilities
                            id ids]
                        [id {:capability capability :boundary boundary :source owner
                             :selected-observation-jobs (get-in reviewed [:required-capability-jobs capability])
                             :original (get-in original [:capabilities capability])}]))
        duties (:unresolved-source-duties sources)
        writer-premises (into {} (map (fn [[id proposition dependencies]]
                                         [id {:proposition [proposition] :dependencies dependencies
                                              :required-subject :exact-installed-deployment
                                              :required-interval :one-owned-generation-from-acquisition-through-close}]))
                              (writer/specifications))]
    {:profile-id (:profile-id original)
     :operational-inventory-fingerprint (:fingerprint original)
     :source-inventory-fingerprint (:fingerprint sources)
     :packets packets :source-duties duties
     :source-duty-consumers (require-duty-consumers! duties)
     :writer-premises writer-premises
     :required-evidence (into (set (map #(vector :packet %) (keys packets)))
                              (concat (map #(vector :source-duty %) (keys duties))
                                      (map #(vector :writer-premise %) (keys writer-premises))))
     :required-strict-jobs (:required-strict-jobs reviewed)
     :required-supplement-jobs (:required-supplement-jobs reviewed)
     :required-controls (:required-controls reviewed)
     :selected-phase-gates review/release-gates
     :scope :original-reviewed-floor-not-exhaustive}))

(defn- observation-disposition
  [floor candidate origin markers requirement submitted]
  (if (string? submitted)
    :reference-only
    (let [{:keys [observation] :as row} submitted
          job (:job-id observation)
          [kind id] requirement
          ;; The original Reservation lifecycle explicitly observes its
          ;; bootstrap writer and retained versions. This is relevant source
          ;; evidence, not complete initializer coverage or deployment custody.
          initializer? (and (= [:source-duty :reservation-initializer] requirement)
                            (= :operational-job/reservation-installed job))
          relevant (get-in floor [:packets id :selected-observation-jobs])
          combined (get-in candidate [:execution-summary :combined-selected])]
      (cond
        (not= origin (:origin row)) :wrong-origin
        (not= (:binding candidate) (:binding observation)) :wrong-candidate-binding
        ;; Even the exact collected writer fixture belongs to a historical
        ;; owner, not the deployment whose admission is being decided.
        (and (= :writer-premise kind) (= :operational-job/writer-isolation-lifecycle job))
        (if (and (= [observation] (get markers (str (namespace job) "-" (name job))))
                 (contains? (:required-supplement-jobs combined) job)
                 (not (contains? (:supplement-job-blockers combined) job)))
          :historical-writer-fixture-not-deployment-evidence
          :unmatched-job)
        (not (or initializer? (and (= :packet kind) (contains? relevant job)))) :unrelated-job
        (not= [observation] (get markers (str (namespace job) "-" (name job)))) :not-current-observation
        (or (not (contains? (:required-supplement-jobs combined) job))
            (contains? (:supplement-job-blockers combined) job)
            ;; Reuse the owning lifecycle contract, not just its job label
            ;; or a summary that says the job matched.
            (and initializer?
                 (not (supplemental/report-matches?
                       (get-in (supplemental/describe!) [:jobs job :reports])
                       (:reports observation))))) :unmatched-job
        :else :current-selected-observation))))

(defn- submission-row? [row]
  (or (and (string? row) (not (str/blank? row)))
      (and (map? row) (= #{:origin :observation} (set (keys row)))
           (string? (:origin row)) (not (str/blank? (:origin row)))
           (map? (:observation row)) (qualified-keyword? (get-in row [:observation :job-id])))))

(defn assess-submission!
  "Compare references or selected observations to the original floor.
   Origin and markers must come from the rechecked candidate/collected attempt.
   A matched observation establishes selected relevance only, not independent
   qualification; stored observations and their origin remain trusted premises."
  [candidate origin markers submitted]
  (when-not (and (map? submitted) (every? submission-row? (vals submitted)))
    (throw (ex-info "Expected qualification references or selected observation records."
                    {:error/type ::invalid-submission :reason :invalid-evidence-references})))
  (let [floor (describe!)
        required (:required-evidence floor)
        offered (set (keys submitted))
        missing (set/difference required offered)
        unexpected (set/difference offered required)
        unverified (set/intersection required offered)
        dispositions (into {} (map (fn [id]
                                     [id (observation-disposition floor candidate origin markers id (submitted id))]))
                           unverified)
        mismatched (into {} (remove (fn [[_ status]]
                                      (#{:reference-only :current-selected-observation} status)))
                         dispositions)
        duty-dispositions (into {}
                                (for [[id original] (:source-duties floor)]
                                  [id {:requirement original
                                       :selected-consumers (get-in floor [:source-duty-consumers id])
                                       :submission (get dispositions [:source-duty id] :missing)
                                       :qualification :open}]))
        writer-dispositions (into {}
                                  (for [[id original] (:writer-premises floor)]
                                    [id {:requirement original
                                         :submission (get dispositions [:writer-premise id] :missing)
                                         :live-scope-match :not-performed
                                         :premise-acceptance :not-performed
                                         :qualification :open}]))]
    {:requirements floor :binding (:binding candidate) :origin origin
     ;; Preserve the exact unverified inputs for the independent qualifier.
     ;; Equal dispositions do not imply equal evidence subjects. The issuer's
     ;; assessment equality checks must also detect a substituted reference.
     :submitted-evidence submitted
     ;; The qualifier needs the underlying job/control evidence, including
     ;; records not individually referenced by a submitted requirement.
     :candidate-evidence candidate
     ;; The candidate owner re-collects managed attempts before returning.
     ;; Preserve that distinction without authenticating the stored records
     ;; or treating an unobserved workspace as independently qualified.
     :collection-evidence {:status (if (get-in candidate [:supervisor :managed-source])
                                     :managed-recollected :unmanaged-diagnostic)
                           :managed-source (get-in candidate [:supervisor :managed-source])
                           :boundary (:collection-boundary candidate)
                           :qualification :not-performed}
     :retained-workspaces (:retained-workspaces candidate)
     :worker-records (:worker-records candidate)
     :candidate-report (:candidate candidate)
     :observation-dispositions dispositions
     :source-duty-dispositions duty-dispositions
     :writer-premise-dispositions writer-dispositions
     :reusable-source-evidence {:scope :original-source-description-only
                                :comparison (:source-inventory-evidence candidate)
                                :qualification :not-performed}
     :selected-candidate-status (:status candidate)
     :candidate-blockers (:blockers candidate)
     :missing missing :unexpected unexpected :unverified unverified
     :blockers (cond-> {:qualification :independent-evidence-not-verified}
                 (seq missing) (assoc :missing-original-duties missing)
                 (seq unexpected) (assoc :unexpected-evidence unexpected)
                 (seq mismatched) (assoc :evidence-subject-mismatches mismatched))
     :status :blocked :candidate-admission :not-issued
     :release-authority :none :certificate :not-issued}))
