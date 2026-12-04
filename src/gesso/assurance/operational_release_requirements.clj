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
            [gesso.assurance.operational-source-inventory :as source]))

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
                             :selected-observation-jobs (get-in supplement [:capability-inventory capability :jobs])
                             :original (get-in original [:capabilities capability])}]))
        duties (:unresolved-source-duties sources)]
    {:profile-id (:profile-id original)
     :operational-inventory-fingerprint (:fingerprint original)
     :source-inventory-fingerprint (:fingerprint sources)
     :packets packets :source-duties duties
     :required-evidence (into (set (map #(vector :packet %) (keys packets)))
                              (map #(vector :source-duty %) (keys duties)))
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
          relevant (get-in floor [:packets id :selected-observation-jobs])
          combined (get-in candidate [:execution-summary :combined-selected])]
      (cond
        (not= origin (:origin row)) :wrong-origin
        (not= (:binding candidate) (:binding observation)) :wrong-candidate-binding
        (not (and (= :packet kind) (contains? relevant job))) :unrelated-job
        (not= [observation] (get markers (str (namespace job) "-" (name job)))) :not-current-observation
        (or (not (contains? (:required-supplement-jobs combined) job))
            (contains? (:supplement-job-blockers combined) job)) :unmatched-job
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
                         dispositions)]
    {:requirements floor :binding (:binding candidate) :origin origin
     :candidate-report (:candidate candidate)
     :observation-dispositions dispositions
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
