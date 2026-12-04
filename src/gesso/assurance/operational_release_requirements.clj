(ns gesso.assurance.operational-release-requirements
  "Original Operational release floor and submitted-evidence precheck.
   This is not an issuer: an evidence reference is not a verified observation."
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
        reviewed (review/require-original! (profile/describe!) (jobs/jobs)
                                           original (supplemental/describe!))
        sources (source/describe!)
        packets (into {}
                      (for [[capability [ids boundary owner]] review/capabilities
                            id ids]
                        [id {:capability capability :boundary boundary :source owner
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

(defn assess-submission!
  "Compare independent qualification references to the original floor.
   No supplied reference is treated as an observed pass. In particular,
   completeness of the reference inventory cannot grant installation rights."
  [candidate submitted]
  (when-not (and (map? submitted)
                 (every? #(and (string? %) (not (str/blank? %))) (vals submitted)))
    (throw (ex-info "Expected independent qualification evidence references."
                    {:error/type ::invalid-submission :reason :invalid-evidence-references})))
  (let [floor (describe!)
        required (:required-evidence floor)
        offered (set (keys submitted))
        missing (set/difference required offered)
        unexpected (set/difference offered required)
        unverified (set/intersection required offered)]
    {:requirements floor :binding (:binding candidate)
     :selected-candidate-status (:status candidate)
     :missing missing :unexpected unexpected :unverified unverified
     :blockers (cond-> {:qualification :independent-evidence-not-verified}
                 (seq missing) (assoc :missing-original-duties missing)
                 (seq unexpected) (assoc :unexpected-evidence unexpected))
     :status :blocked :candidate-admission :not-issued
     :release-authority :none :certificate :not-issued}))
