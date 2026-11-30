(ns gesso.assurance.example.claim-profile-report
  "Machine-readable selected-control gate accounting, not a four-phase release
   decision. All observations remain relative to the bound historical run."
  (:require [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.release.decision :as release]))

(def ^:private observation-premises
  #{:claim-premise/trusted-selected-test-code
    :claim-premise/trusted-shard-collection
    :claim-premise/trusted-wrapper-runtime})

(defn- gate-status [{:keys [status contract-implemented? job-executions]} original-jobs]
  (case status
    :observed-match :passed
    :contradicted :failed
    :uncovered (if (seq original-jobs) :skipped :missing)
    :observer-unavailable :unavailable
    (:unobserved :execution-unqualified)
    (cond
      (some #(= :failed (:receipt-status %)) (vals job-executions)) :failed
      (not contract-implemented?) :unsupported
      (every? #(= :missing-receipt (:correlation %)) (vals job-executions)) :missing
      :else :incomplete)))

(defn report!
  "Re-evaluate the control observations against the original selection and
   correlated execution. The caller is the trusted run collector, not an
   arbitrary report supplier. A :passed row means only the named observed
   control matched in that run; no forbidden-effect, universal, installation
   or activation judgment follows. Premises are explicitly adopted for
   interpreting observations, never discharged or supplied by job markers."
  [run correlation observations]
  (selection/require-current! (:plan run))
  (let [evaluation (controls/evaluate! run correlation observations)
        original-jobs (jobs/jobs)
        rows (into (sorted-map)
                   (map (fn [[id row]]
                          (let [routes (into #{} (comp (filter #(contains? (:controls %) id)) (map :id)) original-jobs)
                                status (gate-status row routes)
                                observed? (some? (:observation row))
                                matched? (= :observed-match (:status row))]
                            (when-not (release/gate-statuses status)
                              (throw (ex-info "Unknown selected gate status" {:gate id :status status})))
                            [id {:status status :control-status (:status row)
                                 :declaration (:declaration row)
                                 :original-jobs routes :selected-jobs (:mapped-jobs row)
                                 :job-executions (:job-executions row)
                                 :contract-implemented? (:contract-implemented? row)
                                 :observation (:observation row)
                                 :evidence-class (if matched? :tested :unknown)
                                 :accepted-premises (if observed? observation-premises #{})}])))
                   (:controls evaluation))
        blockers (into (sorted-map) (keep (fn [[id row]] (when-not (= :passed (:status row)) [id (:status row)]))) rows)
        premises (into #{} (mapcat :accepted-premises) (vals rows))]
    {:format :gesso.assurance/selected-profile-gates :version 1
     :binding (:binding run) :scope :selected-claim-control-observations
     :required-gates (set (keys (:controls evaluation)))
     :requirements (get-in run [:plan :selection :requirements])
     :gates rows :counts (frequencies (map :status (vals rows)))
     :blockers blockers :status (if (seq blockers) :blocked :selected-checks-passed-only)
     :accepted-premises premises :conditional? (boolean (seq premises))
     :qualification :not-performed :release-authority :none
     :runtime-effect-permission :none :certificate :not-issued}))
