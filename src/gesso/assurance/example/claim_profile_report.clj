(ns gesso.assurance.example.claim-profile-report
  "Machine-readable selected-control gate accounting, not a four-phase release
   decision. All observations remain relative to the bound historical run."
  (:require [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as original]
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

(def ^:private blocker-priority
  {:failed 0 :unavailable 1 :missing 2 :unsupported 3 :incomplete 4 :skipped 5})

(defn- blocker-detail [source requirements id row]
  (let [{:keys [status control-status declaration observation]} row
        requirement (:requirement declaration)
        source-keys (get-in requirements [requirement :source-keys])
        original-control (:claim/browser-control source)
        target-control? (= :claim-control/wrong-target id)
        boundary (:expected-boundary declaration)
        observed-boundary (:boundary observation)
        refusal (when (= :refused (:outcome observation)) observed-boundary)
        repair (case status
                 :failed (if (= :contradicted control-status)
                           "Inspect the observed facts and correct the behavior at the required boundary; rerun the control."
                           "Inspect the failed job and rerun it after repair.")
                 :missing (if (empty? (:original-jobs row))
                            "Implement and map an observer for this original Claim control."
                            "Collect a terminal receipt from the selected job.")
                 :skipped "Select the existing mapped job and run it."
                 :unsupported "Instrument the mapped job with the required observation contract."
                 :unavailable "Restore the required observer and run the selected job."
                 :incomplete "Collect a matching observation from a successfully correlated job.")]
    (cond-> {:control id :requirement requirement :status status
             :operation (:claim/operation source)
             :source-keys source-keys
             :expected-boundary boundary :observed-boundary observed-boundary
             :refusing-boundary refusal :observed-facts (:facts observation)
             :selected-jobs (:selected-jobs row) :repair repair
             :message (str "Claim: " (name requirement) " / " (name id)
                           " is " (name status) ". " repair)}
      (= :claim-control/missing-operation id)
      (merge (let [facts (:facts observation)
                   returned? (and (= :contradicted control-status)
                                  (= :accepted (:outcome observation))
                                  (contains? facts :refused) (nil? (:refused facts)))
                   detail {:declaration-location
                           {:file "src/gesso/assurance/example/claim_requirements.clj"
                            :var 'gesso.assurance.example.claim-requirements/surface-declaration
                            :path [:operation]}
                           :enforcement-location
                           {:file "src/gesso/assurance/example/claim_boot.clj"
                            :var 'gesso.assurance.example.claim-boot/require-original-assembly!}
                           :expected-effect {:outcome :refused :executor-calls 0}
                           :observed-effect (when observation
                                              {:outcome (:outcome observation)
                                               :refusal (:refused facts)
                                               :executor-calls (:executor-calls facts)})}]
               (cond-> detail
                 returned?
                 (assoc :message "Claim must not start when the request-claiming operation is absent. The missing-operation control returned instead of refusing application construction."
                        :repair "Restore the original construction coverage check in require-original-assembly! before activation; do not remove Claim from the requirement inventory. Rerun the requirements job."))))
      target-control?
      (assoc :declared-target (:target-id original-control)
             :observed-target (get-in observation [:facts :reader :wrong-target :observed-target])
             :source-path [:control :target-id]
             :message (str "Claim must update " (pr-str (:target-id original-control))
                           ". " (if observation "Inspect the observed target. "
                                    "No Claim-specific wrong-target observation was collected. ")
                           repair)))))

(defn- job-gate [binding observers selected-ids correlation {:keys [id lane controls supporting-controls]}]
  (let [execution (get-in correlation [:jobs (str (namespace id) "-" (name id))])
        receipt (:receipt execution)
        selected? (contains? selected-ids id)
        status (cond
                 (not selected?) :skipped
                 (= :unavailable (get-in observers [lane :status])) :unavailable
                 (= :failed (:status receipt)) :failed
                 (nil? receipt) :missing
                 (and (= :correlated-exit (:status execution))
                      (= :passed (:status receipt)) (= 0 (:exit-code receipt))
                      (= binding (get-in execution [:observation :binding]))) :passed
                 :else :incomplete)]
    {:status status :lane lane :selected? selected?
     :controls controls :supporting-controls supporting-controls
     :correlation (:status execution) :receipt-status (:status receipt)
     :accepted-premises (if (= :passed status) observation-premises #{})}))

(defn evaluate-and-report!
  "Re-evaluate the control observations against the original selection and
   correlated execution. The caller is the trusted run collector, not an
   arbitrary report supplier. A :passed row means only the named observed
   control matched in that run; no forbidden-effect, universal, installation
   or activation judgment follows. Premises are explicitly adopted for
   interpreting observations, never discharged or supplied by job markers.
   Return both descriptions from one internally evaluated observation set;
   never accept a caller-supplied evaluation."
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
        {:keys [required-job-ids selected-job-ids observers blocked-observers selection-status]}
        (get-in run [:plan :selection])
        job-gates (into (sorted-map)
                        (map (fn [job] [(:id job) (job-gate (:binding run) observers selected-job-ids correlation job)]))
                        original-jobs)
        job-blockers (into (sorted-map) (keep (fn [[id row]] (when-not (= :passed (:status row)) [id (:status row)]))) job-gates)
        premises (into #{} (mapcat :accepted-premises) (vals rows))
        source (:requirements (original/describe! (model/model-source)))
        requirements (get-in run [:plan :selection :requirements])
        details (into (sorted-map) (map (fn [[id _]] [id (blocker-detail source requirements id (rows id))])) blockers)
        first-id (first (sort-by (fn [id] [(get blocker-priority (blockers id) 99) (str id)]) (keys blockers)))]
    {:control-evaluation evaluation
     :gate-report
     {:format :gesso.assurance/selected-profile-gates :version 1
      :binding (:binding run) :scope :selected-claim-control-observations
      :required-gates (set (keys (:controls evaluation)))
      :requirements (get-in run [:plan :selection :requirements])
      :gates rows :counts (frequencies (map :status (vals rows)))
      :blockers blockers :blocker-details details :first-blocker (get details first-id)
      :required-job-ids required-job-ids :job-gates job-gates :job-blockers job-blockers
      :job-counts (frequencies (map :status (vals job-gates)))
      :observer-blockers blocked-observers
      :status (if (and (empty? blockers) (empty? job-blockers)
                       (= :ready-to-dispatch selection-status))
                :selected-checks-passed-only :blocked)
      :accepted-premises premises :conditional? (boolean (seq premises))
      :qualification :not-performed :release-authority :none
      :runtime-effect-permission :none :certificate :not-issued}}))

(defn report!
  "Reconstruct the gate report from raw observations, not supplied verdicts."
  [run correlation observations]
  (:gate-report (evaluate-and-report! run correlation observations)))
