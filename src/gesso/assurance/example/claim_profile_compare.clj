(ns gesso.assurance.example.claim-profile-compare
  "Compare historical diagnostic reports, never reissue their evidence."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [gesso.assurance.release.decision :as release]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.subject :as subject]))

(defn- reject! [reason]
  (throw (ex-info "Invalid historical Claim report" {:error/type ::invalid-report :reason reason})))

(defn- fingerprint [id interface]
  (:fingerprint (subject/describe-subject {:kind :application :id id :interface interface})))

(defn- validate-jobs! [{:keys [binding required-job-ids job-gates job-counts job-blockers gates required-gates]}]
  (when-not (and (set? required-job-ids) (seq required-job-ids) (map? job-gates)
                 (= required-job-ids (set (keys job-gates)))
                 (every? (fn [[id row]]
                           (and (qualified-keyword? id) (keyword? (:lane row))
                                (set? (:controls row)) (set? (:supporting-controls row))
                                (set/subset? (set/union (:controls row) (:supporting-controls row)) required-gates)
                                (boolean? (:selected? row))
                                (release/gate-statuses (:status row))
                                (= (not (:selected? row)) (= :skipped (:status row)))
                                (or (not= :passed (:status row))
                                    (and (= :correlated-exit (:correlation row))
                                         (= :passed (:receipt-status row))))
                                (every? (fn [control]
                                          (and (contains? (get-in gates [control :original-jobs]) id)
                                               (= (:selected? row)
                                                  (contains? (get-in gates [control :selected-jobs]) id))))
                                        (:controls row)))) job-gates)
                 (every? (fn [[control row]]
                           (= (:original-jobs row)
                              (into #{} (keep (fn [[id job]] (when (contains? (:controls job) control) id))) job-gates))) gates)
                 (= job-counts (frequencies (map :status (vals job-gates))))
                 (= job-blockers (into {} (keep (fn [[id row]] (when-not (= :passed (:status row)) [id (:status row)]))) job-gates))
                 (= (:job-inventory-fingerprint binding)
                    (jobs/inventory-fingerprint (map (fn [[id row]] (assoc row :id id)) job-gates))))
    (reject! :invalid-or-unbound-job-inventory)))

(defn- validate! [{:keys [binding requirements required-gates gates] :as report}]
  ;; Validate the historical v1 inventory, not today's discovered profile.
  ;; Structural digests do not authenticate stored reports.
  (when-not (and (= :gesso.assurance/selected-profile-gates (:format report))
                 (= 1 (:version report)) (= :selected-claim-control-observations (:scope report))
                 (= :not-performed (:qualification report))
                 (= :none (:release-authority report) (:runtime-effect-permission report))
                 (= :not-issued (:certificate report))
                 (map? binding) (string? (:run-id binding)) (qualified-keyword? (:application-id binding))
                 (map? requirements) (seq requirements) (map? gates)
                 (set? required-gates) (= required-gates (set (keys gates)))
                 (every? #(and (set? (:controls %)) (seq (:controls %))) (vals requirements))
                 (= required-gates (into #{} (mapcat :controls) (vals requirements)))
                 (= (count required-gates) (reduce + (map (comp count :controls) (vals requirements))))
                 (every? (fn [[id row]]
                           (and (contains? (get-in requirements [(get-in row [:declaration :requirement]) :controls] #{}) id)
                                (release/gate-statuses (:status row))
                                (set? (:original-jobs row)) (set? (:selected-jobs row))
                                (set/subset? (:selected-jobs row) (:original-jobs row))
                                (or (not= :skipped (:status row))
                                    (and (seq (:original-jobs row)) (empty? (:selected-jobs row))))
                                (or (nil? (:observation row))
                                    (and (= binding (get-in row [:observation :binding]))
                                         (= id (get-in row [:observation :control-id]))
                                         (contains? (:selected-jobs row) (get-in row [:observation :job-id]))))
                                (= (:evidence-class row) (if (= :passed (:status row)) :tested :unknown))
                                (or (not= :passed (:status row))
                                    (and (= :observed-match (:control-status row))
                                         (= binding (get-in row [:observation :binding]))
                                         (= id (get-in row [:observation :control-id]))
                                         (= :correlated-exit (get-in row [:job-executions (get-in row [:observation :job-id]) :correlation]))
                                         (= :passed (get-in row [:job-executions (get-in row [:observation :job-id]) :receipt-status])))))) gates))
    (reject! :invalid-inventory))
  (let [id :claim-profile/selected-qualification-v1
        original {:profile-id id :version 1 :application-id (:application-id binding)
                  :source-fingerprint (:source-fingerprint binding)
                  :scope :selected-claim-qualification :requirements requirements
                  :controls (into {} (map (fn [[id row]] [id (:declaration row)])) gates)}]
    (when-not (and (= (:profile-fingerprint binding) (fingerprint id original))
                   (= (:run-fingerprint binding) (run/binding-fingerprint (dissoc binding :run-fingerprint))))
      (reject! :inventory-or-run-identity-mismatch)))
  (validate-jobs! report)
  report)

(defn- delta [old newer]
  {:added (set/difference (set (keys newer)) (set (keys old)))
   :removed (set/difference (set (keys old)) (set (keys newer)))
   :changed (into #{} (filter #(not= (old %) (newer %))) (set/intersection (set (keys old)) (set (keys newer))))})

(defn- compare-control [before after changed-scope?]
  (let [old (:status before) new (:status after)
        changed? (and before after (not= (:declaration before) (:declaration after)))]
    {:before before :after after
     :omitted-jobs (set/difference (:selected-jobs before #{}) (:selected-jobs after #{}))
     :prior-evidence (cond (not= :passed old) :no-passing-observation
                           (or changed-scope? changed?) :stale-for-reuse
                           :else :historical-only)
     :change (cond (nil? before) :new-control
                   (nil? after) :removed-control
                   changed? :changed-control
                   (= :skipped new) :skipped
                   (= :stale new) :stale-evidence
                   (and (= :failed old) (= :passed new)) :observed-repair
                   (and (not= :passed old) (= :passed new)) :newly-observed-pass
                   (and (= :passed old) (= :failed new)) :observed-regression
                   (= old new) :unchanged-status
                   :else :changed-status)}))

(defn- compare-job [before after changed-scope?]
  (let [old (:status before) new (:status after)
        changed? (and before after (not= (select-keys before [:lane :controls :supporting-controls])
                                        (select-keys after [:lane :controls :supporting-controls])))]
    {:before before :after after
     :prior-evidence (cond (not= :passed old) :no-passing-execution
                           (or changed-scope? changed?) :stale-for-reuse
                           :else :historical-only)
     :change (cond (nil? before) :new-job
                   (nil? after) :removed-job
                   changed? :changed-job
                   (= :skipped new) :skipped
                   (and (= :failed old) (= :passed new)) :observed-repair
                   (and (not= :passed old) (= :passed new)) :newly-observed-pass
                   (and (= :passed old) (= :failed new)) :observed-regression
                   (= old new) :unchanged-status
                   :else :changed-status)}))

(defn compare!
  "Compare trusted historical reports. A repair means a fresh matching
   test observation after failure, not a theorem or causal attribution."
  [before after]
  (validate! before)
  (validate! after)
  (when-not (= (get-in before [:binding :application-id]) (get-in after [:binding :application-id]))
    (reject! :different-application))
  (when (= (get-in before [:binding :run-id]) (get-in after [:binding :run-id]))
    (reject! :same-run))
  (let [changed (into #{} (filter #(not= (get-in before [:binding %]) (get-in after [:binding %])))
                      [:revision :environment :source-fingerprint :operational-source-fingerprint
                       :profile-fingerprint :artifact-binding :job-inventory-fingerprint
                       :operational-inventory-fingerprint :operational-job-fingerprint])
        old (:gates before) newer (:gates after)
        rows (into (sorted-map) (map (fn [id] [id (compare-control (old id) (newer id) (seq changed))]))
                   (set/union (:required-gates before) (:required-gates after)))
        job-rows (into (sorted-map)
                       (map (fn [id] [id (compare-job (get-in before [:job-gates id])
                                                      (get-in after [:job-gates id]) (seq changed))]))
                       (set/union (:required-job-ids before) (:required-job-ids after)))]
    {:format :gesso.assurance/profile-comparison :version 1
     :before-binding (:binding before) :after-binding (:binding after)
     :changed-applicability changed
     :before-requirements (:requirements before) :after-requirements (:requirements after)
     :requirements (delta (:requirements before) (:requirements after))
     :controls rows :counts (frequencies (map :change (vals rows)))
     :before-required-job-ids (:required-job-ids before) :after-required-job-ids (:required-job-ids after)
     :jobs job-rows :job-counts (frequencies (map :change (vals job-rows)))
     :proof-applicability :not-evaluated
     :qualification :not-performed :authority :none :certificate :not-issued}))

(defn- read-report! [path]
  (with-open [reader (java.io.PushbackReader. (io/reader path))]
    (let [end (Object.) opts {:eof end} report (edn/read opts reader)]
      (when (or (identical? end report) (not (identical? end (edn/read opts reader))))
        (reject! :expected-one-report))
      (if (= :gesso.assurance/run-correlation (:format report))
        (let [gates (:gate-report report)]
          (when-not (and (= 1 (:version report)) (= (:binding report) (:binding gates)))
            (reject! :crossed-collected-report))
          gates)
        report))))

(defn -main [& args]
  (when-not (= 2 (count args)) (reject! :usage))
  (binding [*print-length* nil *print-level* nil]
    (prn (apply compare! (mapv read-report! args)))))
