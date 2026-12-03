(ns gesso.assurance.example.claim-profile-controls
  "Evaluate explicit source-bound observations, never infer a control from
   process success. Only implemented observation contracts can match."
  (:require [clojure.edn :as edn]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-physical-observation :as physical]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-bounded-observation :as bounded]
            [gesso.assurance.example.claim-static-observation :as static]
            [gesso.assurance.example.claim-aleph-observation :as aleph]
            [gesso.assurance.example.claim-browser-matrix-observation :as browser]
            [gesso.assurance.example.claim-startup-observation :as startup]))

(def marker-prefix "GESSO-ASSURANCE-CONTROL ")
(def context-variable "GESSO_ASSURANCE_CONTROL_CONTEXT")

(defn observation
  "Construct the wire envelope from a wrapper context and observed facts."
  [context job-id control-id boundary outcome facts]
  (when (= job-id (:job-id context))
    {:format :gesso.assurance/control-observation :version 1
     :binding (:binding context) :job-id job-id :control-id control-id
     :boundary boundary :outcome outcome :facts facts}))

(defn current-context []
  (some-> (System/getenv context-variable) edn/read-string))

(defn emit!
  "Called at the actual observation site; ordinary tests emit nothing.
   Trusted test code supplies facts, the wrapper supplies run identity.
   The envelope is diagnostic, not authentication against malicious code."
  [job-id control-id boundary outcome facts]
  (when-let [context (current-context)]
    (when-let [record (observation context job-id control-id boundary outcome facts)]
      ;; Evidence markers are single-line EDN wire records, not diagnostics.
      (binding [*print-length* nil
                *print-level* nil
                *print-readably* true
                *print-dup* false
                *print-meta* false
                *print-namespace-maps* true]
        (println (str marker-prefix (pr-str record)))))))

(defn- contract [id]
  (let [operation (claim/alternative-id "helper-1" :accept)]
    (case id
      :claim-control/current-subject
      {:job-id :claim-job/subject-admission :boundary :boundary/subject-admission
       :outcome :accepted :facts {:operation operation :same-handle? true}}
      :claim-control/crossed-handle
      {:job-id :claim-job/subject-admission :boundary :boundary/subject-admission
       :outcome :refused :facts {:operation operation :foreign-operation :slot/release
                                 :error/type :gesso.assurance.admission/invalid-admission
                                 :reason :wrong-subject}}
      :claim-control/original-assembly
      {:job-id :claim-job/requirements :boundary :boundary/application-preflight :outcome :accepted}
      :claim-control/missing-operation
      {:job-id :claim-job/requirements :boundary :boundary/application-preflight :outcome :refused}
      :claim-control/authorized-command
      {:job-id :claim-job/physical :boundary :boundary/http-admission :outcome :accepted}
      :claim-control/reader-write
      {:job-id :claim-job/physical :boundary :boundary/http-admission :outcome :refused}
      :claim-control/wrong-scope
      {:job-id :claim-job/physical :boundary :boundary/live-acquisition :outcome :refused}
      :claim-control/winning-claim
      {:job-id :claim-job/commands :boundary :boundary/transaction :outcome :accepted}
      :claim-control/losing-claim
      {:job-id :claim-job/commands :boundary :boundary/transaction :outcome :refused}
      :claim-control/response-loss-recovery
      {:job-id :claim-job/commands :boundary :boundary/command-admission :outcome :accepted}
      :claim-control/conflicting-replay
      {:job-id :claim-job/conflicting-replay :boundary :boundary/command-admission :outcome :refused}
      :claim-control/strict-browser-settlement
      {:job-id :claim-job/browser-matrix :boundary :boundary/browser-adoption :outcome :accepted}
      :claim-control/explicit-refresh
      {:job-id :claim-job/browser-matrix :boundary :boundary/browser-adoption :outcome :accepted}
      :claim-control/wrong-target
      {:job-id :claim-job/browser-matrix :boundary :boundary/browser-adoption :outcome :refused}
      :claim-control/aleph-delivery
      {:job-id :claim-job/aleph :boundary :boundary/live-acquisition :outcome :accepted}
      :claim-control/typed-source
      {:job-id :claim-job/static :boundary :boundary/static-checker :outcome :accepted}
      :claim-control/typed-invalid-source
      {:job-id :claim-job/static :boundary :boundary/static-checker :outcome :refused}
      :claim-control/bounded-original
      {:job-id :claim-job/bounded :boundary :boundary/model-checker :outcome :accepted}
      :claim-control/mutated-guard
      {:job-id :claim-job/bounded :boundary :boundary/model-checker :outcome :refused}
      :claim-control/current-installation
      {:job-id :claim-job/startup :boundary :boundary/pre-traffic-check :outcome :accepted}
      :claim-control/wrong-initializer
      {:job-id :claim-job/startup :boundary :boundary/pre-traffic-check :outcome :refused}
      nil)))

(defn- reject! [reason data]
  (throw (ex-info "Invalid Claim control observation."
                  (assoc data :error/type ::invalid-observation :reason reason))))

(defn evaluate!
  "Consume the already correlated execution from the current run collector.
   No authority is issued. An explicit mismatch is contradictory; absence
   is not a successful refusal. Uninstrumented mappings remain unobserved."
  [run correlation observations]
  (let [{:keys [controls jobs observers]} (get-in run [:plan :selection])
        binding (:binding run)
        job-map (into {} (map (juxt :id identity)) jobs)
        shard-id #(str (namespace %) "-" (name %))]
    (when-not (and (= binding (:binding correlation))
                   (= :gesso.assurance/run-correlation (:format correlation))
                   (= 1 (:version correlation))
                   (= (set (map (comp shard-id :id) jobs)) (set (keys (:jobs correlation))))
                   (map? observations) (every? vector? (vals observations)))
      (reject! :wrong-correlation {}))
    (let [records
          (reduce-kv
           (fn [acc id rows]
             (when-not (contains? (:jobs correlation) id)
               (reject! :unknown-observation-job {:job id}))
             (reduce (fn [acc {:keys [job-id control-id] :as row}]
                       (when-not (and (map? row)
                                      (= #{:format :version :binding :job-id :control-id :boundary :outcome :facts} (set (keys row)))
                                      (= :gesso.assurance/control-observation (:format row)) (= 1 (:version row))
                                      (= binding (:binding row)) (qualified-keyword? job-id)
                                      (= id (shard-id job-id))
                                      (contains? (get-in job-map [job-id :controls] #{}) control-id)
                                      (= job-id (:job-id (contract control-id)))
                                      (keyword? (:boundary row)) (keyword? (:outcome row)) (map? (:facts row)))
                         (reject! :crossed-or-unsupported-observation {:job id :control control-id}))
                       (when (contains? acc control-id)
                         (reject! :duplicate-control-observation {:control control-id}))
                       (assoc acc control-id row)) acc rows)) {} observations)
          startup-records (keep records [:claim-control/current-installation :claim-control/wrong-initializer])
          startup-facts (map :facts startup-records)
          startup-match? (delay (and (seq startup-facts)
                                     (apply = startup-facts)
                                     (startup/matches? binding (first startup-facts))))
          construction-facts (map :facts (keep records [:claim-control/original-assembly :claim-control/missing-operation]))
          construction-match? (delay (and (seq construction-facts)
                                          (apply = construction-facts)
                                          (requirements/construction-observations-match? (claim/model-source) binding (first construction-facts))))
          physical-facts (map :facts (keep records physical/control-ids))
          physical-match? (delay (and (seq physical-facts)
                                      (apply = physical-facts)
                                      (physical/matches? binding (first physical-facts))))
          race-facts (map :facts (keep records command/race-controls))
          race-match? (delay (and (seq race-facts) (apply = race-facts)
                                  (command/race-matches? binding (first race-facts))))
          bounded-facts (map :facts (keep records bounded/control-ids))
          bounded-match? (delay (and (seq bounded-facts) (apply = bounded-facts)
                                     (bounded/matches? binding (first bounded-facts))))
          static-facts (map :facts (keep records static/control-ids))
          static-match? (delay (and (seq static-facts) (apply = static-facts)
                                    (static/matches? binding (first static-facts))))
          browser-facts (map :facts (keep records browser/control-ids))
          browser-match? (delay (and (seq browser-facts) (apply = browser-facts)
                                     (browser/matches? binding (first browser-facts))))
          results
          (into {}
                (map (fn [[id declaration]]
                       (let [mapped (filterv #(contains? (:controls %) id) jobs)
                             observed (records id)
                             execution (when observed (get-in correlation [:jobs (shard-id (:job-id observed))]))
                             expected (contract id)
                             match? (and expected observed
                                         (case (:job-id expected)
                                           :claim-job/startup
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @startup-match?)
                                           :claim-job/physical
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @physical-match?)
                                           :claim-job/commands
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                (if (= id command/recovery-control)
                                                  (command/recovery-matches? binding (:facts observed))
                                                  @race-match?))
                                           :claim-job/conflicting-replay
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                (command/conflict-matches? binding (:facts observed)))
                                           :claim-job/browser-matrix
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @browser-match?)
                                           :claim-job/aleph
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                (aleph/matches? binding (:facts observed)))
                                           :claim-job/static
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @static-match?)
                                           :claim-job/bounded
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @bounded-match?)
                                           :claim-job/requirements
                                           (and (= expected (select-keys observed [:job-id :boundary :outcome]))
                                                @construction-match?)
                                           (= expected (select-keys observed [:job-id :boundary :outcome :facts])))
                                         (case (:kind declaration)
                                           :positive (= :accepted (:outcome observed))
                                           :negative (and (= :refused (:outcome observed))
                                                          (= (:expected-boundary declaration) (:boundary observed)))
                                           false))
                             status (cond
                                      (empty? mapped) :uncovered
                                      (every? #(= :unavailable (get-in observers [(:lane %) :status])) mapped) :observer-unavailable
                                      (and observed (not match?)) :contradicted
                                      (and observed (= :correlated-exit (:status execution))
                                           (= :passed (get-in execution [:receipt :status]))
                                           (= 0 (get-in execution [:receipt :exit-code]))
                                           (= binding (get-in execution [:observation :binding]))) :observed-match
                                      observed :execution-unqualified
                                      :else :unobserved)]
                         [id {:status status :declaration declaration :mapped-jobs (set (map :id mapped))
                              :observation observed :contract-implemented? (some? expected)
                              :job-executions (into {} (map (fn [job]
                                                             (let [e (get-in correlation [:jobs (shard-id (:id job))])]
                                                               [(:id job) {:correlation (:status e)
                                                                           :receipt-status (get-in e [:receipt :status])}]))) mapped)}]))) controls)]
      {:format :gesso.assurance/control-evaluation :version 1 :binding binding
       :controls results :counts (frequencies (map :status (vals results)))
       :qualification :not-performed :authority :none :certificate :not-issued})))
