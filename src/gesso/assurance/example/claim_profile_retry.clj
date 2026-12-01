(ns gesso.assurance.example.claim-profile-retry
  "Recover partial selected execution without relabeling historical evidence."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-selection :as selection])
  (:import [java.io PushbackReader]
           [java.util UUID]))

(defn- reject! [reason]
  (throw (ex-info "Invalid Claim retry history" {:error/type ::invalid-history :reason reason})))

;; Only the two source/nominal in-memory test jobs are presently eligible.
;; No reuse across attempts for physical, artifact or external observer jobs.
(def ^:private reusable-jobs #{:claim-job/requirements :claim-job/subject-admission})

(defn- job-result [attempt job]
  (let [id (:id job)
        shard-id (str (namespace id) "-" (name id))
        row (get-in attempt [:jobs shard-id])
        controls (select-keys (get-in attempt [:gate-report :gates]) (:controls job))
        gate (get-in attempt [:gate-report :job-gates id])
        complete? (and (= :passed (:status gate))
                       (= (:controls job) (set (keys controls)))
                       (every? #(= :passed (:status %)) (vals controls)))]
    (cond-> {:binding (:binding attempt) :execution row :gate gate :controls controls
             :completed? complete?
             :reusable? (and complete? (contains? reusable-jobs id)
                             (= :jvm (:lane job)) (not (:artifact-required? job)))}
      (:managed-source attempt) (assoc :managed-source (:managed-source attempt)))))

(defn- next-plan [original ids]
  (selection/freeze! (assoc (get-in original [:plan :request]) :selected-job-ids ids)))

(defn- rebind! [plan run-id binding]
  (run/bind-run! plan run-id (:revision binding) (:environment binding)
                 (when (run/artifact-required? plan)
                   (get-in binding [:artifact-binding :receipt]))))

(defn- validate-attempt! [expected root attempt]
  (when-not (= expected (:run attempt)) (reject! :unexpected-attempt-selection))
  (let [reconstructed (run/evaluate-collected-attempt! expected root (:attempt-input attempt))]
    (when-not (= reconstructed attempt)
      (reject! :altered-attempt-result))
    reconstructed))

(defn- replay-history!
  "Reconstruct historical descriptions. This internal replay does not
   establish that the bound checkout or managed basket remains current."
  [original root attempts next-run-id]
  (when (get-in original [:plan :selection :operational-supplement])
    (reject! :operational-supplement-retry-unsupported))
  (let [binding (:binding original)
        jobs (get-in original [:plan :selection :jobs])
        ids (set (map :id jobs))]
    (when-not (and (vector? attempts) (seq attempts) (seq ids)
                   (= original (rebind! (:plan original) (:run-id binding) binding)))
      (reject! :invalid-original-or-empty-history))
    (when-not (apply = (map #(boolean (:managed-source %)) attempts))
      (reject! :mixed-supervisor-history))
    (when (and (:managed-source (first attempts))
               (not= (count attempts) (count (distinct (map #(get-in % [:managed-source :ygg-run-id]) attempts)))))
      (reject! :duplicate-managed-basket))
    (let [{:keys [results retry-ids seen dispositions]}
          (reduce (fn [{:keys [results retry-ids seen dispositions]} attempt]
                    (let [id (get-in attempt [:binding :run-id])
                          _ (when (or (empty? retry-ids) (seen id)) (reject! :unexpected-or-duplicate-attempt))
                          expected (if (empty? seen) original
                                       (rebind! (next-plan original retry-ids) id binding))
                          checked (validate-attempt! expected root attempt)
                          ;; Replace only jobs actually rerun. Non-reusable jobs
                          ;; must run again if another attempt is necessary.
                          latest (into (select-keys results (set/difference ids retry-ids))
                                       (map (fn [job] [(:id job) (job-result checked job)]))
                                       (get-in expected [:plan :selection :jobs]))
                          unfinished (into #{} (remove #(get-in latest [% :completed?])) ids)
                          reusable (into #{} (filter #(get-in latest [% :reusable?])) ids)
                          disposition (select-keys checked [:binding :shard-overall :shard-unpublished :collection-boundary :managed-source])
                          supervisor-passed? (and (= :pass (:shard-overall checked))
                                                  (empty? (:shard-unpublished checked)))
                          ;; If every job appears complete but the supervisor
                          ;; disagrees, there is no localized repair to reuse.
                          ;; Unpublished work also invalidates reuse for this
                          ;; attempt: its effect on the inventory is unknown.
                          retry-all? (or (seq (:shard-unpublished checked))
                                         (and (empty? unfinished) (not supervisor-passed?)))
                          latest (if retry-all?
                                   (into {} (map (fn [[id row]] [id (assoc row :reusable? false)])) latest)
                                   latest)]
                      {:results latest :seen (conj seen id)
                       :dispositions (conj dispositions disposition)
                       :retry-ids (cond retry-all? ids
                                        (seq unfinished) (set/difference ids reusable)
                                        :else #{})}))
                  {:results {} :retry-ids ids :seen #{} :dispositions []} attempts)
          _ (when (seen next-run-id) (reject! :duplicate-next-run))
          required (get-in original [:plan :selection :required-job-ids])
          omitted (select-keys (get-in (first attempts) [:gate-report :job-gates])
                               (set/difference required ids))
          required-results (into (into {} (map (fn [[id gate]]
                                                [id {:gate gate :completed? false :reusable? false
                                                     :binding (:binding original)}])) omitted)
                                 results)]
      {:format :gesso.assurance/retry-history :version 1
       :original-run original :attempts attempts :jobs results
       :attempt-dispositions dispositions
       :supervisor-blocker (let [last-attempt (peek dispositions)]
                             (when-not (and (= :pass (:shard-overall last-attempt))
                                            (empty? (:shard-unpublished last-attempt)))
                               last-attempt))
       :required-job-ids required :required-jobs required-results
       :required-job-blockers (into {} (keep (fn [[id row]]
                                              (when-not (= :passed (get-in row [:gate :status]))
                                                [id (get-in row [:gate :status])]))) required-results)
       :retry-job-ids retry-ids
       :next-run (when (seq retry-ids)
                   (rebind! (next-plan original retry-ids) next-run-id binding))
       :status (if (seq retry-ids) :retry-required :selected-execution-complete)
       :qualification :not-performed :authority :none :certificate :not-issued})))

(defn recover!
  "Derive a current retry from ordered stopped attempts. The original full
   run binding must still match the observed checkout, including its artifact,
   even when the next selection has no artifact-dependent jobs. Recollect
   managed baskets; standalone stored inputs retain the trusted collection
   premise. No historical observation is upgraded to release evidence."
  [original root attempts next-run-id]
  (let [root (.getCanonicalPath (io/file root))
        current! (fn []
                   (when-not (= original (run/bind-checkout! (:plan original)
                                                            (get-in original [:binding :run-id]) root))
                     (reject! :stale-retry-origin)))]
    (current!)
    (let [history (replay-history! original root attempts next-run-id)]
      (doseq [attempt (:attempts history)
              :let [source (:managed-source attempt)]
              :when source]
        (when-not (= attempt (run/collect! (:run attempt) root (managed/basket-path root source)))
          (reject! :managed-retry-basket-changed)))
      (current!)
      history)))

(defn- read-one! [path]
  (with-open [reader (PushbackReader. (io/reader path))]
    (let [end (Object.) opts {:eof end} value (edn/read opts reader)]
      (when (or (identical? end value) (not (identical? end (edn/read opts reader))))
        (reject! :expected-one-edn-form))
      value)))

(defn -main [& [original-file & attempt-files]]
  (when-not (and original-file (seq attempt-files)) (reject! :usage))
  (let [root (.getCanonicalPath (io/file "."))
        original (read-one! original-file)
        binding (:binding original)]
    (when-not (= (select-keys binding [:revision :environment])
                 {:revision (run/revision! root) :environment (run/environment)})
      (reject! :stale-retry-environment))
    (binding [*print-length* nil *print-level* nil]
      (prn (recover! original root (mapv read-one! attempt-files) (str (UUID/randomUUID)))))))
