;; Read only this invocation's diagnostic records. Missing files are normal
;; on early exit. Never include raw logs, command arguments or exception text.
(load-file (str (babashka.fs/parent *file*) "/check_operational_stop.clj"))

(defn field [value]
  (let [s (if (keyword? value) (name value) (str value))]
    (if (re-matches #"[A-Za-z0-9_.:+-]{1,128}" s) s "unavailable")))

(defn recorded [dir file]
  (try (field (str/trim (slurp (checked-file dir file))))
       (catch Exception _ "unavailable")))

(defn record-map [dir file]
  (try (row dir file) (catch Exception _ nil)))

(defn job-summary [jobs]
  (if (and (seq jobs) (every? #(keyword? (:status %)) jobs))
    (str/join ", " (for [[status n] (sort-by key (frequencies (map :status jobs)))]
                     (str n " " (field status))))
    "job outcomes unavailable"))

(defn describe-attempt [dir label file]
  (let [attempt (record-map dir file)
        bound (record-map dir "run.edn")
        report (get-in attempt [:attempt-input :supervisor-report])
        jobs (:jobs report)
        path (try (str/trim (slurp (checked-file dir "basket-path.txt")))
                  (catch Exception _ nil))
        failed (filter #(#{:failed :execution-error :timed-out :aborted} (:status %)) jobs)]
    (println label "|" "Shard exit" (recorded dir "shard.exit") "|" (job-summary jobs))
    (println "  Run" (field (get-in bound [:binding :run-id]))
             "| basket" (field (when path (fs/file-name path))))
    (when (seq failed)
      (println "  Unsuccessful jobs" (str/join ", " (map (comp field :id) failed))))
    (when (= label "Successor")
      (println "  Combined checks" (field (get-in attempt [:execution-summary :combined-selected :status]))
               "| retained clones" (if-let [state (record-map dir "retained.edn")]
                                     (count (:clones state)) "unconfirmed")))))

(defn summary [work]
  (let [exit (recorded work "launcher.exit")
        stage (recorded work "collection.status")
        recovery (recorded work "recovery.status")
        successor (fs/file work "successor")
        passed? (and (= "0" exit) (= "successor-passed" stage) (= "adverse-preserved" recovery))]
    (println "Operational recovery |" (cond passed? "successor passed"
                                             (and (.isDirectory successor) (= stage "collected")) "successor failed"
                                             :else "incomplete")
             "| exit" exit "| stage" stage)
    (println "Revision" (recorded work "revision.txt"))
    (describe-attempt work "Predecessor" "adverse-attempt.edn")
    (println "  Stop observed" (recorded work "adverse-stopped-at.txt")
             "| evidence" (case recovery
                            "adverse-preserved" "matched after cleanup"
                            "evidence-mismatch" "MISMATCH after cleanup"
                            "unavailable" "preservation unconfirmed"
                            recovery))
    (if (.isDirectory successor)
      (describe-attempt successor "Successor" "attempt.edn")
      (println "Successor | not started"))
    (when-not passed?
      (println "Inspect" (cond
                           (= recovery "cleanup-unconfirmed") "clean.stderr and live Ygg status"
                           (= recovery "evidence-mismatch") "adverse-attempt.edn and adverse-recollected.edn"
                           (= stage "successor-preparation-failed") "successor/run.edn and compiler inputs"
                           (= stage "successor-verification-failed") "successor/attempt.edn and live Ygg status"
                           (= stage "successor-passed") "successor/candidate.partial and successor/candidate.stderr"
                           (= recovery "adverse-collection-refused") "adverse-attempt.stderr and recovery.stderr"
                           (= recovery "recollection-refused") "adverse-recollected.stderr and recovery.stderr"
                           (= stage "not-dispatched") "preparation records and terminal output"
                           (.isDirectory successor) "successor/shard.log and successor/collection.stderr"
                           (= stage "unresolved") "shard.log"
                           :else "shard.log and recovery.stderr")))
    (println "Keep the original baskets, build and remaining workspaces for independent review.")
    (println "No custody, admission or release decision issued.")))

(when (= *file* (System/getProperty "babashka.file"))
  (apply summary *command-line-args*))
