;; Finish one interrupted predecessor. The launcher owns the supervisor
;; and passes only its final, manifest-matched original basket.
(load-file (str (babashka.fs/parent *file*) "/check_operational_stop.clj"))

(defn adverse! [attempt bound source manifest stopped]
  (let [{:keys [supervisor-report receipts] :as input} (:attempt-input attempt)
        jobs (:jobs supervisor-report)
        starts (keep :start-evidence jobs)]
    (ensure! (and (= :gesso.assurance/run-correlation (:format attempt))
                  (= 1 (:version attempt))
                  (= bound (:run attempt)) (= (:binding bound) (:binding attempt))
                  (= source (:managed-source attempt) (:managed-source input))
                  (= manifest (:manifest input)) (= 2 (:version manifest))
                  (= 18 (count (:jobs manifest)) (count jobs))
                  (= (set (map :id (:jobs manifest))) (set (map :id jobs)))
                  (= (:inventory-sha256 source) (:inventory-sha256 manifest)
                     (:inventory-sha256 supervisor-report))
                  (= :shard/report (:format supervisor-report))
                  (= (:overall supervisor-report) (:shard-overall attempt))
                  (#{:fail :incomplete} (:overall supervisor-report))
                  (or (some #(#{:failed :timed-out :aborted :execution-error} (:status %)) receipts)
                      (some #(and (not= :passed (:status %)) (:start-evidence %)) jobs))
                  (every? #(not (.isAfter (java.time.Instant/parse %) stopped))
                          (concat [(get-in source [:preflight :completed-at])]
                                  (map :completed-at receipts) (map :started-at starts))))
             "Expected a started adverse attempt on the original run before the observed stop")))

(defn collect! [dir run name]
  (let [partial (fs/file dir (str name ".partial.edn"))
        target (fs/file dir (str name ".edn"))
        result @(p/process {:out partial :err (fs/file dir (str name ".stderr"))}
                           "bb" "assurance:collect" (str (fs/file dir "run.edn")) run)]
    (ensure! (zero? (:exit result)) (str "Collection failed for " name))
    (let [attempt (one-map (slurp partial))]
      (fs/move partial target)
      attempt)))

(defn clean! [dir expected]
  ;; Never retry an unsupported or refused guard with bare clean.
  (let [result @(p/process {:out (fs/file dir "clean.log") :err (fs/file dir "clean.stderr")}
                           "ygg" "clean" "--expect-status" (pr-str expected))]
    (ensure! (zero? (:exit result)) "Guarded Ygg cleanup failed. Inspect clean.stderr and Ygg status")
    (let [state (one-map (probe "ygg" "status" "--edn"))]
      (spit (fs/file dir "after-clean.edn") (pr-str state))
      (ensure! (= state (assoc (select-keys expected [:version :source-path :source-dataset])
                               :status :idle :clones []))
               "Expected the original Ygg workspace to be idle after cleanup"))))

(defn recover! [dir run workers]
  (let [stage! #(spit (fs/file dir "recovery.status") %)
        stop (check-stop dir run workers)
        stopped (java.time.Instant/now)
        bound (row dir "run.edn")
        source (row run "source.edn")
        manifest (row run "jobs.edn")]
    (spit (fs/file dir "stop-check.edn") (pr-str stop))
    (spit (fs/file dir "adverse-stopped-at.txt") (str stopped "\n"))
    (stage! "adverse-collection-refused")
    (println "Stop observed. Collecting the interrupted attempt.")
    (let [attempt (collect! dir run "adverse-attempt")]
      (adverse! attempt bound source manifest stopped)
      (stage! "cleanup-preconditions-changed")
      (ensure! (and (= stop (check-stop dir run workers))
                    (= bound (row dir "run.edn"))
                    (= source (row run "source.edn")) (= manifest (row run "jobs.edn"))
                    (= attempt (row dir "adverse-attempt.edn")))
               "Recovery inputs changed during collection")
      (stage! "cleanup-unconfirmed")
      (clean! dir (:workspace stop))
      (stage! "recollection-refused")
      (println "Ygg idle. Recollecting the original basket.")
      (let [again (collect! dir run "adverse-recollected")]
        (stage! "evidence-mismatch")
        (ensure! (= attempt again (row dir "adverse-attempt.edn"))
                 "Collected evidence changed across cleanup")
        (stage! "adverse-preserved")
        (println "Adverse evidence preserved. No successor dispatched.")))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply recover! *command-line-args*))
