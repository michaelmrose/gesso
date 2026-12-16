;; Recovery-only supervisor. The caller tees this process's inherited
;; Shard output into a fresh shard.log, then rechecks the final basket.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn])

(defn reported-basket [dir]
  (let [log (fs/file dir "shard.log")
        lines (when (.isFile log) (slurp log))
        paths (map second (re-seq #"(?m)^SHARD RUN (.+) JOBS 18\n" (or lines "")))]
    (when (> (count paths) 1)
      (throw (ex-info "Ambiguous Shard basket" {})))
    (when-let [path (first paths)]
      (let [run (fs/file path)
            jobs (fs/file run "jobs.edn")]
        (when-not (and (= (.getParent run) (str (fs/canonicalize ".") "/.ygg/runs"))
                       (re-matches #"run-\d{8}-\d{6}-[a-f0-9]{8}" (.getName run))
                       (.isFile jobs) (= (str jobs) (str (fs/canonicalize jobs))))
          (throw (ex-info "Unsafe Shard basket" {})))
        path))))

(defn checked-inventory [dir run]
  (let [check (fs/file dir "recovery-manifest.edn")
        result @(p/process {:out check :err :inherit}
                           "bb" "assurance:managed-manifest" (str dir "/run.edn")
                           (str run "/jobs.edn"))
        row (when (zero? (:exit result)) (edn/read-string (slurp check)))]
    (when-not (and (= :inventory-matched (:status row))
                   (seq (:inventory-sha256 row)) (seq (:binding row))
                   (= (:binding row) (:binding (edn/read-string (slurp (fs/file dir "run.edn"))))))
      (throw (ex-info "Recovery manifest refused" {})))
    (:inventory-sha256 row)))

(defn subprocess-output? [run id]
  (let [session (fs/file run "claims" id "session.edn")
        log (fs/file run "logs" (str id ".log"))]
    (and (.isFile session) (.isFile log) (pos? (.length log))
         (= (str session) (str (fs/canonicalize session)))
         (= (str log) (str (fs/canonicalize log)))
         (not (fs/exists? (fs/file run "results" (str id ".edn")))))))

(defn active-job [run digest]
  ;; Shard checks start.edn against the manifest. It publishes the start
  ;; before launching the command, so also wait for subprocess output.
  (let [{:keys [exit out]} @(p/process {:out :string :err :inherit}
                                       "shard" "report" run "--edn")
        report (when (= 1 exit) (edn/read-string out))]
    (when (and (= :shard/report (:format report)) (= :incomplete (:overall report))
               (= 18 (:total report) (count (:jobs report)))
               (= digest (:inventory-sha256 report)))
      (some (fn [{:keys [id status start-evidence]}]
              (when (and (= :claimed-without-result status)
                         (string? id) (re-matches #"[A-Za-z0-9._-]+" id)
                         (seq (:worker-id start-evidence)) (:started-at start-evidence)
                         (subprocess-output? run id))
                id))
            (:jobs report)))))

(defn interrupt-on-start! [child dir]
  (loop [run nil digest nil]
    (when (.isAlive child)
      (if-let [basket (reported-basket dir)]
        (do
          (when (and run (not= run basket))
            (throw (ex-info "Shard basket changed" {})))
          (let [digest (or digest (checked-inventory dir basket))]
            (if-let [job (active-job basket digest)]
              ;; Only the ProcessHandle we launched. Never signal a logged
              ;; PID, process group, worker or a run selected via latest.
              (when (and (= basket (reported-basket dir)) (.destroy child))
                (spit (fs/file dir "interrupt-request.edn")
                      (pr-str {:basket basket :job job :requested-at (str (java.time.Instant/now))}))
                (println "Requested Shard shutdown after job output:" job))
              (do (Thread/sleep 500) (recur basket digest)))))
        (do (Thread/sleep 200) (recur nil nil))))))

(defn -main [dir workers]
  (let [supervisor (p/process {:in :inherit :out :inherit :err :inherit}
                              "shard" "run" "--workers" workers "--assurance-run" (str dir "/run.edn"))]
    (try
      (interrupt-on-start! (.toHandle (:proc supervisor)) dir)
      (catch Exception e
        (binding [*out* *err*]
          (println "Recovery monitor stopped:" (ex-message e) "Waiting for Shard to exit."))))
    ;; Preserve the supervisor's exit, including a natural pass. The caller
    ;; separately refuses recovery if interruption did not take place.
    (System/exit (:exit @supervisor))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
