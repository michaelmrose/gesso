;; Diagnostic snapshot after the recovery supervisor exits. Never signal a
;; recorded PID, unmount a workspace or confer authority on an archived copy.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.string :as str]
         '[gesso.assurance.example.claim-managed-collection :as managed])

(defn ensure! [ok message]
  (when-not ok (throw (ex-info message {}))))

(defn one-map [s]
  (with-open [r (java.io.PushbackReader. (java.io.StringReader. s))]
    (let [row (edn/read r) eof (Object.)]
      (ensure! (and (map? row) (identical? eof (edn/read {:eof eof} r))) "Invalid record")
      row)))

(defn checked-file [dir name]
  (let [f (fs/file dir name)]
    (ensure! (= (str f) (str (fs/canonicalize f))) (str "Unsafe path " f))
    f))

(defn row [dir name]
  (let [f (checked-file dir name)]
    (ensure! (.isFile f) (str "Missing record " f))
    (one-map (slurp f))))

(defn names-in [dir]
  (set (map fs/file-name (fs/list-dir dir))))

(defn check-binding [run path boot launch custody bindings file]
  (let [[_ id] (re-matches #"([a-f0-9-]+)-binding.edn" file)
        b (row bindings file)
        pin (row custody (str id "-pin.edn"))
        execution (:execution b)
        start (:dispatch execution)
        job (:id start)
        session {:format :shard/job-session :version 1 :pid (:wrapper-pid b)}]
    (ensure! (and id (= 1 (:version b) (:version pin) (:version start))
                  (= :shard/namespace-execution-binding (:format b))
                  (= boot (:boot-id b)) (= path (:run-directory b) (:run-directory execution))
                  (= (:clone-index launch) (:clone-index b)) (= (:phase launch) (:phase b))
                  (= :shard/namespace-custody (:format pin)) (= :pin (:event pin))
                  (= id (:id pin)) (= pin (:pin b)) (= (:pid launch) (:owner-pid pin))
                  (re-matches #"pid:\[\d+\]" (:namespace pin))
                  (re-matches #"\d+" (:init-start-ticks pin))
                  (= (assoc pin :event :retired) (row custody (str id "-retired.edn")))
                  (= :subprocess (:kind execution)) (= :shard/job-start (:format start))
                  (= (:inventory-sha256 launch) (:inventory-sha256 execution) (:inventory-sha256 start))
                  (= (:runtime launch) (:runtime execution) (:runtime start))
                  (seq (:worker-id start)) (= (:worker-id start) (:worker-id execution))
                  (re-matches #"[A-Za-z0-9_-]+" job)
                  (= start (row run (str "claims/" job "/start.edn")))
                  (= session (row run (str "claims/" job "/session.edn"))))
             (str "Unmatched dispatch or retirement " file))
    {:job job :pin pin :wrapper (:wrapper-pid b) :binding b}))

(defn phase [run path boot source prefix]
  (let [launch (row run (str prefix "-launch.edn"))
        {:keys [clone-index phase pid]} launch
        custody (checked-file run (str prefix "-custody"))
        bindings (checked-file run (str prefix "-custody-bindings"))
        records (mapv #(check-binding run path boot launch custody bindings %) (sort (names-in bindings)))]
    (ensure! (and (= :shard/worker-observation (:format launch)) (= 1 (:version launch))
                  (= :worker-wrapper (:scope launch)) (= :launch (:event launch))
                  (nat-int? phase) (pos-int? clone-index)
                  (= prefix (str "worker-" clone-index "-phase-" phase))
                  (= (:run-directory launch) (fs/file-name run))
                  (= (:inventory-sha256 source) (:inventory-sha256 launch))
                  (= (:clone launch) (nth (:clones source) (dec clone-index)))
                  (empty? (names-in (checked-file run (str prefix "-custody-dispatches"))))
                  (= (names-in custody)
                     (set (for [r records suffix ["-pin.edn" "-retired.edn"]]
                            (str (get-in r [:pin :id]) suffix)))))
             (str "Unmatched worker phase " prefix))
    {:launch launch :records records}))

(defn inventory [run path boot source job]
  (let [files (names-in run)
        manifest (row run "jobs.edn")
        runtimes (into {} (map (juxt :id :runtime)) (:jobs manifest))
        prefixes (fn [suffix] (set (for [f files :when (and (str/starts-with? f "worker-")
                                                            (str/ends-with? f suffix))]
                                     (subs f 0 (- (count f) (count suffix))))))
        launches (prefixes "-launch.edn")
        phases (mapv #(phase run path boot source %) (sort launches))
        records (mapcat :records phases)
        jobs (map :job records)
        pins (map :pin records)]
    (ensure! (and (= (:inventory-sha256 source) (:inventory-sha256 manifest))
                  (every? (fn [{:keys [launch records]}]
                            (every? #(= (:runtime launch) (runtimes (:job %))) records)) phases)
                  (= launches (prefixes "-custody") (prefixes "-custody-bindings")
                     (prefixes "-custody-dispatches"))
                  (every? #(contains? launches (str "worker-" (inc %) "-phase-0"))
                          (range (count (:clones source))))
                  (some #{job} jobs)
                  (= (count jobs) (count (set jobs)) (count (set (map :id pins))))
                  (= (set jobs) (names-in (checked-file run "claims"))))
             "Incomplete worker or claim coverage")
    phases))

(defn probe [& args]
  (let [{:keys [exit out err]} @(apply p/process {:out :string :err :string} args)]
    (ensure! (and (zero? exit) (str/blank? err) (not (str/blank? out)))
             (str "Cannot inspect " (str/join " " args) " " err))
    out))

(defn require-idle! []
  ;; A retained run can belong to a different qualification. Never infer
  ;; permission to release it from a new invocation.
  (let [state (one-map (probe "ygg" "status" "--edn"))
        root (str (fs/canonicalize "."))]
    (ensure! (and (= 1 (:version state)) (= root (:source-path state)))
             "Ygg did not verify this checkout")
    (when (= :ready (:status state))
      (let [id (:run-id state)]
        (ensure! false (str "Existing Ygg clones"
                            (when (and (string? id) (re-matches #"[0-9]{8}-[0-9]{6}-[a-f0-9]{8}" id))
                              (str " for run-" id))
                            " must be reviewed before starting another run."))))
    (ensure! (and (= :idle (:status state)) (= [] (:clones state))
                  (string? (:source-dataset state)) (not (str/blank? (:source-dataset state))))
             "Ygg did not confirm an idle workspace")))

(defn mounted [root source]
  (let [state (one-map (probe "ygg" "status" "--edn"))]
    (ensure! (and (= 1 (:version state)) (seq (:snapshot-guid state)) (seq (:source-guid state))
                  (= :ready (:status state)) (= root (:source-path state))
                  (= (:ygg-run-id source) (:run-id state))
                  (= (:ygg-snapshot source) (:snapshot state))
                  (= (:clones source) (:clones state)))
             "Retained Ygg ownership mismatch")
    state))

(defn mount-users [mountpoint]
  @(p/process {:out :string :err :string} "sudo" "-n" "fuser" "-mM" mountpoint))

(defn inspect! [phases clones]
  (let [records (mapcat :records phases)
        pins (map :pin records)
        pids (concat (map #(get-in % [:launch :pid]) phases) (map :wrapper records)
                     (mapcat (juxt :init-pid :watcher-pid) pins))
        ps (str/split-lines (probe "sudo" "-n" "ps" "-e" "-o" "pid=,pgid=,sid="))
        ns-ids (map str/trim (str/split-lines (probe "sudo" "-n" "lsns" "-t" "pid" "-n" "-o" "NS")))]
    ;; Refuse reused identifiers too. A surviving group or session can
    ;; outlive its original leader.
    (ensure! (and (every? pos-int? pids)
                  (every? #(re-matches #"\s*\d+\s+\d+\s+\d+\s*" %) ps)
                  (not-any? (set pids) (map parse-long (re-seq #"\d+" (str/join " " ps)))))
             "Worker, wrapper or process group still present or unknown")
    (ensure! (and (every? #(re-matches #"\d+" %) ns-ids)
                  (not-any? (set (map :namespace pins)) (map #(str "pid:[" % "]") ns-ids)))
             "PID namespace still present or unknown")
    (doseq [{:keys [mountpoint]} clones]
      (let [{:keys [exit out err]} (mount-users mountpoint)]
        (ensure! (and (= 1 exit) (empty? out) (empty? err))
                 (str "Busy or unverified mount " mountpoint " " err))))))

(defn check-stop [dir run workers]
  (let [root (str (fs/canonicalize "."))
        request (row dir "interrupt-request.edn")
        manifest (row dir "manifest-check.edn")
        source (row run "source.edn")
        boot (str/trim (slurp "/proc/sys/kernel/random/boot_id"))
        path (managed/basket-path root source)]
    (ensure! (and (= path run (:basket request)) (= :inventory-matched (:status manifest))
                  (= (:binding manifest) (:binding (row dir "run.edn")))
                  (= (parse-long workers) (count (:clones source))))
             "Wrong recovery basket or binding")
    (managed/verify-source! (:binding manifest) root manifest source)
    (let [before (mounted root source)
          phases (inventory run path boot source (:job request))]
      (inspect! phases (:clones source))
      (ensure! (and (= source (row run "source.edn"))
                    (= phases (inventory run path boot source (:job request)))
                    (= before (mounted root source))) "Recovery records or mounts changed")
      ;; Keep the inspected identities through collection. Counts alone
      ;; cannot distinguish a replacement worker, session or dispatch.
      {:worker-records phases :interrupt-request request
       :status :stopped-observed :workspace before :basket run :boot-id boot :workers (count (:clones source))
       :phases (count phases) :retired (count (mapcat :records phases)) :authority :none})))

(defn stop-summary [observation]
  (dissoc observation :worker-records :interrupt-request))

(when (= *file* (System/getProperty "babashka.file"))
  (if (= ["--require-idle"] (vec *command-line-args*))
    (try (require-idle!)
         (catch Exception e
           (binding [*out* *err*]
             (println (ex-message e))
             (println "Inspect with ygg status --edn. No build or cleanup attempted."))
           (System/exit 2)))
    (prn (stop-summary (apply check-stop *command-line-args*)))))
