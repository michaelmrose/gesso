(ns gesso.assurance.example.claim-managed-collection
  "Validate the managed supervisor's descriptive source and job records.
   These checks do not authenticate the supervisor or prove worker isolation."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [gesso.assurance.example.claim-worker-observations :as supervisor]
            [gesso.assurance.example.claim-namespace-observations :as custody])
  (:import [java.time Instant]
           [java.nio.file Files LinkOption]))

(defn- nonblank? [x] (and (string? x) (not (str/blank? x))))
(defn- valid-instant? [x]
  (and (string? x) (try (Instant/parse x) true (catch Exception _ false))))
(defn- worker? [x]
  (and (string? x) (boolean (re-matches #"[a-f0-9]{8}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{12}" x))))
(defn- reject! [reason]
  (throw (ex-info "Managed Claim collection does not correspond to its supervisor records."
                  {:error/type ::invalid-managed-collection :reason reason})))

(defn basket-path [root source]
  (str (io/file root ".ygg" "runs" (str "run-" (:ygg-run-id source)))))

(defn verify-source! [binding root manifest source]
  (let [{:keys [git-head preflight ygg-run-id ygg-snapshot clones]} source
        suffix (str "@ygg-" ygg-run-id)
        dataset (when (and (nonblank? ygg-snapshot) (str/ends-with? ygg-snapshot suffix))
                  (subs ygg-snapshot 0 (- (count ygg-snapshot) (count suffix))))]
    (when-not (and (map? source) (map? preflight)
                   (= #{:format :version :selection :git-head :preflight :scope :path
                        :namespace :ygg-run-id :ygg-snapshot :inventory-sha256 :clones}
                      (set (keys source)))
                   (= :shard/source (:format source)) (= 1 (:version source))
                   (= :gesso-assurance (:selection source))
                   (every? nil? (map source [:scope :path :namespace]))
                   (= (:revision binding) git-head (:git-head preflight))
                   (= (:inventory-sha256 manifest) (:inventory-sha256 source))
                   (= #{:format :version :status :git-head :command :duration-ms :completed-at}
                      (set (keys preflight)))
                   (= :shard/preflight (:format preflight)) (= 1 (:version preflight))
                   (= :passed (:status preflight))
                   (= ["bb" "script/gesso_test.clj" "preflight"] (:command preflight))
                   (integer? (:duration-ms preflight)) (<= 0 (:duration-ms preflight))
                   (valid-instant? (:completed-at preflight))
                   (string? ygg-run-id) (re-matches #"[0-9]{8}-[0-9]{6}-[a-f0-9]{8}" ygg-run-id)
                   (nonblank? dataset) (vector? clones) (<= 1 (count clones) 256)
                   (= (count clones) (count (distinct (map :guid clones))))
                   (every? true?
                           (map-indexed (fn [i clone]
                                          (and (map? clone) (= #{:dataset :mountpoint :guid :mounted?} (set (keys clone)))
                                               (= (str dataset "/ygg-" ygg-run-id "-" (inc i)) (:dataset clone))
                                               (= (str (io/file root ".ygg" "workers" (str (inc i)))) (:mountpoint clone))
                                               (true? (:mounted? clone)) (nonblank? (:guid clone)))) clones)))
      (reject! :wrong-managed-source))
    source))

(defn- subprocess-outcome-matched? [row]
  ;; Shard v3525 publishes response-timeout evidence only for persistent
  ;; JVM sessions. A subprocess timeout has a terminal receipt instead.
  (let [expected (case (:status row)
                   (:passed :failed) :completed
                   :timed-out :timed-out
                   :aborted :aborted
                   :execution-error :execution-error
                   :blocked :blocked
                   :claimed-without-result :unresolved
                   (:ready :waiting) :not-started
                   nil)]
    (and (some? expected) (= expected (:execution-outcome row))
         (not (contains? row :timeout-evidence)))))

(defn verify-dispositions! [manifest source report receipts]
  ;; Shard completes the single project preflight before provisioning or
  ;; dispatching workers. Shape-valid timestamps cannot contradict that cut,
  ;; including unfinished starts and receipts for jobs blocked before execution.
  (let [preflight (Instant/parse (get-in source [:preflight :completed-at]))
        after-preflight? (fn [time]
                           (not (.isBefore (Instant/parse time) preflight)))
        by-id (into {} (map (juxt :id identity)) (:jobs manifest))
        rows (into {} (map (juxt :id identity)) (:jobs report))
        receipt-by-id (into {} (map (juxt :id identity)) receipts)
        received (set (keys receipt-by-id))
        prerequisites-passed? (fn [id]
                                (every? #(= :passed (:status (receipt-by-id %)))
                                        (:depends-on (by-id id))))
        ;; Match the reviewed Shard report-data! disposition. Missing
        ;; receipts or unpublished artifacts take precedence over failure.
        overall (cond (or (not= (set (keys by-id)) received)
                          (seq (:unpublished report))) :incomplete
                      (every? #(= :passed (:status %)) receipts) :pass
                      :else :fail)]
    (when-not (and (= overall (:overall report))
                   (every? (fn [{:keys [id status start-evidence]}]
                             ;; Terminal rows are already correlated by the
                             ;; caller. A receipt-free row must describe a
                             ;; real Shard nonterminal disposition.
                             (and (or (not= :subprocess (get-in manifest [:runtimes (:runtime (by-id id)) :execution]))
                                      (subprocess-outcome-matched? (rows id)))
                                  (or (contains? received id)
                                      (= :claimed-without-result status)
                                      (= status (if (prerequisites-passed? id) :ready :waiting)))
                                  (or (nil? start-evidence)
                                      (and (not (#{:ready :waiting :blocked} status))
                                           (= #{:worker-id :started-at :timeout-ms} (set (keys start-evidence)))
                                           (worker? (:worker-id start-evidence))
                                           (valid-instant? (:started-at start-evidence))
                                           (after-preflight? (:started-at start-evidence))
                                           (= (:timeout-ms (by-id id)) (:timeout-ms start-evidence)))))) (:jobs report))
                   (every? (fn [{:keys [id status worker-id started-at completed-at duration-ms blocked-by] :as receipt}]
                             (let [row (rows id)
                                   start (:start-evidence row)]
                               (and (worker? worker-id) (valid-instant? started-at) (valid-instant? completed-at)
                                    (after-preflight? started-at)
                                    (not (.isAfter (Instant/parse started-at) (Instant/parse completed-at)))
                                    (integer? duration-ms) (<= 0 duration-ms)
                                    (if (= :blocked status)
                                      ;; A blocked receipt must name an actual
                                      ;; unsuccessful declared prerequisite.
                                      (and (nil? start) (vector? blocked-by) (seq blocked-by)
                                           (= blocked-by (:blocked-by row))
                                           (= (count blocked-by) (count (distinct blocked-by)))
                                           (every? (set (:depends-on (by-id id))) blocked-by)
                                           (every? #(and (contains? received %)
                                                         (not= :passed (:status (receipt-by-id %)))) blocked-by))
                                      (and (prerequisites-passed? id)
                                           (not (contains? receipt :blocked-by))
                                           (not (contains? row :blocked-by))
                                           (= {:worker-id worker-id :started-at started-at
                                               :timeout-ms (:timeout-ms (by-id id))} start)))))) receipts))
      (reject! :wrong-managed-disposition))))


(defn- native-row [argv]
  (try
    (let [{:keys [exit out]} (apply shell/sh argv)]
      (if (zero? exit) {:row (str/split-lines out)} {:reason :native-query-failed}))
    (catch java.io.IOException _ {:reason :native-observer-unavailable})))

(defn- mount-context [path]
  ;; Scope the kernel's reusable mount ID to the observed boot and namespace.
  ;; The root directory identity is a separate observation from findmnt's row.
  (try
    (let [boot (str/trim (slurp "/proc/sys/kernel/random/boot_id"))
          namespace (str (Files/readSymbolicLink (.toPath (io/file "/proc/self/ns/mnt"))))
          attrs (Files/readAttributes (.toPath (io/file path)) "unix:dev,ino"
                                     (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))]
      (when (and (worker? boot) (re-matches #"mnt:\[[0-9]+\]" namespace)
                 (integer? (.get attrs "dev")) (integer? (.get attrs "ino"))
                 (not (zero? (.get attrs "ino"))))
        {:boot-id boot :mount-namespace namespace
         :directory {:device (.get attrs "dev") :inode (.get attrs "ino")}}))
    (catch Exception _ nil)))

(defn- mount-row [dataset rows]
  ;; Exactly one full-root mount of the assigned dataset, not merely a
  ;; bind-mounted subtree or a second stacked mount at the same pathname.
  (when (= 1 (count rows))
    (when-let [[_ source fs id device root]
               (re-matches #"(\S+) (\S+) ([1-9][0-9]*) ([0-9]+:[0-9]+) (\S+)" (first rows))]
      (when (and (= dataset source) (= "zfs" fs) (= "/" root))
        {:source source :filesystem fs :mount-id id :device device :root root}))))

(defn- observe-mount [snapshot {:keys [dataset mountpoint guid]}]
  (let [path (io/file mountpoint)]
    (cond
      (not= path (.getCanonicalFile path)) :unsafe-workspace-path
      (not (.isDirectory path)) :workspace-absent
      ;; Never interpret a recorded dataset as a command option.
      (not (re-matches #"[A-Za-z][A-Za-z0-9_./:%-]*" dataset)) :unsafe-dataset-name
      :else
      (let [before (mount-context path)
            zfs (native-row ["zfs" "list" "-H" "-p" "-o" "name,guid,origin,mountpoint,mounted" dataset])
            mount (native-row ["findmnt" "-n" "-r" "-o" "SOURCE,FSTYPE,ID,MAJ:MIN,FSROOT" "--mountpoint" mountpoint])
            identity (mount-row dataset (:row mount))
            after (mount-context path)]
        (or (:reason zfs) (:reason mount)
            (when-not (= [(str/join "\t" [dataset guid snapshot mountpoint "yes"])] (:row zfs))
              :dataset-identity-mismatch)
            (when-not identity :mount-identity-mismatch)
            (when-not (and before after) :mount-context-unavailable)
            (when-not (= before after) :mount-context-changed)
            (merge identity before))))))

(defn observe-retained-workspaces!
  "Observe the currently retained mounts of an already verified managed
   source, bracketing the actual checkout check with native identity reads.
   Preserve the exact identity for later candidate rechecks. Neither a
   discrete match nor a reusable kernel mount ID proves continuous custody."
  [source verify-checkout!]
  (let [snapshot (:ygg-snapshot source)
        rows (mapv (fn [clone]
                     (let [before (observe-mount snapshot clone)
                           result (if (map? before)
                                    (try
                                      (verify-checkout! (:mountpoint clone))
                                      (if (= before (observe-mount snapshot clone))
                                        :current-checkout-matched :mount-changed-during-check)
                                      (catch clojure.lang.ExceptionInfo _ :checkout-mismatch))
                                    before)]
                       (cond-> (assoc clone :observation result)
                         (= :current-checkout-matched result) (assoc :mount-identity before)))) (:clones source))]
    {:scope :retained-workspaces-current-only :snapshot snapshot :workspaces rows
     :status (if (and (seq rows) (every? #(= :current-checkout-matched (:observation %)) rows))
               :current-mounts-matched :incomplete)
     :historical-worker-custody :not-observed :qualification :not-performed :authority :none}))

;; Shard start-worker! redirects each indexed clone/phase to this file.
;; JVM replacements remain inside the original supervisor phase.
(def ^:private worker-log-pattern #"worker-([1-9][0-9]*)(?:-phase-([1-9][0-9]*))?\.log")

(defn- worker-logs [dir]
  (into (sorted-map)
        (for [f (.listFiles (io/file dir))
              :when (re-matches worker-log-pattern (.getName f))]
          [(.getName f)
           (if (Files/isRegularFile (.toPath f) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
             (slurp f)
             nil)])))

(defn- matches [pattern lines]
  (keep-indexed (fn [i line] (when-let [m (re-matches pattern line)]
                               (conj (vec (rest m)) i))) lines))

(defn- at-or-before? [a b]
  (and (valid-instant? a) (valid-instant? b)
       (not (.isAfter (Instant/parse a) (Instant/parse b)))))

(defn- worker-record [source manifest [file body]]
  (let [[_ index phase] (re-matches worker-log-pattern file)
        index (parse-long index)
        phase (if phase (parse-long phase) 0)
        clone (when (and index (<= 1 index (count (:clones source))))
                (nth (:clones source) (dec index)))
        lines (str/split-lines (or body ""))
        headers (matches #"SHARD WORKER (\S+) runtime (\S+) jobs ([0-9]+)" lines)
        starts (matches #"SHARD WORKER LOOP START (\S+) (\S+)" lines)
        ends (matches #"SHARD WORKER LOOP END (\S+) (\S+)" lines)
        [worker runtime _ header-line] (first headers)
        [start-worker start start-line] (first starts)
        [end-worker end end-line] (first ends)
        replacements (vec (matches #"SHARD JVM REPLACEMENT ADMITTED (\S+) -> (\S+)" lines))
        owners (into [worker] (map second replacements))
        boundaries (concat [start-line] (map #(nth % 2) replacements) [end-line])
        segments (zipmap owners (partition 2 1 boundaries))
        valid? (and clone phase (= 1 (count headers) (count starts) (count ends))
                    (worker? worker) (= worker start-worker end-worker)
                    (< header-line start-line end-line) (at-or-before? start end)
                    (= (count owners) (count (distinct owners)))
                    (= (count replacements) (count (filter #(str/starts-with? % "SHARD JVM REPLACEMENT ADMITTED") lines)))
                    (or (empty? replacements)
                        (and (some (fn [[k v]] (and (= runtime (str k)) (= :persistent-jvm (:execution v)))) (:runtimes manifest))
                             (every? worker? owners)
                             (= (butlast owners) (map first replacements))
                             (apply < boundaries))))]
    {:file file :clone-index index :phase phase :clone clone
     :worker-id worker :worker-ids owners :segments segments :runtime runtime :loop-start start :loop-end end
     :valid? (boolean valid?) :start-line start-line :end-line end-line
     :job-starts (group-by first (matches #"SHARD JOB START (\S+) (\S+) timeout-ms ([0-9]+)" lines))
     :job-ends (group-by first (matches #"SHARD JOB (\S+) (\S+)" lines))}))

(defn- correlate-receipt [records by-id {:keys [id worker-id runtime status started-at completed-at]}]
  (let [owners (filter #(some #{worker-id} (:worker-ids %)) records)
        record (first owners)
        [segment-start segment-end] (get-in record [:segments worker-id])
        starts (get-in record [:job-starts id])
        ends (get-in record [:job-ends id])
        [_ time timeout start-line] (first starts)
        [_ disposition end-line] (first ends)
        all-starts (mapcat #(get-in % [:job-starts id]) records)
        all-ends (mapcat #(get-in % [:job-ends id]) records)
        matched? (and (= 1 (count owners)) (:valid? record)
                      (= (str runtime) (:runtime record))
                      (at-or-before? (:loop-start record) started-at)
                      (at-or-before? started-at completed-at)
                      (at-or-before? completed-at (:loop-end record))
                      (= 1 (count ends) (count all-ends)) (= (name status) disposition)
                      (< segment-start end-line segment-end)
                      (if (= :blocked status)
                        (empty? all-starts)
                        (and (= 1 (count starts) (count all-starts)) (= started-at time)
                             (= (str (:timeout-ms (by-id id))) timeout)
                             (< segment-start start-line end-line))))]
    {:job-id id :worker-id worker-id
     :observation (cond (= 0 (count owners)) :worker-record-missing
                        (> (count owners) 1) :worker-record-ambiguous
                        matched? :record-matched
                        :else :worker-record-mismatch)
     :record (when (= 1 (count owners))
               (select-keys record [:file :clone-index :phase :clone :runtime :loop-start :loop-end]))}))

(defn- recorded-job-inventory? [receipts record]
  ;; A single-owner phase is not exempt from exact receipt coverage.
  ;; Blocked jobs have terminal records but never start execution.
  (let [owners (set (:worker-ids record))
        rows (filter #(contains? owners (:worker-id %)) receipts)]
    (and (= (set (map :id rows)) (set (keys (:job-ends record))))
         (= (set (map :id (remove #(= :blocked (:status %)) rows)))
            (set (keys (:job-starts record)))))))

(defn- recorded-job-order? [receipts record]
  (let [owners (:worker-ids record)
        rows (filter #(some #{(:worker-id %)} owners) receipts)
        groups (mapv (fn [owner]
                       (sort-by #(nth (first (get-in record [:job-ends (:id %)])) 2)
                                (filter #(= owner (:worker-id %)) rows))) owners)
        executed (mapv #(remove (fn [r] (= :blocked (:status r))) %) groups)]
    (and (or (= 1 (count owners))
             (and (every? seq executed)
                  (every? #(not= :blocked (:status (first %))) (rest groups))
                  (every? #(not-any? (fn [r] (#{:timed-out :aborted} (:status r))) (butlast %)) executed)
                  (every? #(#{:timed-out :aborted} (:status (last %))) (butlast executed))))
         ;; Every worker loop is serial, even without a JVM replacement.
         (every? (fn [[a b]]
                   (and (at-or-before? (:completed-at a) (:started-at b))
                        (< (nth (first (get-in record [:job-ends (:id a)])) 2)
                           (if (= :blocked (:status b))
                             (nth (first (get-in record [:job-ends (:id b)])) 2)
                             (nth (first (get-in record [:job-starts (:id b)])) 3)))))
                 (partition 2 1 (mapcat identity groups))))))

(defn- recorded-phase-order? [records]
  (every? (fn [group]
            (let [ordered (sort-by :phase group)]
              (and (= (range (count ordered)) (map :phase ordered))
                   (every? (fn [[a b]] (at-or-before? (:loop-end a) (:loop-start b)))
                           (partition 2 1 ordered)))))
          (vals (group-by :clone-index records))))

(defn observe-worker-records!
  "Correlate terminal receipts with Shard's retained indexed worker logs.
   This is a descriptive join, not an independent historical custody or
   process-termination observation. Missing/inconsistent logs never confer
   authority. The caller has already checked source and receipt identity."
  [source manifest receipts dir]
  (let [logs (worker-logs dir)
        observations (supervisor/snapshot dir)
        native-observations (supervisor/native-snapshot dir)
        zfs-observations (supervisor/zfs-snapshot dir)
        custody-observations (custody/snapshot dir)
        execution-observations (custody/execution-snapshot dir receipts)
        records (mapv #(worker-record source manifest %) logs)
        by-id (into {} (map (juxt :id identity)) (:jobs manifest))
        jobs (mapv #(correlate-receipt records by-id %) receipts)
        execution-stable? (= execution-observations (custody/execution-snapshot dir receipts))
        custody-stable? (= custody-observations (custody/snapshot dir))
        zfs-stable? (= zfs-observations (supervisor/zfs-snapshot dir))
        native-stable? (= native-observations (supervisor/native-snapshot dir))
        observations-stable? (= observations (supervisor/snapshot dir))
        stable? (= logs (worker-logs dir))
        status (cond (not stable?) :records-changed
                     (and (seq jobs) (every? :valid? records)
                          (recorded-phase-order? records)
                          (every? #(= :record-matched (:observation %)) jobs)
                          (let [owners (mapcat :worker-ids records)]
                            (= (count owners) (count (distinct owners))))
                          (every? #(recorded-job-inventory? receipts %) records)
                          (every? #(recorded-job-order? receipts %) records)) :terminal-records-matched
                     :else :incomplete)
        wrapper (supervisor/assess source manifest dir records observations
                                   status (and stable? observations-stable?))
        native-report (supervisor/assess-native records observations native-observations
                                               wrapper (and stable? observations-stable? native-stable?))
        namespace-report (custody/assess manifest receipts records custody-observations
                                         wrapper (and stable? observations-stable? custody-stable?))]
    {:scope :retained-worker-records-only :status status
     :supervisor-observations wrapper
     :namespace-observations namespace-report
     :namespace-execution-observations
     (custody/assess-executions dir manifest receipts execution-observations namespace-report wrapper native-report
                               (and stable? observations-stable? custody-stable? native-stable? execution-stable?))
     :native-observations native-report
     :zfs-observations (supervisor/assess-zfs records observations native-observations zfs-observations
                                            native-report (and stable? observations-stable? native-stable? zfs-stable?))
     :jobs jobs :record-count (count records)
     :historical-worker-custody :not-observed :worker-termination :not-observed
     :qualification :not-performed :authority :none}))
