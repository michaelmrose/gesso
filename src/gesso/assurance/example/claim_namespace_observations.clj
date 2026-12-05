(ns gesso.assurance.example.claim-namespace-observations
  "Reconcile Shard v3413 retained namespace pairs, not live kernel custody."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [java.io PushbackReader StringReader]
           [java.nio.file Files LinkOption OpenOption]))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private uuid-pattern #"[a-f0-9]{8}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{12}")
(def ^:private record-pattern #"([a-f0-9-]{36})-(pin|retired)\.edn")
(def ^:private pin-keys
  #{:format :version :event :id :owner-pid :watcher-pid :init-pid :init-start-ticks :namespace})

(defn- read-body [f]
  (try
    (let [p (.toPath f)]
      (when (and (Files/isRegularFile p no-follow) (<= (Files/size p) 8192))
        (with-open [stream (Files/newInputStream p (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
          (let [bytes (.readNBytes stream 8193)]
            (when (<= (alength bytes) 8192)
              (String. bytes java.nio.charset.StandardCharsets/UTF_8))))))
    (catch Exception _ nil)))

(defn- phase-snapshot [f]
  (try
    (when (and (Files/isDirectory (.toPath f) no-follow)
               (= (.getAbsoluteFile f) (.getCanonicalFile f)))
      (when-let [entries (.listFiles f)]
        (into (sorted-map) (map (fn [entry] [(.getName entry) (read-body entry)])) entries)))
    (catch Exception _ nil)))

(defn snapshot [dir]
  (try
    (when-let [entries (.listFiles (io/file dir))]
      (into (sorted-map)
            (for [f entries :when (re-matches #"worker-.*-custody" (.getName f))]
              [(.getName f) (phase-snapshot f)])))
    (catch Exception _ nil)))

(defn- record [body]
  (when (string? body)
    (try
      (with-open [r (PushbackReader. (StringReader. body))]
        (let [eof (Object.) row (edn/read {:eof eof} r)]
          (when (and (map? row) (identical? eof (edn/read {:eof eof} r))) row)))
      (catch Exception _ nil))))

(defn- phase-name [{:keys [clone-index phase]}]
  (str "worker-" clone-index "-phase-" phase "-custody"))

(defn- pid? [x] (and (integer? x) (<= 1 x 2147483647)))
(defn- ticks? [x]
  (and (string? x) (re-matches #"(?:0|[1-9][0-9]{0,19})" x)
       (try (Long/parseUnsignedLong x) true (catch NumberFormatException _ false))))

(defn- pin? [pin id owner]
  (and (map? pin) (= pin-keys (set (keys pin)))
       (= :shard/namespace-custody (:format pin)) (= 1 (:version pin))
       (= :pin (:event pin)) (= id (:id pin)) (= owner (:owner-pid pin))
       (every? pid? [owner (:watcher-pid pin) (:init-pid pin)])
       (= 3 (count (distinct [owner (:watcher-pid pin) (:init-pid pin)])))
       (ticks? (:init-start-ticks pin)) (string? (:namespace pin))
       (re-matches #"pid:\[[0-9]+\]" (:namespace pin))))

(defn- assess-phase [observations receipts manifest phase]
  (let [directory (phase-name phase) entries (get observations directory)
        executed (filter #(and (= (:worker-id phase) (:worker-id %))
                               (not= :blocked (:status %))) receipts)
        names (map #(re-matches record-pattern %) (keys entries))
        ids (sort (set (keep second names)))
        pins (mapv #(record (get entries (str % "-pin.edn"))) ids)
        valid? (and (map? entries) (every? #(and % (re-matches uuid-pattern (second %))) names)
                    (= (* 2 (count ids)) (count entries))
                    (every? (fn [[id pin]]
                              (and (pin? pin id (:pid phase))
                                   (= (assoc pin :event :retired)
                                      (record (get entries (str id "-retired.edn"))))))
                            (map vector ids pins)))
        runtime (some (fn [[k v]] (when (= (str k) (:runtime phase)) v)) (:runtimes manifest))
        subprocess? (and runtime (= :subprocess (get runtime :execution :subprocess)))
        matched? (and valid? subprocess? (= (count executed) (count ids)))]
    (merge (select-keys phase [:clone-index :phase :worker-id :file :pid])
           {:directory directory :expected-pairs (count executed) :record-count (count entries)
            :observation (cond (not (map? entries)) :missing-or-unsafe-directory
                               (not valid?) :pair-mismatch
                               (not subprocess?) :unsupported-execution-lane
                               (not matched?) :execution-count-mismatch
                               :else :phase-pairs-matched)}
           (when matched? {:pins pins}))))

(defn assess
  "Require one pair per nonblocked subprocess receipt in each matched
   wrapper phase. The v1 format lacks job IDs, timestamps and boot IDs;
   counts cannot identify an individual dispatch or authenticate retirement."
  [manifest receipts records observations wrapper stable?]
  (let [expected (set (map phase-name records))
        runtimes (into {} (map (juxt :worker-id :runtime)) records)
        phases (if (= :wrapper-records-matched (:status wrapper))
                 (mapv #(assess-phase observations receipts manifest
                                      (assoc % :runtime (runtimes (:worker-id %))))
                       (sort-by (juxt :clone-index :phase) (:phases wrapper))) [])
        pins (mapcat :pins phases)
        distinct? (fn [f] (= (count pins) (count (distinct (map f pins)))))
        status (cond (not stable?) :records-changed
                     (not= :wrapper-records-matched (:status wrapper)) :incomplete
                     (not (map? observations)) :incomplete
                     (not= expected (set (keys observations))) :incomplete
                     (not (every? #(= :phase-pairs-matched (:observation %)) phases)) :incomplete
                     (not (and (distinct? :id) (distinct? (juxt :init-pid :init-start-ticks)))) :incomplete
                     :else :phase-pairs-matched)]
    {:scope :retained-namespace-phase-records-only :status status :phases phases
     :directory-count (count observations)
     :job-namespace-correspondence :not-observed :historical-worker-custody :not-observed
     :confinement :not-observed :descendant-termination :not-observed
     :qualification :not-performed :authority :none}))

;; Shard v3415 adds a sidecar per pin; the original pairs remain unchanged.
(defn execution-snapshot [dir receipts]
  (try
    (let [root (.getCanonicalFile (io/file dir))
          entries (.listFiles root)
          claims (io/file root "claims")
          safe-dir? (fn [f] (and (Files/isDirectory (.toPath f) no-follow)
                                (= f (.getCanonicalFile f))))]
      (when entries
        {:bindings (into (sorted-map)
                         (for [f entries :when (re-matches #"worker-.*-custody-bindings" (.getName f))]
                           [(.getName f) (phase-snapshot f)]))
         :claims (into (sorted-map)
                       (for [{:keys [id status]} receipts :when (not= :blocked status)]
                         [id (when (and (string? id) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}" id)
                                        (safe-dir? claims) (safe-dir? (io/file claims id)))
                               (mapv #(read-body (io/file claims id %)) ["start.edn" "session.edn"]))]))}))
    (catch Exception _ nil)))

(defn- ordered? [a b]
  (and (string? a) (string? b)
       (try (not (.isAfter (java.time.Instant/parse a) (java.time.Instant/parse b)))
            (catch Exception _ false))))

(defn- dispatch-binding [dir manifest receipts claims phase wrapper native pin body]
  (let [binding (record body)
        execution (:execution binding)
        id (get-in execution [:dispatch :id])
        receipt (get receipts id)
        job (get (into {} (map (juxt :id identity)) (:jobs manifest)) id)
        digest (:inventory-sha256 manifest)
        run (.getCanonicalPath (io/file dir))
        start {:format :shard/job-start :version 1 :inventory-sha256 digest
               :id id :runtime (:runtime receipt) :worker-id (:worker-id receipt)
               :started-at (:started-at receipt) :timeout-ms (:timeout-ms job)}
        [start-body session-body] (get claims id)
        pid (:wrapper-pid binding)
        boot (:boot-id binding)
        bound (:bound-at binding)]
    (when (and binding receipt job (not= :blocked (:status receipt))
               (= #{:format :version :run-directory :clone-index :phase :pin :wrapper-pid :boot-id :bound-at :execution}
                  (set (keys binding)))
               (= :shard/namespace-execution-binding (:format binding)) (= 1 (:version binding))
               (= run (:run-directory binding)) (= pin (:pin binding))
               (= (:clone-index phase) (:clone-index binding)) (= (:phase phase) (:phase binding))
               (= (:worker-id phase) (:worker-id receipt))
               (= (:runtime job) (:runtime receipt))
               (= :subprocess (get-in manifest [:runtimes (:runtime receipt) :execution] :subprocess))
               (string? digest) (re-matches #"[0-9a-f]{64}" digest)
               (= {:kind :subprocess :run-directory run :runtime (:runtime receipt)
                   :inventory-sha256 digest :worker-id (:worker-id receipt) :dispatch start} execution)
               (= start (record start-body))
               (pid? pid) (not= pid (:owner-pid pin)) (not= pid (:watcher-pid pin))
               (= {:format :shard/job-session :version 1 :pid pid} (record session-body))
               (string? boot) (re-matches uuid-pattern boot)
               (= boot (get-in native [:process-identity :boot-id]))
               (= (:pid wrapper) (get-in native [:process-identity :pid]))
               (ordered? (:launch-requested-at wrapper) (:started-at receipt))
               (ordered? (:started-at receipt) bound) (ordered? bound (:completed-at receipt))
               (ordered? (:completed-at receipt) (:exit-observed-at wrapper)))
      {:job-id id :pin-id (:id pin) :wrapper-pid pid :boot-id boot :bound-at bound
       :init-identity [boot (:init-pid pin) (:init-start-ticks pin)]})))

(defn assess-executions
  "Join retained v3415 sidecars to exact original dispatch records and
   terminal receipts. Requires the original canonical basket path and
   corroborating native wrapper boot samples; not live custody or proof."
  [dir manifest receipts snapshots pairs wrapper native stable?]
  (let [by-id (into {} (map (juxt :id identity)) receipts)
        bindings (:bindings snapshots) claims (:claims snapshots)
        phase-key (juxt :clone-index :phase)
        wrappers (into {} (map (juxt phase-key identity)) (:phases wrapper))
        natives (into {} (map (juxt phase-key identity)) (:phases native))
        expected (set (map #(str (:directory %) "-bindings") (:phases pairs)))
        phases (if (= :phase-pairs-matched (:status pairs))
                 (mapv (fn [phase]
                         (let [entries (get bindings (str (:directory phase) "-bindings"))
                               pins (:pins phase)
                               filenames (set (map #(str (:id %) "-binding.edn") pins))
                               matches (mapv #(dispatch-binding dir manifest by-id claims phase
                                                                (wrappers (phase-key phase)) (natives (phase-key phase)) %
                                                                (get entries (str (:id %) "-binding.edn"))) pins)
                               expected-jobs (set (for [r receipts :when (and (= (:worker-id phase) (:worker-id r))
                                                                             (not= :blocked (:status r)))] (:id r)))
                               matched? (and (map? entries) (= filenames (set (keys entries)))
                                             (every? some? matches)
                                             (= expected-jobs (set (map :job-id matches)))
                                             (= (count expected-jobs) (count matches)))]
                           (merge (select-keys phase [:clone-index :phase :worker-id :directory])
                                  {:observation (if matched? :dispatch-records-matched :dispatch-record-mismatch)}
                                  (when matched? {:dispatches matches}))))
                       (:phases pairs)) [])
        dispatches (mapcat :dispatches phases)
        expected-jobs (set (map :id (remove #(= :blocked (:status %)) receipts)))
        status (cond (not stable?) :records-changed
                     (not= :phase-pairs-matched (:status pairs)) :incomplete
                     (not= :wrapper-records-matched (:status wrapper)) :incomplete
                     (not (and (map? bindings) (map? claims))) :incomplete
                     (not= expected (set (keys bindings))) :incomplete
                     (not (every? #(= :dispatch-records-matched (:observation %)) phases)) :incomplete
                     (not= expected-jobs (set (map :job-id dispatches))) :incomplete
                     (not= (count expected-jobs) (count dispatches)) :incomplete
                     (not= (count dispatches) (count (distinct (map :init-identity dispatches)))) :incomplete
                     (> (count (distinct (map :boot-id dispatches))) 1) :incomplete
                     :else :dispatch-records-matched)]
    {:scope :retained-subprocess-dispatch-records-only :status status :phases phases
     :directory-count (count bindings)
     :job-namespace-correspondence (if (= :dispatch-records-matched status) :records-matched :not-observed)
     :historical-worker-custody :not-observed :confinement :not-observed
     :descendant-termination :not-observed :qualification :not-performed :authority :none}))
