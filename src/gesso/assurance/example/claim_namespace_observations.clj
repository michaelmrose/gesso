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
        executed (filter #(and (some #{(:worker-id %)} (:worker-ids phase))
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
        runtime (some (fn [[k _]] (when (= (str k) (:runtime phase)) k)) (:runtimes manifest))
        kind (when runtime (get-in manifest [:runtimes runtime :execution] :subprocess))
        expected-pairs (case kind :subprocess (count executed) :persistent-jvm (count (:worker-ids phase)) nil)
        matched? (and valid? (some? expected-pairs) (= expected-pairs (count ids)))]
    (merge (select-keys phase [:clone-index :phase :worker-id :worker-ids :file :pid])
           {:directory directory :runtime runtime :execution-kind kind
            :expected-pairs expected-pairs :record-count (count entries)
            :observation (cond (not (map? entries)) :missing-or-unsafe-directory
                               (not valid?) :pair-mismatch
                               (nil? expected-pairs) :unsupported-execution-lane
                               (not matched?) :execution-count-mismatch
                               :else :phase-pairs-matched)}
           (when matched? {:pins pins}))))

(defn assess
  "Require one pair per nonblocked subprocess receipt, or one session pair
   per persistent worker identity (including idle). Replacement identities
   come from the checked indexed log. Pairs alone do not identify dispatches
   or authenticate retirement."
  [manifest receipts records observations wrapper stable?]
  (let [expected (set (map phase-name records))
        by-worker (into {} (map (juxt :worker-id identity)) records)
        phases (if (= :wrapper-records-matched (:status wrapper))
                 (mapv #(assess-phase observations receipts manifest
                                      (merge % (select-keys (by-worker (:worker-id %)) [:runtime :worker-ids])))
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
         :dispatches (into (sorted-map)
                           (for [f entries :when (re-matches #"worker-.*-custody-dispatches" (.getName f))]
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

(defn- persistent-session [dir manifest phase wrapper native pin body]
  (let [binding (record body)
        execution (:execution binding)
        session (:session execution)
        digest (:inventory-sha256 manifest)
        run (.getCanonicalPath (io/file dir))
        pid (:wrapper-pid binding)
        boot (:boot-id binding)]
    (when (and (map? binding) (map? execution) (map? session)
               (= #{:format :version :run-directory :clone-index :phase :pin :wrapper-pid :boot-id :bound-at :execution}
                  (set (keys binding)))
               (= :shard/namespace-execution-binding (:format binding)) (= 1 (:version binding))
               (= run (:run-directory binding)) (= pin (:pin binding))
               (= (:clone-index phase) (:clone-index binding)) (= (:phase phase) (:phase binding))
               (= #{:session-id :worker-id :runtime-fingerprint} (set (keys session)))
               (some #{(:worker-id session)} (:worker-ids phase))
               (string? (:session-id session)) (re-matches #"[0-9a-f]{32}" (:session-id session))
               (string? (:runtime-fingerprint session)) (re-matches #"[0-9a-f]{64}" (:runtime-fingerprint session))
               (string? digest) (re-matches #"[0-9a-f]{64}" digest)
               (= {:kind :persistent-jvm :run-directory run :runtime (:runtime phase)
                   :inventory-sha256 digest :worker-id (:worker-id session) :session session} execution)
               (pid? pid) (not= pid (:owner-pid pin)) (not= pid (:watcher-pid pin))
               (string? boot) (re-matches uuid-pattern boot)
               (= boot (get-in native [:process-identity :boot-id]))
               (= (:pid wrapper) (get-in native [:process-identity :pid]))
               (ordered? (:launch-requested-at wrapper) (:bound-at binding))
               (ordered? (:bound-at binding) (:exit-observed-at wrapper)))
      binding)))

(defn- persistent-dispatch [manifest receipts claims binding id body]
  (let [row (record body)
        receipt (get receipts id)
        job (some #(when (= id (:id %)) %) (:jobs manifest))
        request (:request row)
        session (get-in binding [:execution :session])
        timeout (:timeout-ms job)
        start {:format :shard/job-start :version 1 :inventory-sha256 (:inventory-sha256 manifest)
               :id id :runtime (:runtime receipt) :worker-id (:worker-id receipt)
               :started-at (:started-at receipt) :timeout-ms timeout}
        recorded (:recorded-at row)
        pin (:pin binding)]
    (when (and (map? row) (map? request) receipt job (not= :blocked (:status receipt))
               (= #{:format :version :binding :dispatch :request :recorded-at} (set (keys row)))
               (= :shard/persistent-namespace-dispatch (:format row)) (= 1 (:version row))
               (= binding (:binding row))
               (= (:runtime job) (:runtime receipt) (get-in binding [:execution :runtime]))
               (= (:worker-id receipt) (:worker-id session))
               (string? id) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}" id)
               (string? (get-in job [:unit :name]))
               (integer? timeout) (<= 1 timeout 86400000)
               (integer? (:seq request)) (pos? (:seq request)) (<= (:seq request) Long/MAX_VALUE)
               (= (merge session {:version 1 :type :run :seq (:seq request) :job-id id
                                  :namespace (get-in job [:unit :name]) :timeout-ms timeout}) request)
               (= start (:dispatch row) (record (first (get claims id))))
               (ordered? (:bound-at binding) (:started-at receipt))
               (ordered? (:started-at receipt) recorded)
               (ordered? recorded (:completed-at receipt)))
      {:job-id id :pin-id (:id pin) :session-id (:session-id session) :seq (:seq request)
       :wrapper-pid (:wrapper-pid binding) :boot-id (:boot-id binding) :bound-at (:bound-at binding)
       :recorded-at recorded :started-at (:started-at receipt) :completed-at (:completed-at receipt)
       :init-identity [(:boot-id binding) (:init-pid pin) (:init-start-ticks pin)]})))

(defn- persistent-phase [dir manifest receipts claims phase wrapper native entries dispatch-entries expected-jobs]
  (let [bindings (mapv (fn [pin]
                         (persistent-session dir manifest phase wrapper native pin
                                             (get entries (str (:id pin) "-binding.edn")))) (:pins phase))
        by-owner (group-by #(get-in % [:execution :worker-id]) bindings)
        owners (:worker-ids phase)
        sessions (mapv #(first (by-owner %)) owners)
        matches (mapv (fn [id]
                        (when-let [binding (first (by-owner (:worker-id (get receipts id))))]
                          (persistent-dispatch manifest receipts claims binding id
                                               (get dispatch-entries (str id "-dispatch.edn")))))
                      (sort expected-jobs))
        grouped (group-by :session-id matches)
        session-id #(get-in % [:execution :session :session-id])]
    (when (and (every? some? bindings) (= (set owners) (set (keys by-owner)))
               (every? #(= 1 (count %)) (vals by-owner))
               (map? dispatch-entries)
               (= (set (map #(str % "-dispatch.edn") expected-jobs)) (set (keys dispatch-entries)))
               (every? some? matches)
               (every? #(ordered? (:completed-at %) (:exit-observed-at wrapper)) matches)
               (every? (fn [rows]
                         (and (= (range 1 (inc (count rows))) (sort (map :seq rows)))
                              (every? (fn [[a b]] (ordered? (:completed-at a) (:started-at b)))
                                      (partition 2 1 (sort-by :seq rows))))) (vals grouped))
               (every? (fn [[a b]]
                         (and (ordered? (:bound-at a) (:bound-at b))
                              (seq (get grouped (session-id a)))
                              (every? #(ordered? (:completed-at %) (:bound-at b))
                                      (filter #(= (:worker-id %) (get-in a [:execution :worker-id]))
                                              (vals receipts)))))
                       (partition 2 1 sessions)))
      (cond-> {:dispatches matches :sessions (mapv (fn [b] {:session-id (session-id b)
                                                           :worker-id (get-in b [:execution :worker-id])
                                                           :pin-id (get-in b [:pin :id])
                                                           :boot-id (:boot-id b)}) sessions)
               :boot-id (:boot-id (first sessions))}
        (= 1 (count sessions)) (assoc :session-id (session-id (first sessions)))))))

(defn assess-executions
  "Join retained v3415/v3417 sidecars to original starts and terminal receipts.
   Persistent requests identify host dispatch intent, not authenticated execution.
   Requires the original basket path and corroborating native wrapper boot samples."
  [dir manifest receipts snapshots pairs wrapper native stable?]
  (let [by-id (into {} (map (juxt :id identity)) receipts)
        bindings (:bindings snapshots) claims (:claims snapshots)
        requests (:dispatches snapshots)
        phase-key (juxt :clone-index :phase)
        wrappers (into {} (map (juxt phase-key identity)) (:phases wrapper))
        natives (into {} (map (juxt phase-key identity)) (:phases native))
        expected (set (map #(str (:directory %) "-bindings") (:phases pairs)))
        expected-requests (set (map #(str (:directory %) "-dispatches") (:phases pairs)))
        persistent? (some #(= :persistent-jvm (:execution-kind %)) (:phases pairs))
        ;; Legacy v3415 subprocess baskets had no dispatch directories.
        requests-required? (or persistent? (seq requests))
        phases (if (= :phase-pairs-matched (:status pairs))
                 (mapv (fn [phase]
                         (let [entries (get bindings (str (:directory phase) "-bindings"))
                               dispatch-entries (get requests (str (:directory phase) "-dispatches"))
                               pins (:pins phase)
                               filenames (set (map #(str (:id %) "-binding.edn") pins))
                               expected-jobs (set (for [r receipts :when (and (some #{(:worker-id r)} (:worker-ids phase))
                                                                             (not= :blocked (:status r)))] (:id r)))
                               w (wrappers (phase-key phase)) n (natives (phase-key phase))
                               result (when (and (map? entries) (= filenames (set (keys entries))))
                                        (case (:execution-kind phase)
                                          :persistent-jvm
                                          (persistent-phase dir manifest by-id claims phase w n entries dispatch-entries expected-jobs)
                                          :subprocess
                                          (let [matches (mapv #(dispatch-binding dir manifest by-id claims phase w n %
                                                                                (get entries (str (:id %) "-binding.edn"))) pins)]
                                            (when (and (or (not requests-required?)
                                                           (and (map? dispatch-entries) (empty? dispatch-entries)))
                                                       (every? some? matches)
                                                       (= expected-jobs (set (map :job-id matches)))
                                                       (= (count expected-jobs) (count matches)))
                                              {:dispatches matches}))
                                          nil))]
                           (merge (select-keys phase [:clone-index :phase :worker-id :directory :execution-kind])
                                  {:observation (if result :dispatch-records-matched :dispatch-record-mismatch)}
                                  result)))
                       (:phases pairs)) [])
        dispatches (mapcat :dispatches phases)
        sessions (mapcat :sessions phases)
        expected-jobs (set (map :id (remove #(= :blocked (:status %)) receipts)))
        status (cond (not stable?) :records-changed
                     (not= :phase-pairs-matched (:status pairs)) :incomplete
                     (not= :wrapper-records-matched (:status wrapper)) :incomplete
                     (not (and (map? bindings) (map? claims) (map? requests))) :incomplete
                     (not= expected (set (keys bindings))) :incomplete
                     (and requests-required? (not= expected-requests (set (keys requests)))) :incomplete
                     (not (every? #(= :dispatch-records-matched (:observation %)) phases)) :incomplete
                     (not= expected-jobs (set (map :job-id dispatches))) :incomplete
                     (not= (count expected-jobs) (count dispatches)) :incomplete
                     (not= (count sessions) (count (distinct (map :session-id sessions)))) :incomplete
                     (> (count (distinct (concat (map :boot-id dispatches) (map :boot-id sessions)))) 1) :incomplete
                     :else :dispatch-records-matched)]
    {:scope (if persistent? :retained-execution-dispatch-records-only :retained-subprocess-dispatch-records-only)
     :status status :phases phases :directory-count (count bindings)
     :job-namespace-correspondence (if (= :dispatch-records-matched status) :records-matched :not-observed)
     :historical-worker-custody :not-observed :confinement :not-observed
     :descendant-termination :not-observed :qualification :not-performed :authority :none}))
