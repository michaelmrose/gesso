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
