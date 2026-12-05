(ns gesso.assurance.example.claim-worker-observations
  "Correlate retained Shard v3397 wrapper observations. These records are
   mutable historical descriptions, not authenticated process custody."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [java.io PushbackReader StringReader]
           [java.nio.file Files LinkOption]
           [java.time Instant]))

(def ^:private observation-name #"worker-.*-(?:launch|exit)\.edn")

(defn snapshot [dir]
  (into (sorted-map)
        (for [f (.listFiles (io/file dir))
              :when (re-matches observation-name (.getName f))]
          [(.getName f)
           (when (Files/isRegularFile (.toPath f)
                                     (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
             (try (slurp f) (catch java.io.IOException _ nil)))])))

(defn- read-record [body]
  (when (string? body)
    (try
      (with-open [r (PushbackReader. (StringReader. body))]
        (let [eof (Object.)
              record (edn/read {:eof eof} r)]
          (when (and (map? record) (identical? eof (edn/read {:eof eof} r)))
            record)))
      (catch Exception _ nil))))

(def ^:private launch-keys
  #{:format :version :scope :event :run-directory :inventory-sha256
    :clone-index :phase :runtime :clone :log :launch-id :pid
    :launch-requested-at :launch-observed-at})

(defn- ordered? [a b]
  (and (string? a) (string? b)
       (try (not (.isAfter (Instant/parse a) (Instant/parse b)))
            (catch Exception _ false))))

(defn- uuid-string? [x]
  (and (string? x)
       (boolean (re-matches #"[a-f0-9]{8}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{12}" x))))

(defn- filename [{:keys [clone-index phase]} event]
  (str "worker-" clone-index "-phase-" phase "-" (name event) ".edn"))

(defn- correlate-phase [dir manifest observations record]
  (let [launch (read-record (get observations (filename record :launch)))
        exit (read-record (get observations (filename record :exit)))
        {:keys [clone-index phase clone runtime file loop-start loop-end]} record
        requested (:launch-requested-at launch)
        launched (:launch-observed-at launch)
        terminated (:exit-observed-at exit)
        valid-launch? (and (= launch-keys (set (keys launch)))
                           (= :shard/worker-observation (:format launch))
                           (= 1 (:version launch)) (= :worker-wrapper (:scope launch))
                           (= :launch (:event launch))
                           (= (.getName (io/file dir)) (:run-directory launch))
                           (= (:inventory-sha256 manifest) (:inventory-sha256 launch))
                           (= clone-index (:clone-index launch)) (= phase (:phase launch))
                           (= clone (:clone launch)) (= file (:log launch))
                           (keyword? (:runtime launch)) (= runtime (str (:runtime launch)))
                           (contains? (:runtimes manifest) (:runtime launch))
                           (uuid-string? (:launch-id launch))
                           (integer? (:pid launch)) (pos? (:pid launch))
                           (ordered? requested launched) (ordered? requested loop-start))
        valid-exit? (and (= (conj launch-keys :exit-code :exit-observed-at) (set (keys exit)))
                         (= launch (-> exit (assoc :event :launch)
                                       (dissoc :exit-code :exit-observed-at)))
                         (= :exit (:event exit)) (integer? (:exit-code exit))
                         (zero? (:exit-code exit))
                         (ordered? launched terminated) (ordered? loop-end terminated))]
    (merge (select-keys record [:clone-index :phase :worker-id :file])
           {:observation (cond (or (nil? launch) (nil? exit)) :missing-or-unreadable
                               (not valid-launch?) :launch-mismatch
                               (not valid-exit?) :exit-mismatch
                               :else :wrapper-record-matched)}
           (when (and valid-launch? valid-exit?)
             {:launch-id (:launch-id launch) :pid (:pid launch)
              :launch-requested-at requested :launch-observed-at launched
              :exit-observed-at terminated :exit-code (:exit-code exit)}))))

(defn- sequential-phases? [phases]
  (every? (fn [group]
            (let [ordered (sort-by :phase group)]
              (and (= (range (count ordered)) (map :phase ordered))
                   (every? (fn [[a b]] (ordered? (:exit-observed-at a) (:launch-requested-at b)))
                           (partition 2 1 ordered)))))
          (vals (group-by :clone-index phases))))

(defn- nonoverlapping-pids? [phases]
  ;; PID reuse is possible, but contradictory observed lifetimes are not
  ;; acceptable evidence. Request/observation bounds are conservative.
  (every? (fn [group]
            (every? (fn [[a b]] (ordered? (:exit-observed-at a) (:launch-requested-at b)))
                    (partition 2 1 (sort-by #(Instant/parse (:launch-requested-at %)) group))))
          (vals (group-by :pid phases))))

(defn assess
  "Require an exact pair for each valid indexed log phase, including idle
   wrappers. The parent supplies the independently checked terminal join.
   A match never authenticates these retained files or observes descendants."
  [source manifest dir records observations terminal-status stable?]
  (let [expected (set (mapcat #(map (partial filename %) [:launch :exit]) records))
        phases (mapv #(correlate-phase dir manifest observations %) records)
        status (cond
                 (not stable?) :records-changed
                 (not= :terminal-records-matched terminal-status) :incomplete
                 (not= expected (set (keys observations))) :incomplete
                 (not= (set (range 1 (inc (count (:clones source)))))
                       (set (map :clone-index phases))) :incomplete
                 (not (every? #(= :wrapper-record-matched (:observation %)) phases)) :incomplete
                 (not= (count phases) (count (distinct (map :launch-id phases)))) :incomplete
                 (not= (count phases) (count (distinct (map :worker-id phases)))) :incomplete
                 (not (sequential-phases? phases)) :incomplete
                 (not (nonoverlapping-pids? phases)) :incomplete
                 :else :wrapper-records-matched)]
    {:scope :retained-supervisor-wrapper-records-only :status status
     :phases phases :record-count (count observations)
     :historical-worker-custody :not-observed :descendant-termination :not-observed
     :qualification :not-performed :authority :none}))
