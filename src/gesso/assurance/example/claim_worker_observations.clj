(ns gesso.assurance.example.claim-worker-observations
  "Correlate retained Shard v3397 wrapper observations. These records are
   mutable historical descriptions, not authenticated process custody."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [java.io PushbackReader StringReader]
           [java.nio.file Files LinkOption]
           [java.time Instant]))

(def ^:private observation-name #"worker-.*-(?:launch|exit)\.edn")

(defn- snapshot-matching [dir pattern]
  (into (sorted-map)
        (for [f (.listFiles (io/file dir))
              :when (re-matches pattern (.getName f))]
          [(.getName f)
           (when (Files/isRegularFile (.toPath f)
                                     (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
             (try (slurp f) (catch java.io.IOException _ nil)))])))

(defn snapshot [dir]
  (snapshot-matching dir observation-name))

(defn native-snapshot [dir]
  (snapshot-matching dir #"worker-.*-native-.*\.edn"))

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

(defn- correlate-phase [source dir manifest observations record]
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
                           ;; The project preflight precedes provisioning and every
                           ;; wrapper launch, including idle phases.
                           (ordered? (get-in source [:preflight :completed-at]) requested)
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
        phases (mapv #(correlate-phase source dir manifest observations %) records)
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

;; Shard v3399 adds separate records without changing the v3397 envelope.
(def ^:private native-events [:native-launch-observation :native-retirement-observation])
(def ^:private boundary-keys
  [:clone-index :phase :runtime :clone :run-directory :inventory-sha256
   :launch-id :pid :launch-requested-at :launch-observed-at :exit-code :exit-observed-at])

(defn- native-envelope? [record wrapper event]
  (= (dissoc record :sample)
     (merge (select-keys wrapper boundary-keys)
            {:format :shard/native-wrapper-observation :version 1
             :event event :scope :wrapper-boundary-samples})))

(defn- identity? [x]
  (and (map? x) (= #{:device :inode} (set (keys x)))
       (integer? (:device x)) (integer? (:inode x)) (not (zero? (:inode x)))))

(defn- mount-namespace? [x]
  (and (string? x) (boolean (re-matches #"mnt:\[\d+\]" x))))

(defn- mount-entry? [path entry]
  (and (map? entry) (= #{:mount-id :device :root :mountpoint :filesystem :source} (set (keys entry)))
       (every? string? (vals entry)) (= path (:mountpoint entry))
       (re-matches #"\d+" (:mount-id entry)) (re-matches #"\d+:\d+" (:device entry))))

(defn- workspace? [path x]
  (and (map? x) (= #{:status :observed-at :path :identity :mount-namespace :exact-mounts} (set (keys x)))
       (= :observed (:status x)) (= path (:path x)) (identity? (:identity x))
       (mount-namespace? (:mount-namespace x)) (vector? (:exact-mounts x))
       (every? #(mount-entry? path %) (:exact-mounts x))))

(defn- workspace-key [x]
  (select-keys x [:path :identity :mount-namespace :exact-mounts]))

(defn- assigned-mount [clone workspace]
  (let [mounts (:exact-mounts workspace)]
    (cond (empty? mounts) :not-observed
          (and (= 1 (count mounts)) (= "zfs" (:filesystem (first mounts)))
               (= (:dataset clone) (:source (first mounts))) (= "/" (:root (first mounts)))) :record-matched
          :else :mismatch)))

(defn- native-phase [wrappers native record]
  (let [launch (read-record (get wrappers (filename record :launch)))
        exit (read-record (get wrappers (filename record :exit)))
        [l r] (map #(read-record (get native (filename record %))) native-events)
        sample (:sample l)
        before (:before sample) after (:after sample) process (:process sample)
        retired (:sample r) workspace (:workspace retired)
        clone (:clone record) path (:mountpoint clone)
        process-id (when (map? process) (select-keys process [:boot-id :pid :start-ticks]))
        times [(:observed-at before) (:launch-requested-at launch) (:launch-observed-at launch)
               (:observed-at process) (:observed-at after) (:exit-observed-at exit) (:observed-at workspace)]
        matches? (and (map? sample) (map? retired) (map? process)
                      (every? #(workspace? path %) [before after workspace])
                      (= (workspace-key before) (workspace-key after) (workspace-key workspace))
                      (= #{:before :after :process :workspace-correspondence :cwd-correspondence
                           :zfs-guid :confinement} (set (keys sample)))
                      (= #{:workspace :workspace-correspondence :zfs-guid :descendant-termination}
                         (set (keys retired)))
                      (= :matched (:workspace-correspondence sample) (:cwd-correspondence sample)
                         (:workspace-correspondence retired))
                      (= :not-observed (:zfs-guid sample) (:confinement sample)
                         (:zfs-guid retired) (:descendant-termination retired))
                      (= #{:status :observed-at :pid :boot-id :start-ticks :mount-namespace :cwd :cwd-identity}
                         (set (keys process)))
                      (= :observed (:status process)) (= (:pid launch) (:pid process))
                      (uuid-string? (:boot-id process)) (integer? (:start-ticks process)) (pos? (:start-ticks process))
                      (= path (:cwd process)) (= (:identity after) (:cwd-identity process))
                      (= (:mount-namespace after) (:mount-namespace process))
                      (every? (fn [[a b]] (ordered? a b)) (partition 2 1 times)))
        mount (when matches? (assigned-mount clone after))]
    (merge (select-keys record [:clone-index :phase :worker-id :file])
           {:observation (cond (or (nil? l) (nil? r)) :missing-or-unreadable
                               (not (and (native-envelope? l launch (first native-events))
                                         (native-envelope? r exit (second native-events)))) :envelope-mismatch
                               (not matches?) :sample-mismatch-or-unavailable
                               (not= :record-matched mount) :assigned-mount-unmatched
                               :else :boundary-record-matched)
            :assigned-mount mount}
           (when matches?
             {:process-identity process-id :workspace (workspace-key after)
              :before-at (first times) :retired-at (last times)}))))

(defn- native-handoffs? [phases]
  (and (= (count phases) (count (distinct (map :process-identity phases))))
       (= 1 (count (distinct (map #(get-in % [:process-identity :boot-id]) phases))))
       (= 1 (count (distinct (map #(get-in % [:workspace :mount-namespace]) phases))))
       (every? (fn [group]
                 (and (apply = (map :workspace group))
                      (every? (fn [[a b]] (ordered? (:retired-at a) (:before-at b)))
                              (partition 2 1 (sort-by :phase group)))))
               (vals (group-by :clone-index phases)))))

(defn assess-native
  "Correlate native boundary records with the already checked wrapper join.
   Recompute sample correspondence, never infer historical custody or GUID
   qualification from retained descriptions, even when every field matches."
  [records wrappers observations wrapper stable?]
  (let [expected (set (mapcat #(map (partial filename %) native-events) records))
        phases (if (= :wrapper-records-matched (:status wrapper))
                 (mapv #(native-phase wrappers observations %) records) [])
        status (cond (not stable?) :records-changed
                     (not= :wrapper-records-matched (:status wrapper)) :incomplete
                     (not= expected (set (keys observations))) :incomplete
                     (not (every? #(= :boundary-record-matched (:observation %)) phases)) :incomplete
                     (not (native-handoffs? phases)) :incomplete
                     :else :boundary-records-matched)]
    {:scope :retained-native-wrapper-boundary-records-only :status status
     :phases phases :record-count (count observations)
     :historical-worker-custody :not-observed :zfs-guid :not-observed
     :confinement :not-observed :descendant-termination :not-observed
     :qualification :not-performed :authority :none}))

;; Shard v3401 retains read-only ZFS GUID queries separately from native
;; workspace samples. A matching record is not an authenticated query.
(def ^:private zfs-events [:zfs-launch-observation :zfs-retirement-observation])

(defn zfs-snapshot [dir]
  (snapshot-matching dir #"worker-.*-zfs-.*\.edn"))

(defn- guid? [x]
  (and (string? x) (boolean (re-matches #"[1-9][0-9]{0,19}" x))
       (try (do (Long/parseUnsignedLong x) true)
            (catch NumberFormatException _ false))))

(defn- zfs-envelope? [record wrapper event]
  (= (dissoc record :sample)
     (merge (select-keys wrapper boundary-keys)
            {:format :shard/zfs-wrapper-observation :version 1
             :event event :scope :dataset-boundary-samples})))

(defn- zfs-sample? [clone anchor sample]
  (let [{:keys [dataset guid mountpoint]} clone
        before (:before sample) after (:after sample)]
    (and (map? sample)
         (= #{:status :reason :dataset :expected-guid :observed-guid :before :after :observed-at}
            (set (keys sample)))
         (= :matched (:status sample)) (= :assigned-guid-matched (:reason sample))
         (string? dataset) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9_.:-]*(/[A-Za-z0-9][A-Za-z0-9_.:-]*)*" dataset))
         (= dataset (:dataset sample)) (guid? guid)
         (= guid (:expected-guid sample) (:observed-guid sample))
         (= anchor before)
         (workspace? mountpoint before) (workspace? mountpoint after)
         (= (workspace-key before) (workspace-key after))
         (= :record-matched (assigned-mount clone before) (assigned-mount clone after))
         (ordered? (:observed-at before) (:observed-at after))
         (ordered? (:observed-at after) (:observed-at sample)))))

(defn- zfs-phase [wrappers native observations record]
  (let [launch (read-record (get wrappers (filename record :launch)))
        exit (read-record (get wrappers (filename record :exit)))
        [nl nr] (map #(read-record (get native (filename record %))) native-events)
        [l r] (map #(read-record (get observations (filename record %))) zfs-events)
        clone (:clone record)
        before (get-in l [:sample :before]) after (get-in l [:sample :after])
        retirement (get-in r [:sample :retirement])
        matched? (and (map? (:sample l)) (map? (:sample r))
                      (= #{:before :after} (set (keys (:sample l))))
                      (= #{:retirement} (set (keys (:sample r))))
                      (zfs-sample? clone (get-in nl [:sample :before]) before)
                      (zfs-sample? clone (get-in nl [:sample :after]) after)
                      (zfs-sample? clone (get-in nr [:sample :workspace]) retirement)
                      (ordered? (:observed-at before) (:launch-requested-at launch))
                      (ordered? (:observed-at after) (:exit-observed-at exit)))]
    (merge (select-keys record [:clone-index :phase :worker-id :file])
           {:observation (cond (or (nil? l) (nil? r)) :missing-or-unreadable
                               (not (and (zfs-envelope? l launch (first zfs-events))
                                         (zfs-envelope? r exit (second zfs-events)))) :envelope-mismatch
                               (not matched?) :sample-mismatch-or-unavailable
                               :else :dataset-record-matched)}
           (when matched?
             {:dataset (:dataset clone) :guid (:guid clone)
              :before-at (get-in before [:before :observed-at])
              :retired-at (:observed-at retirement)}))))

(defn- zfs-handoffs? [phases]
  (let [groups (vals (group-by :clone-index phases))
        assignments (map first groups)]
    (and (= (count assignments) (count (distinct (map :guid assignments)))
            (count (distinct (map :dataset assignments))))
         (every? (fn [group]
                   (and (apply = (map #(select-keys % [:dataset :guid]) group))
                        (every? (fn [[a b]] (ordered? (:retired-at a) (:before-at b)))
                                (partition 2 1 (sort-by :phase group)))))
                 groups))))

(defn assess-zfs
  "Recompute GUID correspondence from the retained v3401 records. No
   matching record authenticates the query or establishes native custody."
  [records wrappers native observations native-report stable?]
  (let [expected (set (mapcat #(map (partial filename %) zfs-events) records))
        phases (if (= :boundary-records-matched (:status native-report))
                 (mapv #(zfs-phase wrappers native observations %) records) [])
        status (cond (not stable?) :records-changed
                     (not= :boundary-records-matched (:status native-report)) :incomplete
                     (not= expected (set (keys observations))) :incomplete
                     (not (every? #(= :dataset-record-matched (:observation %)) phases)) :incomplete
                     (not (zfs-handoffs? phases)) :incomplete
                     :else :dataset-records-matched)]
    {:scope :retained-zfs-dataset-boundary-records-only :status status
     :phases phases :record-count (count observations)
     :historical-worker-custody :not-observed :zfs-guid :not-observed
     :confinement :not-observed :descendant-termination :not-observed
     :qualification :not-performed :authority :none}))
