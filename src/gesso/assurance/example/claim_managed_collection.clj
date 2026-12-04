(ns gesso.assurance.example.claim-managed-collection
  "Validate the managed supervisor's descriptive source and job records.
   These checks do not authenticate the supervisor or prove worker isolation."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.time Instant]))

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

(defn verify-dispositions! [manifest report receipts]
  (let [by-id (into {} (map (juxt :id identity)) (:jobs manifest))
        rows (into {} (map (juxt :id identity)) (:jobs report))]
    (when-not (and (#{:pass :fail :incomplete} (:overall report))
                   (every? (fn [{:keys [id status start-evidence]}]
                             (or (nil? start-evidence)
                                 (and (not (#{:ready :waiting :blocked} status))
                                      (= #{:worker-id :started-at :timeout-ms} (set (keys start-evidence)))
                                      (worker? (:worker-id start-evidence))
                                      (valid-instant? (:started-at start-evidence))
                                      (= (:timeout-ms (by-id id)) (:timeout-ms start-evidence))))) (:jobs report))
                   (every? (fn [{:keys [id status worker-id started-at completed-at duration-ms]}]
                             (let [start (get-in rows [id :start-evidence])]
                               (and (worker? worker-id) (valid-instant? started-at) (valid-instant? completed-at)
                                    (not (.isAfter (Instant/parse started-at) (Instant/parse completed-at)))
                                    (integer? duration-ms) (<= 0 duration-ms)
                                    (if (= :blocked status)
                                      (nil? start)
                                      (= {:worker-id worker-id :started-at started-at
                                          :timeout-ms (:timeout-ms (by-id id))} start))))) receipts))
      (reject! :wrong-managed-disposition))))


(defn- native-row [argv]
  (try
    (let [{:keys [exit out]} (apply shell/sh argv)]
      (if (zero? exit) {:row (str/split-lines out)} {:reason :native-query-failed}))
    (catch java.io.IOException _ {:reason :native-observer-unavailable})))

(defn- observe-mount [snapshot {:keys [dataset mountpoint guid]}]
  (let [path (io/file mountpoint)]
    (cond
      (not= path (.getCanonicalFile path)) :unsafe-workspace-path
      (not (.isDirectory path)) :workspace-absent
      ;; Never interpret a recorded dataset as a command option.
      (not (re-matches #"[A-Za-z][A-Za-z0-9_./:%-]*" dataset)) :unsafe-dataset-name
      :else
      (let [zfs (native-row ["zfs" "list" "-H" "-p" "-o" "name,guid,origin,mountpoint,mounted" dataset])
            mount (native-row ["findmnt" "-n" "-r" "-o" "SOURCE,FSTYPE" "--mountpoint" mountpoint])]
        (or (:reason zfs) (:reason mount)
            (when-not (= [(str/join "\t" [dataset guid snapshot mountpoint "yes"])] (:row zfs))
              :dataset-identity-mismatch)
            (when-not (= [(str dataset " zfs")] (:row mount)) :mount-identity-mismatch)
            :matched)))))

(defn observe-retained-workspaces!
  "Observe the currently retained mounts of an already verified managed
   source, bracketing the actual checkout check with native identity reads.
   Not historical worker attribution, termination or isolation evidence."
  [source verify-checkout!]
  (let [snapshot (:ygg-snapshot source)
        rows (mapv (fn [clone]
                     (let [before (observe-mount snapshot clone)
                           result (if (= :matched before)
                                    (try
                                      (verify-checkout! (:mountpoint clone))
                                      (if (= :matched (observe-mount snapshot clone))
                                        :current-checkout-matched :mount-changed-during-check)
                                      (catch clojure.lang.ExceptionInfo _ :checkout-mismatch))
                                    before)]
                       (assoc clone :observation result))) (:clones source))]
    {:scope :retained-workspaces-current-only :snapshot snapshot :workspaces rows
     :status (if (and (seq rows) (every? #(= :current-checkout-matched (:observation %)) rows))
               :current-mounts-matched :incomplete)
     :historical-worker-custody :not-observed :qualification :not-performed :authority :none}))
