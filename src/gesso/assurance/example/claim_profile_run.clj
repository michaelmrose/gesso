(ns gesso.assurance.example.claim-profile-run
  "Correlate a selected Claim run with Shard subprocess results. Execution
   evidence is descriptive, not a qualified control or an admission token."
  (:require [clojure.edn :as edn]
            [gesso.assurance.wire-edn :as wire]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.operational-job-observation :as operational]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.operational-acceptance-jobs :as acceptance]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.browser.artifact :as artifact]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.io PushbackReader StringReader]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]
           [java.time ZoneId]
           [java.util UUID]))

(def ^:private marker-prefix "GESSO-ASSURANCE-EXECUTION ")
(def ^:private environment-keys #{:java-runtime :java-vendor :os :arch :clojure :timezone})
(def ^:private exit-statuses #{:passed :failed})
(def ^:private terminal-statuses (into exit-statuses #{:timed-out :aborted :execution-error :blocked}))

(defn- reject! [reason & [data]]
  (throw (ex-info "Claim run evidence does not correspond to the requested execution."
                  (merge {:error/type ::invalid-run :reason reason} data))))

(defn environment []
  ;; The enclosing JVM, NOT a measurement of the complete child process,
  ;; dependency cache, native browser or model checker.
  {:java-runtime (System/getProperty "java.runtime.version")
   :java-vendor (System/getProperty "java.vendor")
   :os (System/getProperty "os.name") :arch (System/getProperty "os.arch")
   :clojure (clojure-version) :timezone (str (ZoneId/systemDefault))})

(defn- valid-environment? [env]
  (and (map? env) (= environment-keys (set (keys env)))
       (every? #(and (string? %) (not (str/blank? %))) (vals env))))

(defn- command-output! [root & args]
  (let [{:keys [exit out err]} (apply shell/sh (concat args [:dir root]))]
    (when-not (zero? exit) (reject! :command-failed {:command (vec args) :exit exit :stderr err}))
    out))

(defn revision! [root]
  ;; Match Shard's source check rather than accepting a caller's Git label.
  (let [root (.getCanonicalPath (io/file root))
        top (str/trim (command-output! root "git" "rev-parse" "--show-toplevel"))
        head (str/trim (command-output! root "git" "rev-parse" "HEAD"))
        ;; Git status can hide modifications under these index flags.
        hidden (->> (str/split (command-output! root "git" "ls-files" "-v" "-z") #"\u0000")
                    (filter #(re-find #"^[a-zS] " %)) vec)
        dirty (command-output! root "git" "-c" "core.fsmonitor=false" "status" "--porcelain=v1" "--untracked-files=all"
                               "--" "." ":(exclude).ygg" ":(exclude).ygg.lock")]
    (when (seq hidden)
      (reject! :unchecked-tracked-inputs {:root root :revision head :entries hidden}))
    (when-not (and (= root (.getCanonicalPath (io/file top)))
                   (re-matches #"[a-f0-9]{40,64}" head) (str/blank? dirty))
      (reject! :unclean-or-foreign-checkout
               {:root root :revision head :git-top top
                :git-status (subs dirty 0 (min 4096 (count dirty)))
                :git-status-truncated? (> (count dirty) 4096)}))
    head))

(defn artifact-required? [plan]
  (boolean (some :artifact-required? (get-in plan [:selection :jobs]))))

(defn- browser-manifest []
  (entrypoint/compile-browser-assembly! (boot/browser-declaration)))

(defn- observe-artifact! [root path]
  (let [root (.getCanonicalFile (io/file root))
        file (io/file root path)
        receipt (io/file (build/receipt-path (str file)))]
    ;; Require ordinary files at the selected lexical locations, not symlink
    ;; aliases (including a symlinked parent directory).
    (doseq [f [file receipt]]
      (when-not (and (= f (.getCanonicalFile f))
                     (Files/isRegularFile (.toPath f) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
        (reject! :unsafe-or-missing-artifact {:path (str f)})))
    {:path path :receipt (build/verify-generated-artifact! (browser-manifest) (str file))}))

(defn binding-fingerprint [binding]
  ;; Receipt recognition fixes the symbolic entrypoint to the canonical
  ;; bootstrap symbol. Encode only that validated field as a string for
  ;; the closed semantic identity encoder; retain the original receipt.
  (let [receipt (get-in binding [:artifact-binding :receipt])
        interface (if (:artifact-binding binding)
                    (do (when-not (build/receipt? receipt)
                          (reject! :invalid-or-missing-artifact-binding))
                        (update-in binding [:artifact-binding :receipt :stamp :bootstrap-entrypoint] str))
                    binding)]
    (:fingerprint (subject/describe-subject
                   {:kind :application :id (:application-id binding) :interface interface}))))

(defn- bind-verified-run!
  ;; Internal construction only: callers validate the original plan and
  ;; receipt before reaching this point. No validation result escapes the
  ;; current observation or substitutes for the next checkout recheck.
  [plan run-id revision env receipt]
  (when-not (and (string? run-id) (re-matches #"[a-f0-9]{8}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{12}" run-id)
                 (string? revision) (re-matches #"[a-f0-9]{40,64}" revision)
                 (valid-environment? env))
    (reject! :invalid-run-identity))
  (let [binding {:run-id run-id :revision revision :environment env
                 :plan-fingerprint (:plan-fingerprint plan)
                 :application-id (get-in plan [:selection :application-id])
                 :source-fingerprint (get-in plan [:selection :source-fingerprint])
                 :operational-source-fingerprint (get-in plan [:selection :source-inventory :fingerprint])
                 :profile-fingerprint (get-in plan [:selection :profile-fingerprint])
                 :job-inventory-fingerprint (jobs/inventory-fingerprint (jobs/jobs))
                 :artifact-binding (when receipt {:path (get-in plan [:request :artifact-path]) :receipt receipt})}
        binding (cond-> binding
                  (get-in plan [:selection :operational-supplement])
                  (assoc :operational-job-fingerprint
                         (get-in plan [:selection :operational-supplement :original :fingerprint])
                         :operational-inventory-fingerprint
                         (get-in plan [:selection :operational-supplement :original :operational-fingerprint])))
        digest (binding-fingerprint binding)]
    {:format :gesso.assurance/run :version 1 :plan plan
     :binding (assoc binding :run-fingerprint digest)}))

(defn bind-run!
  "Reconstruct a run from a trusted receipt descriptor; bind-checkout!
   observes the actual files before dispatch. This is not build attestation."
  ([plan run-id revision env] (bind-run! plan run-id revision env nil))
  ([plan run-id revision env receipt]
   (selection/require-current! plan)
   (when-not (if (artifact-required? plan)
               (and (build/receipt? receipt) (= (:stamp receipt) (artifact/stamp (browser-manifest))))
               (nil? receipt))
     (reject! :invalid-or-missing-artifact-binding))
   (bind-verified-run! plan run-id revision env receipt)))

(defn bind-checkout! [plan run-id root]
  ;; Validate the plan before interpreting the checkout-relative path.
  ;; observe-artifact! verifies the original manifest, receipt and bytes;
  ;; do not rederive the same loaded declarations in bind-run! afterwards.
  (selection/require-current! plan)
  (let [revision (revision! root)
        receipt (when (artifact-required? plan)
                  (:receipt (observe-artifact! root (get-in plan [:request :artifact-path]))))]
    (bind-verified-run! plan run-id revision (environment) receipt)))

(defn- require-run! [{:keys [plan binding] :as run}]
  (when-not (= run (bind-run! plan (:run-id binding) (:revision binding) (:environment binding)
                                   (get-in binding [:artifact-binding :receipt])))
    (reject! :stale-or-altered-run))
  run)

(defn- request-for [run job-id]
  {:request (get-in run [:plan :request]) :binding (:binding run) :job-id job-id})

(defn shard-config! [run root]
  (require-run! run)
  (update (selection/shard-config! (:plan run) root) :jobs
          (fn [jobs]
            (mapv (fn [job]
                    (let [id (get-in job [:unit :profile-job-id])]
                      (-> job
                          (assoc :command ["clojure" "-M" "-m" "gesso.assurance.example.claim-profile-run"
                                           "job" (wire/encode (request-for run id))])
                          ;; Preserve Shard's short tmpdir treatment for browser jobs.
                          (cond-> (= :chromium (:gate job)) (assoc :gate :browser:integration))
                          (assoc-in [:unit :run-fingerprint] (get-in run [:binding :run-fingerprint]))))) jobs))))

(defn- read-one! [text]
  (with-open [r (PushbackReader. (StringReader. text))]
    (let [end (Object.) opts {:eof end} v (edn/read opts r)]
      (when (or (identical? end v) (not (identical? end (edn/read opts r))))
        (reject! :expected-one-edn-form))
      v)))

(defn- verify-observation! [binding root]
  (let [observed {:revision (revision! root) :environment (environment)}]
    (when-not (= observed (select-keys binding [:revision :environment]))
      (reject! :worker-observation-mismatch {:observed observed}))
    (when-let [{:keys [path] :as expected} (:artifact-binding binding)]
      (when-not (= expected (observe-artifact! root path))
        (reject! :worker-artifact-mismatch {:path path})))
    observed))

(defn observe-managed-workspaces!
  "Check retained native mounts and the bound Git/artifact observations.
   A current match cannot establish which historical worker used them."
  [binding source]
  (managed/observe-retained-workspaces! source #(verify-observation! binding %)))

(defn- execution-command! [{:keys [id command]} prepared?]
  (if (and prepared? (= :claim-job/browser-framework id))
    ;; Preserve the same advanced build and browser gate, but leave
    ;; repository integrity to the managed supervisor.
    (do (when-not (= ["bb" "test:browser:integration"] command)
          (reject! :unrecognized-prepared-support-command))
        ["bb" "script/gesso_test.clj" "gate:prepared" "browser:integration"])
    command))

(defn- verify-job-observation! [binding root job-id shard-id phase]
  (try
    (verify-observation! binding root)
    (catch clojure.lang.ExceptionInfo cause
      (throw (ex-info (.getMessage cause)
                      (assoc (ex-data cause) :job-id job-id
                             :shard-job-id shard-id :phase phase)
                      cause)))))

(defn- execute-job*
  "Run only the original selected command. Check the wrapper JVM and clean
   Git source on both sides of execution; emit one exit observation. The
   Shard supervisor, not this marker, owns process termination and status."
  [{:keys [request binding job-id] :as input} root shard-id prepared?]
  (let [plan (selection/freeze! request)
        run (bind-run! plan (:run-id binding) (:revision binding) (:environment binding)
                                   (get-in binding [:artifact-binding :receipt]))
        job (first (filter #(= job-id (:id %)) (get-in plan [:selection :jobs])))]
    (when-not (and job (= input (request-for run job-id))
                   (= shard-id (str (namespace job-id) "-" (name job-id))))
      (reject! :wrong-job-request))
    (verify-job-observation! binding root job-id shard-id :before-child)
    (let [command (execution-command! job prepared?)
          builder (doto (ProcessBuilder. ^java.util.List command)
                    (.directory (io/file root)) (.inheritIO))
          _ (.put (.environment builder) controls/context-variable
                  (wire/encode {:binding binding :job-id job-id}))
          process (try (.start builder)
                       (catch java.io.IOException cause
                         ;; No child exit occurred. Retain the exact selected
                         ;; invocation for diagnosis; do not emit an exit marker.
                         (throw (ex-info "Selected Claim child could not be launched."
                                         {:error/type ::invalid-run :reason :child-launch-failed
                                          :job-id job-id :shard-job-id shard-id
                                          :command command :binding binding}
                                         cause))))
          exit (.waitFor process)]
      (verify-job-observation! binding root job-id shard-id :after-child)
      {:format :gesso.assurance/job-exit :version 1 :binding binding
       :job-id job-id :shard-job-id shard-id :exit-code exit})))

(defn execute-job!
  "Standalone execution does not establish invocation-level preflight."
  [input root shard-id]
  (execute-job* input root shard-id false))

(def preflight-commit-environment "GESSO_SHARD_PREFLIGHT_COMMIT")

(defn execute-prepared-job!
  "Require the managed coordinator's preflight commit binding before the
   existing worker checks or child launch. This environment value is a
   trusted supervisor premise, not proof that integrity actually ran."
  [input root shard-id preflight-commit]
  (when-not (and (string? preflight-commit)
                 (re-matches #"(?:[a-f0-9]{40}|[a-f0-9]{64})" preflight-commit)
                 (= preflight-commit (get-in input [:binding :revision])))
    (reject! :missing-or-foreign-preflight-binding))
  (execute-job* input root shard-id true))

(defn managed-inventory!
  "Project the frozen, checkout-bound selection into Shard's project
   inventory wire shape. The supervisor must admit the prepared entrypoint
   explicitly; this function does not perform or attest project preflight."
  [run root]
  (require-run! run)
  (let [root (.getCanonicalPath (io/file root))]
    (verify-observation! (:binding run) root)
    (let [config (shard-config! run root)
          inventory (-> config
                        (select-keys [:runtimes :jobs])
                        (update :jobs (fn [rows]
                                        (mapv #(assoc-in % [:command 4] "prepared-job") rows))))]
      (verify-observation! (:binding run) root)
      inventory)))

(defn- expected-inventory [run root]
  (-> (shard-config! run root) (dissoc :version) (update :jobs #(vec (sort-by :id %)))))

(defn- inventory-sha256 [inventory]
  ;; Shard canonical EDN wire digest (one trailing newline). Diagnostic
  ;; print bindings must not alter either key ordering or wire identity.
  (wire/with-print-settings
    (letfn [(stable [v]
              (cond
                (map? v) (into (sorted-map-by #(compare (pr-str %1) (pr-str %2)))
                               (map (fn [[k x]] [k (stable x)])) v)
                (set? v) (into (sorted-set-by #(compare (pr-str %1) (pr-str %2))) (map stable v))
                (vector? v) (mapv stable v)
                :else v))]
      (.formatHex (HexFormat/of)
                  (.digest (MessageDigest/getInstance "SHA-256")
                           (.getBytes (str (pr-str (stable inventory)) "\n") StandardCharsets/UTF_8))))))

(defn compare-managed-manifest!
  "Check the exact selected jobs against a supervisor's enumeration. The
   current managed Shard publishes v2 even with default timeouts. Initially
   admit only unchanged hard deadlines and disabled soft timeouts. This is
   inventory correspondence, not execution or a trusted collection receipt."
  [run root manifest]
  (let [root (.getCanonicalPath (io/file root))
        inventory (-> (managed-inventory! run root)
                      (assoc :project-root root)
                      (update :jobs #(vec (sort-by :id %))))
        timeout-policy {:format :shard/timeout-policy :version 1 :options {}
                        :jobs (into {} (map (fn [{:keys [id timeout-ms]}]
                                             [id {:hard-timeout-ms timeout-ms :soft-state :disabled
                                                  :soft-deadline-ms nil}])) (:jobs inventory))}
        expected (assoc inventory :timeout-policy timeout-policy)
        offered (select-keys manifest [:project-root :runtimes :jobs :timeout-policy])
        expected-ids (set (map :id (:jobs inventory)))
        offered-ids (set (map :id (:jobs manifest)))]
    (when-not (and (= :shard/jobs (:format manifest)) (= 2 (:version manifest))
                   (= expected offered)
                   (= (:inventory-sha256 manifest) (inventory-sha256 expected)))
      (reject! :wrong-managed-manifest
               {:missing-job-ids (set/difference expected-ids offered-ids)
                :unexpected-job-ids (set/difference offered-ids expected-ids)}))
    {:status :inventory-matched :binding (:binding run)
     :inventory-sha256 (:inventory-sha256 manifest)
     :selected-job-ids (set (map #(get-in % [:unit :profile-job-id]) (:jobs inventory)))
     :required-strict-job-ids (get-in run [:plan :selection :required-job-ids])
     :required-operational-job-ids (when-let [supplement (get-in run [:plan :selection :operational-supplement])]
                                     (into (:selected-job-ids supplement) (:missing-job-ids supplement)))
     :execution :not-observed :qualification :not-performed
     :authority :none :certificate :not-issued}))

(defn correlate!
  "Compare the original request against a standalone or managed Shard manifest, raw
   terminal results and wrapper exit markers grouped by job ID. The caller
   must obtain the manifest/results from Shard's validated run directory;
   this check is not authentication of arbitrary supplied EDN."
  [run root manifest receipts markers]
  (require-run! run)
  (let [managed? (= 2 (:version manifest))
        _ (when managed? (compare-managed-manifest! run root manifest))
        inventory (if managed? manifest (expected-inventory run root))
        jobs (into {} (map (juxt :id identity)) (:jobs inventory))
        digest (:inventory-sha256 manifest)
        ids (set (keys jobs))]
    (when-not (or managed?
                  (and (= :shard/jobs (:format manifest)) (= 1 (:version manifest))
                       (= inventory (select-keys manifest [:project-root :runtimes :jobs]))
                       (= digest (inventory-sha256 inventory))))
      (reject! :wrong-manifest))
    (when-not (and (vector? receipts) (every? map? receipts) (map? markers)
                   (every? vector? (vals markers)))
      (reject! :malformed-receipts))
    (let [counts (frequencies (map :id receipts))
          duplicates (into #{} (keep (fn [[id n]] (when (> n 1) id))) counts)
          by-id (into {} (map (juxt :id identity)) receipts)]
      (when (seq duplicates) (reject! :duplicate-receipts {:ids duplicates}))
      (when-not (set/subset? (into (set (keys by-id)) (keys markers)) ids)
        (reject! :unexpected-job))
      (let [rows (into {}
                       (map (fn [[id job]]
                              (let [r (by-id id) observations (get markers id [])
                                    expected {:format :gesso.assurance/job-exit :version 1
                                              :binding (:binding run) :job-id (get-in job [:unit :profile-job-id])
                                              :shard-job-id id :exit-code (:exit-code r)}]
                                (when (> (count observations) 1) (reject! :duplicate-job-observation {:id id}))
                                (when (and r (not (and (= :shard/job-result (:format r)) (= 1 (:version r))
                                                      (= digest (:inventory-sha256 r)) (= (:runtime job) (:runtime r))
                                                      (= (str "logs/" id ".log") (:log r))
                                                      (terminal-statuses (:status r))
                                                      (case (:status r)
                                                        :passed (= 0 (:exit-code r))
                                                        :failed (and (integer? (:exit-code r)) (not (zero? (:exit-code r))))
                                                        (nil? (:exit-code r))))))
                                  (reject! :stale-or-invalid-receipt {:id id}))
                                (when (and (seq observations)
                                           (not (and r (exit-statuses (:status r)) (= expected (first observations)))))
                                  (reject! :stale-or-invalid-observation {:id id}))
                                [id {:receipt r :observation (first observations)
                                     :status (cond (nil? r) :missing-receipt
                                                   (and (exit-statuses (:status r)) (empty? observations)) :missing-observation
                                                   (exit-statuses (:status r)) :correlated-exit
                                                   :else :no-process-exit)}]))) jobs)
            incomplete (into #{} (keep (fn [[id row]] (when (not= :correlated-exit (:status row)) id))) rows)]
        {:format :gesso.assurance/run-correlation :version 1 :binding (:binding run)
         :jobs rows :incomplete-jobs incomplete
         :status (if (empty? incomplete) :exits-correlated :incomplete-execution)
         :qualification :not-performed :authority :none :certificate :not-issued}))))

(defn- supplemental-exits [run correlation observations collected?]
  (when-let [{:keys [original selected-job-ids missing-job-ids]}
             (get-in run [:plan :selection :operational-supplement])]
    {:scope :selected-operational-job-exits
     :fingerprint (:fingerprint original)
     :required-job-ids (into selected-job-ids missing-job-ids)
     :missing-job-ids missing-job-ids
     :jobs (into {} (map (fn [id]
                           (let [execution (get-in correlation [:jobs (str (namespace id) "-" (name id))])]
                             [id {:correlation (:status execution)
                                  :receipt-status (get-in execution [:receipt :status])
                                  :observation-report (cond
                                                        (not collected?) :not-collected
                                                        (contains? (:matched-jobs observations) id) :matched
                                                        (contains? (:mismatched-jobs observations) id) :mismatched
                                                        :else :unobserved)}])) selected-job-ids))
     :qualification :not-performed :authority :none :certificate :not-issued}))

(defn evaluate-attempt!
  "Reconstruct an attempt from its original manifest, receipts and markers.
   Low-level observation evaluation, not a collected attempt for retry.
   Inputs must come from trusted collection; this is not authentication."
  [run root {:keys [manifest receipts exit-markers control-markers operational-markers] :as input}]
  (let [correlation (correlate! run root manifest receipts exit-markers)
        observations (operational/evaluate! run correlation (get input :operational-markers {}))
        evaluated (report/evaluate-and-report! run correlation control-markers)]
    (cond-> (assoc (merge correlation evaluated) :attempt-input input :run run)
      (get-in run [:plan :selection :operational-supplement])
      (assoc :operational-exits (supplemental-exits run correlation observations (contains? input :operational-markers))
             :operational-observations (when (contains? input :operational-markers) observations)))))

(defn- selected-job-dispositions [run result required-ids]
  ;; A missing receipt does not distinguish a claimed job from a waiting
  ;; or unselected one. Keep supervisor, wrapper and application evidence
  ;; distinct; none of these descriptive rows confers release authority.
  (let [selected (into #{} (map :id) (get-in run [:plan :selection :jobs]))
        supervisor (into {} (map (juxt :id identity))
                         (get-in result [:attempt-input :supervisor-report :jobs]))]
    (into (sorted-map)
          (map (fn [id]
                 (let [shard-id (str (namespace id) "-" (name id))
                       execution (get-in result [:jobs shard-id])
                       receipt (:receipt execution)
                       selected? (contains? selected id)
                       gate (get-in result [:gate-report :job-gates id])]
                   [id (cond-> {:selected? selected?
                                :supervisor-status (if selected? (get-in supervisor [shard-id :status] :not-collected) :not-selected)
                                :receipt-status (if selected? (get receipt :status :missing) :not-selected)
                                :exit-code (:exit-code receipt)
                                :wrapper-status (if selected? (get execution :status :missing-receipt) :not-selected)}
                         (= "claim-job" (namespace id))
                         (assoc :job-gate-status (:status gate)
                                :control-statuses (into (sorted-map)
                                                        (map (fn [control]
                                                               [control (get-in result [:gate-report :gates control :status] :missing)]))
                                                        (:controls gate)))
                         (= "operational-job" (namespace id))
                         (assoc :observation-status (if selected?
                                                      (get-in result [:operational-exits :jobs id :observation-report] :not-collected)
                                                      :not-selected)))]))) required-ids)))

(defn- combined-selected-summary [run result all-passed?]
  (let [{:keys [required-job-ids controls selection-status operational-supplement]}
        (get-in run [:plan :selection])
        {:keys [original selected-job-ids]} operational-supplement
        supplemental-ids (set (keys (:jobs original)))
        required-controls (set (keys controls))
        gate-report (:gate-report result)
        observations (:operational-observations result)
        exits (:operational-exits result)
        blockers (fn [ids rows]
                   (into (sorted-map)
                         (keep (fn [id]
                                 (let [status (get-in rows [id :status] :missing)]
                                   (when-not (= :passed status) [id status])))) ids))
        claim-jobs (blockers required-job-ids (:job-gates gate-report))
        claim-controls (blockers required-controls (:gates gate-report))
        supplement-jobs
        (into (sorted-map)
              (keep (fn [id]
                      (let [row (get-in exits [:jobs id])
                            status (cond
                                     (not (contains? selected-job-ids id)) :skipped
                                     (= :failed (:receipt-status row)) :failed
                                     (not= :correlated-exit (:correlation row)) :incomplete-execution
                                     (not= :passed (:receipt-status row)) :incomplete-execution
                                     (contains? (:mismatched-jobs observations) id) :mismatched
                                     (and (= :matched (:observation-report row))
                                          (contains? (:matched-jobs observations) id)) :passed
                                     :else :unobserved)]
                        (when-not (= :passed status) [id status])))) supplemental-ids)
        expected-executions (into #{} (map #(str (namespace %) "-" (name %)))
                                  (set/union required-job-ids supplemental-ids))
        boundary-blockers
        (cond-> #{}
          (not (and all-passed? (= expected-executions (set (keys (:jobs result))))))
          (conj :incomplete-supervised-execution)
          (not= :ready-to-dispatch selection-status) (conj :incomplete-claim-selection)
          (not (and (= (:binding run) (:binding result) (:binding gate-report))
                    (= required-job-ids (:required-job-ids gate-report) (set (keys (:job-gates gate-report))))
                    (= required-controls (:required-gates gate-report) (set (keys (:gates gate-report))))
                    (= :selected-checks-passed-only (:status gate-report))))
          (conj :incomplete-claim-gates)
          (not (and (= (:binding run) (:binding observations))
                    (= (:fingerprint original) (:fingerprint observations) (:fingerprint exits))
                    (= supplemental-ids (:required-job-ids observations) (:required-job-ids exits))
                    (= supplemental-ids (:matched-jobs observations))
                    (= :descriptions-matched (:selected-status observations))))
          (conj :incomplete-supplement-observations)
          (not= :matched (get-in observations [:browser-join :status]))
          (conj :incomplete-browser-attribution))]
    {:scope :combined-selected-claim-and-operational-diagnostic
     :required-claim-jobs required-job-ids :required-claim-controls required-controls
     :required-supplement-jobs supplemental-ids
     :claim-job-blockers claim-jobs :claim-control-blockers claim-controls
     :supplement-job-blockers supplement-jobs :boundary-blockers boundary-blockers
     :supervisor {:overall (:shard-overall result) :unpublished (:shard-unpublished result)}
     :job-dispositions (selected-job-dispositions run result (set/union required-job-ids supplemental-ids))
     :recovery-diagnostics (:recovery-diagnostics observations)
     :browser-join (:browser-join observations)
     :status (if (every? empty? [claim-jobs claim-controls supplement-jobs boundary-blockers])
               :selected-checks-passed-only :blocked)
     :unqualified-capabilities (:required-capabilities original)
     :qualification :not-performed :authority :none :certificate :not-issued}))

(defn execution-summary
  "Describe selected-control success independently of the original full
   profile. Only called on the trusted collector's evaluated result."
  [run result]
  (let [{:keys [jobs observers selection-status]} (get-in run [:plan :selection])
        selected (into #{} (mapcat :controls) jobs)
        gate-report (:gate-report result)
        gates (:gates gate-report)
        all-passed? (and (= :pass (:shard-overall result))
                         (empty? (:shard-unpublished result))
                         (= :exits-correlated (:status result))
                         (seq jobs)
                         (every? #(= :passed (get-in % [:receipt :status])) (vals (:jobs result))))
        job-blockers (into #{} (keep (fn [{:keys [id lane controls scope]}]
                                       (when (and (not= :operational-supplement scope)
                                                  (or (empty? controls)
                                                      (= :unavailable (get-in observers [lane :status])))) id))) jobs)
        control-blockers (into #{} (remove #(= :passed (get-in gates [% :status]))) selected)
        supplement? (some? (get-in run [:plan :selection :operational-supplement]))
        narrow? (and (not supplement?) all-passed? (seq selected) (empty? job-blockers) (empty? control-blockers))
        strict? (and (not supplement?)
                     all-passed? (= :ready-to-dispatch selection-status)
                     (empty? (:job-blockers gate-report))
                     (= :selected-checks-passed-only (:status gate-report)))]
    (cond-> {:scope :selected-control-diagnostic
     :selected-controls selected :original-controls (:required-gates gate-report)
     :unselected-controls (set/difference (:required-gates gate-report) selected)
     :job-blockers job-blockers :control-blockers control-blockers
     :required-job-blockers (:job-blockers gate-report)
     :observer-blockers (into (sorted-map) (remove (fn [[_ row]] (= :available (:status row)))) observers)
     :narrow-status (if narrow? :passed :blocked)
     :strict-status (if strict? :passed :blocked)
     :qualification :not-performed :authority :none :certificate :not-issued}
      supplement? (assoc :combined-selected (combined-selected-summary run result all-passed?)
                         :operational-supplement-status
                         (case (get-in result [:operational-observations :selected-status])
                           :descriptions-matched :selected-observations-matched
                           :incomplete-or-mismatched :incomplete-or-mismatched
                           :observation-reports-not-collected)))))

(defn dispatch-exit-code [mode result]
  (if (= :passed (get-in result [:execution-summary
                                (case mode "dispatch" :strict-status
                                           "dispatch-narrow" :narrow-status)])) 0 1))

(defn read-file!
  "Read exactly one EDN form from a regular assurance input file."
  [f]
  (when-not (Files/isRegularFile (.toPath (io/file f)) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
    (reject! :unsafe-run-file {:file (str f)}))
  (read-one! (slurp f)))

(defn- report-descriptor! [manifest report]
  (when-not (and (= :shard/report (:format report)) (= 1 (:version report))
                 (= (:inventory-sha256 manifest) (:inventory-sha256 report))
                 (keyword? (:overall report)) (vector? (:unpublished report))
                 (vector? (:jobs report)) (every? map? (:jobs report)))
    (reject! :wrong-report))
  (select-keys report [:format :version :inventory-sha256 :overall :unpublished :jobs]))

(defn- shard-report! [root dir manifest]
  (let [{:keys [exit out err]} (shell/sh "shard" "report" (.getPath dir) "--edn" :dir root)]
    (when-not (#{0 1} exit) (reject! :shard-report-rejected {:exit exit :stderr err}))
    (let [report (report-descriptor! manifest (read-one! out))]
      (when-not (= (zero? exit) (= :pass (:overall report)))
        (reject! :wrong-report))
      report)))

(defn- verify-report-rows! [inventory report receipts]
  (let [jobs (into {} (map (juxt :id identity)) (:jobs inventory))
        report-rows (into {} (map (juxt :id identity)) (:jobs report))
        receipt-rows (into {} (map (juxt :id identity)) receipts)]
    (when-not (and (= (count (:jobs report)) (count report-rows))
                   (= (set (keys jobs)) (set (keys report-rows)))
                   (= (count receipts) (count receipt-rows))
                   (every? (fn [[id row]]
                             (and (= (:runtime (jobs id)) (:runtime row))
                                  (keyword? (:status row))
                                  (if (terminal-statuses (:status row))
                                    (let [receipt (receipt-rows id)]
                                      (and receipt
                                           (= (select-keys row [:status :runtime :worker-id :log :started-at :completed-at :duration-ms])
                                              (select-keys receipt [:status :runtime :worker-id :log :started-at :completed-at :duration-ms]))
                                           (or (not (contains? row :exit-code))
                                               (= (:exit-code row) (:exit-code receipt)))))
                                    (not (contains? receipt-rows id))))) report-rows))
      (reject! :report-receipt-mismatch))
    ;; A successful supervisor report may not leave an unpublished job,
    ;; nonterminal row or unsuccessful receipt behind. An unsuccessful
    ;; report remains diagnostic even if all visible jobs passed.
    (when (and (= :pass (:overall report))
               (not (and (empty? (:unpublished report))
                         (every? #(= :passed (:status %)) (vals report-rows))
                         (= (set (keys jobs)) (set (keys receipt-rows))))))
      (reject! :inconsistent-successful-report))))

(defn evaluate-collected-attempt!
  "Reconstruct the full stopped-run diagnostic, including the supervisor
   disposition and observed collection boundary. Trusted input, not proof
   that a stored report or checkout observation is authentic."
  [run root {:keys [manifest receipts supervisor-report collection-boundary managed-source] :as input}]
  (let [managed? (= 2 (:version manifest))]
    (when-not (and (= (cond-> #{:manifest :receipts :exit-markers :control-markers
                               :supervisor-report :collection-boundary}
                         managed? (conj :managed-source)
                         (or (get-in run [:plan :selection :operational-supplement])
                             (contains? input :operational-markers)) (conj :operational-markers))
                       (set (keys input)))
                   (= #{:origin :workspace :worker-termination} (set (keys collection-boundary)))
                   (= :rechecked (:origin collection-boundary))
                   (if managed? (= :not-observed (:workspace collection-boundary))
                     (#{:rechecked :not-observed} (:workspace collection-boundary)))
                   (= :trusted-stopped-run-premise (:worker-termination collection-boundary)))
      (reject! :missing-or-invalid-collection-boundary))
    (require-run! run)
    (let [supervisor (report-descriptor! manifest supervisor-report)
          _ (when-not (= supervisor supervisor-report) (reject! :wrong-report))
          _ (verify-report-rows! (if managed? manifest (expected-inventory run root)) supervisor receipts)
          _ (when managed?
              (managed/verify-source! (:binding run) (.getCanonicalPath (io/file root)) manifest managed-source)
              (managed/verify-dispositions! manifest managed-source supervisor receipts))
          result (cond-> (assoc (evaluate-attempt! run root input)
                        :shard-overall (:overall supervisor)
                        :shard-unpublished (:unpublished supervisor)
                        :collection-boundary collection-boundary)
                   managed? (assoc :managed-source managed-source))]
      (assoc result :execution-summary (execution-summary run result)))))

(defn managed-execution-matched?
  "Consume the already recollected attempt, not a detached green summary.
   The collector has checked exact commands and current checkout; this is
   execution coverage, not historical custody or release applicability."
  [assessment]
  (try
    (let [{:keys [binding origin collection-evidence]} assessment
          candidate (:candidate-evidence assessment)
          attempt (:collected-attempt candidate)
          {:keys [run attempt-input gate-report]} attempt
          {:keys [manifest receipts exit-markers control-markers operational-markers
                  supervisor-report managed-source collection-boundary]} attempt-input
          selected (get-in run [:plan :selection])
          original-controls (:controls (profile/describe!))
          ids (set/union jobs/required-job-ids acceptance/required-job-ids)
          shard-id #(str (namespace %) "-" (name %))
          shard-ids (set (map shard-id ids))
          raw-by-id (into {} (map (juxt :id identity)) receipts)
          control-rows (group-by :control-id (mapcat val control-markers))
          owners (into {} (for [job (jobs/jobs) id (:controls job)] [id (:id job)]))
          summary (:execution-summary attempt)
          combined (:combined-selected summary)
          operational-ids (conj acceptance/required-job-ids :claim-job/browser-framework)]
      (and (= :managed-recollected (:status collection-evidence))
           (= 2 (:version manifest)) (= :shard/jobs (:format manifest))
           (= origin (:project-root manifest))
           (= managed-source (:managed-source attempt) (:managed-source collection-evidence)
              (get-in candidate [:supervisor :managed-source]))
           (= collection-boundary (:collection-boundary attempt) (:collection-boundary candidate)
              (:boundary collection-evidence)
              {:origin :rechecked :workspace :not-observed :worker-termination :trusted-stopped-run-premise})
           (= binding (:binding candidate) (:binding attempt) (:binding run) (:binding gate-report))
           (= :ready-to-dispatch (:selection-status selected))
           (= jobs/required-job-ids (:selected-job-ids selected) (:required-job-ids selected))
           (= acceptance/required-job-ids (get-in selected [:operational-supplement :selected-job-ids]))
           (= #{} (get-in selected [:operational-supplement :missing-job-ids]))
           (= (set (keys original-controls)) (set (keys (:controls selected))))
           (= jobs/required-lanes (set (keys (:observers selected))))
           (every? #(= :available (:status %)) (vals (:observers selected)))
           (= 18 (count ids) (count (:jobs manifest)) (count receipts) (count (:jobs selected)))
           (= ids (set (map :id (:jobs selected)))
              (set (map #(get-in % [:unit :profile-job-id]) (:jobs manifest))))
           (= shard-ids (set (map :id (:jobs manifest))) (set (keys raw-by-id))
              (set (keys exit-markers)) (set (keys (:jobs attempt))) (set (keys control-markers)))
           (= (:inventory-sha256 manifest)
              (inventory-sha256 (select-keys manifest [:project-root :runtimes :jobs :timeout-policy])))
           (= managed-source (managed/verify-source! binding origin manifest managed-source))
           (do (verify-report-rows! manifest supervisor-report receipts)
               (managed/verify-dispositions! manifest managed-source supervisor-report receipts) true)
           (= :pass (:overall supervisor-report) (:shard-overall attempt) (get-in candidate [:supervisor :overall]))
           (= [] (:unpublished supervisor-report) (:shard-unpublished attempt) (get-in candidate [:supervisor :unpublished]))
           (= :exits-correlated (:status attempt)) (= #{} (:incomplete-jobs attempt))
           (every? (fn [{:keys [id runtime unit]}]
                     (let [receipt (raw-by-id id)
                           expected {:format :gesso.assurance/job-exit :version 1 :binding binding
                                     :job-id (:profile-job-id unit) :shard-job-id id :exit-code 0}]
                       (and (= (:run-fingerprint binding) (:run-fingerprint unit))
                            (= :shard/job-result (:format receipt)) (= 1 (:version receipt))
                            (= runtime (:runtime receipt)) (= :passed (:status receipt)) (= 0 (:exit-code receipt))
                            (= (:inventory-sha256 manifest) (:inventory-sha256 receipt))
                            (= (str "logs/" id ".log") (:log receipt))
                            (= [expected] (get exit-markers id))
                            (= {:receipt receipt :observation expected :status :correlated-exit}
                               (get-in attempt [:jobs id]))))) (:jobs manifest))
           (= gate-report (:profile candidate))
           (= :selected-checks-passed-only (:status gate-report))
           (= 21 (count original-controls) (count control-rows))
           (= (set (keys original-controls)) (:required-gates gate-report)
              (set (keys (:gates gate-report))) (set (keys control-rows)))
           (every? (fn [[id rows]]
                     (let [row (first rows) owner (owners id) gate (get-in gate-report [:gates id])]
                       (and (= 1 (count rows)) (= owner (:job-id row))
                            (= binding (:binding row))
                            (= [row] (filterv #(= id (:control-id %)) (get control-markers (shard-id owner))))
                            (= row (:observation gate)) (= :passed (:status gate))
                            (= :observed-match (:control-status gate))))) control-rows)
           (= jobs/required-job-ids (:required-job-ids gate-report) (set (keys (:job-gates gate-report))))
           (every? #(= :passed (:status %)) (vals (:job-gates gate-report)))
           (= (set (map shard-id operational-ids)) (set (keys operational-markers)))
           (every? (fn [id]
                     (let [rows (get operational-markers (shard-id id)) row (first rows)]
                       (and (= 1 (count rows)) (map? (:reports row))
                            (= row (operational/observation {:binding binding :job-id id} id (:reports row)))))) operational-ids)
           (= acceptance/required-job-ids (get-in attempt [:operational-observations :matched-jobs])
              (set (keys (get-in attempt [:operational-exits :jobs]))))
           (= :matched (get-in combined [:browser-join :status]))
           (= summary (:execution-summary candidate) (execution-summary run attempt))
           (= :selected-checks-passed-only (:status combined))
           (every? #(= {} (get combined %)) [:claim-job-blockers :claim-control-blockers :supplement-job-blockers])
           (= #{} (:boundary-blockers combined))))
    (catch Exception _ false)))

(defn- basket-receipts! [dir expected-ids]
  (mapv (fn [f]
          (let [r (read-file! f)]
            (when-not (and (expected-ids (:id r)) (= (.getName f) (str (:id r) ".edn")))
              (reject! :unexpected-job {:file (str f)}))
            r))
        (sort-by #(.getName %)
                 (filter #(str/ends-with? (.getName %) ".edn")
                         (.listFiles (io/file dir "results"))))))

(defn- basket-observations! [dir receipts]
  (into {} (map (fn [{:keys [id log]}]
                  (when-not (= log (str "logs/" id ".log")) (reject! :wrong-log))
                  (let [f (io/file dir log)]
                    (when-not (Files/isRegularFile (.toPath f) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                      (reject! :unsafe-run-file {:file (str f)}))
                    (with-open [reader (io/reader f)]
                      [id (reduce (fn [acc line]
                                    (cond
                                      (str/starts-with? line marker-prefix)
                                      (update acc :exits conj (read-one! (subs line (count marker-prefix))))
                                      (str/starts-with? line controls/marker-prefix)
                                      (update acc :controls conj (read-one! (subs line (count controls/marker-prefix))))
                                      (str/starts-with? line operational/marker-prefix)
                                      (update acc :operational conj (read-one! (subs line (count operational/marker-prefix))))
                                      :else acc)) {:exits [] :controls [] :operational []} (line-seq reader))]))) receipts)))

(defn- collect-run!
  "Use Shard's own report validation first. Exit 1 is a valid unsuccessful
   report; other exits do not authorize interpretation of its raw results.
   Require a stable report across collection; the operator must still stop
   workers first. This is not a filesystem snapshot or process ownership test."
  [run root run-dir workspace]
  (require-run! run)
  (verify-observation! (:binding run) root)
  (when workspace (verify-observation! (:binding run) workspace))
  (let [dir (.getCanonicalFile (io/file run-dir))
        manifest (read-file! (io/file dir "jobs.edn"))
        managed? (= 2 (:version manifest))
        source (when managed? (read-file! (io/file dir "source.edn")))
        _ (when managed?
            (managed/verify-source! (:binding run) (.getCanonicalPath (io/file root)) manifest source)
            (when-not (and (nil? workspace) (= (str dir) (managed/basket-path (.getCanonicalPath (io/file root)) source)))
              (reject! :wrong-managed-basket))
            (compare-managed-manifest! run root manifest))
        report (shard-report! root dir manifest)
        inventory (if managed? manifest (expected-inventory run root))
        expected-ids (set (map :id (:jobs inventory)))
        receipts (basket-receipts! dir expected-ids)
        _ (verify-report-rows! inventory report receipts)
        observations (basket-observations! dir receipts)
        markers (into {} (map (fn [[id row]] [id (:exits row)])) observations)
        control-markers (into {} (map (fn [[id row]] [id (:controls row)])) observations)
        operational-markers (into {} (keep (fn [[id row]]
                                              (when (seq (:operational row)) [id (:operational row)]))) observations)
        _ (when-not (and (= manifest (read-file! (io/file dir "jobs.edn")))
                         (= report (shard-report! root dir manifest))
                         (or (not managed?) (= source (read-file! (io/file dir "source.edn")))))
            (reject! :report-changed-during-collection))
        ;; The supervisor report does not bind application log markers or
        ;; every receipt field. Reacquire both evidence inventories as well.
        _ (when-not (= receipts (basket-receipts! dir expected-ids))
            (reject! :receipts-changed-during-collection))
        _ (when-not (= observations (basket-observations! dir receipts))
            (reject! :observations-changed-during-collection))
        result (evaluate-collected-attempt!
                run root (cond-> {:manifest manifest :receipts receipts
                          :exit-markers markers :control-markers control-markers
                          :supervisor-report report
                          :collection-boundary {:origin :rechecked
                                                :workspace (if workspace :rechecked :not-observed)
                                                :worker-termination :trusted-stopped-run-premise}}
                           managed? (assoc :managed-source source)
                           (or (seq operational-markers) (get-in run [:plan :selection :operational-supplement]))
                           (assoc :operational-markers operational-markers)))]
    (verify-observation! (:binding run) root)
    (when workspace (verify-observation! (:binding run) workspace))
    result))

(defn collect! [run root run-dir]
  (collect-run! run root run-dir nil))

(defn- process! [root argv]
  (let [exit (.waitFor (.start (doto (ProcessBuilder. ^java.util.List argv)
                                 (.directory (io/file root)) (.inheritIO))))]
    (when-not (zero? exit) (reject! :dispatch-failed {:argv argv :exit exit}))))

(defn dispatch!
  "Standalone Shard dispatch in an operator-provided clean checkout. Run
   ordinary Gesso integrity once on the origin before enumeration; do not
   impersonate the managed Shard/Ygg preflight or provision clones here.
   Run basket and worker checkout must be independent of the origin."
  [run root workspace run-dir]
  (require-run! run)
  (let [root (.getCanonicalPath (io/file root))
        workspace (.getCanonicalPath (io/file workspace))
        run-dir (.getCanonicalPath (io/file run-dir))
        paths (mapv #(.toPath (io/file %)) [root workspace run-dir])
        verify-checkouts! (fn []
                            (verify-observation! (:binding run) root)
                            (verify-observation! (:binding run) workspace))]
    (when (some true? (for [a (range 3) b (range 3) :when (not= a b)]
                        (.startsWith (paths a) (paths b))))
      (reject! :overlapping-dispatch-paths))
    (when (.exists (io/file run-dir)) (reject! :existing-run-directory))
    (verify-checkouts!)
    (let [config (shard-config! run root)
          tmp (Files/createTempFile "gesso-assurance-config-" ".edn" (make-array FileAttribute 0))]
      (try
        (process! root ["bb" "script/gesso_test.clj" "preflight"])
        (verify-checkouts!)
        (spit (.toFile tmp) (wire/encode config))
        (process! root ["shard" "enumerate" (str tmp) run-dir])
        (verify-checkouts!)
        (doseq [lane (sort (keys (:runtimes config)))]
          (process! root ["shard" "worker" run-dir workspace (name lane)])
          (verify-checkouts!))
        (collect-run! run root run-dir workspace)
        (finally (Files/deleteIfExists tmp))))))

(defn- report-job-refusal! [mode input shard-id cause]
  ;; Diagnostics only. Never emit the execution marker or claim a child exit
  ;; on refusal. Shard captures stderr even if JVM scratch is later destroyed.
  ;; Allowlist fields rather than dumping a full binding or command payload.
  (binding [*out* *err*]
    (println (str "GESSO-ASSURANCE-REFUSAL "
                  (wire/encode
                   (merge {:mode mode :job-id (:job-id input) :shard-job-id shard-id}
                          (select-keys (ex-data cause)
                                       [:error/type :error/kind :reason :phase :root
                                        :revision :git-top :git-status :git-status-truncated?
                                        :path :observed])))))
    (flush)))

(defn -main [& [mode arg extra fourth & trailing]]
  (when (or (seq trailing) (and fourth (not (#{"dispatch" "dispatch-narrow"} mode)))) (reject! :usage))
  (let [root (.getCanonicalPath (io/file "."))]
    (wire/with-print-settings
      (case mode
        "bind" (do (when (or (nil? arg) extra) (reject! :usage))
                   (prn (bind-checkout! (read-file! arg) (str (UUID/randomUUID)) root)))
        "config" (do (when (or (nil? arg) extra) (reject! :usage))
                     (let [run (require-run! (read-file! arg))]
                       (verify-observation! (:binding run) root)
                       (prn (shard-config! run root))))
        "managed-inventory" (do (when (or (nil? arg) extra) (reject! :usage))
                                (prn (managed-inventory! (read-file! arg) root)))
        "managed-manifest" (do (when-not (and arg extra) (reject! :usage))
                               (prn (compare-managed-manifest! (read-file! arg) root (read-file! extra))))
        ("dispatch" "dispatch-narrow")
        (do (when-not (and arg extra fourth) (reject! :usage))
            (let [result (dispatch! (read-file! arg) root extra fourth)]
              (prn result) (flush)
              (when-not (zero? (dispatch-exit-code mode result)) (System/exit 1))))
        "collect" (do (when-not (and arg extra) (reject! :usage))
                      (prn (collect! (read-file! arg) root extra)))
        ("job" "prepared-job")
        (do (when (or (nil? arg) extra) (reject! :usage))
            (let [input (read-one! arg)
                  shard-id (System/getenv "SHARD_JOB_ID")
                  observation (try
                                (if (= "prepared-job" mode)
                                  (execute-prepared-job! input root shard-id (System/getenv preflight-commit-environment))
                                  (execute-job! input root shard-id))
                                (catch clojure.lang.ExceptionInfo cause
                                  (report-job-refusal! mode input shard-id cause)
                                  (throw cause)))]
                    (println (str marker-prefix (pr-str observation))) (flush)
                    (System/exit (:exit-code observation))))
        (reject! :usage)))))
