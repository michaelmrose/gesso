(ns gesso.assurance.example.claim-operational
  "Trusted launcher for Claim assessment, review and admission.
   The release issuer owns qualification. No host acquisition."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.example.claim-deployment :as deployment]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.wire-edn :as wire]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-database-owner :as owner]
            [gesso.assurance.operational-release-requirements :as requirements]))

(defn fresh-local-host!
  "Prepare Claim host inputs for a fresh, provisioned local store.
   The launcher supplies the original custody and isolation declarations.
   Check current identities and emptiness without creating or opening a
   database. The operator retains exclusive custody until acquisition."
  [host]
  (let [root (get-in host [:local-custody :root])]
    (when-not (and (map? host) (not (contains? host :xtdb-config))
                   (string? root) (not (str/blank? root)))
      (throw (ex-info "Expected a provisioned root and no provider override."
                      {:reason :invalid-fresh-local-host})))
    (let [log (io/file root "log")
          storage (io/file root "storage")
          configured (assoc host :xtdb-config
                            {:log [:local {:path (str log)}]
                             :storage [:local {:path (str storage)}]
                             :server {:host (java.net.InetAddress/getByName "127.0.0.1")
                                      :port 0 :read-only-port -1}})]
      (owner/prepare! configured)
      (doseq [[role directory] [[:log log] [:storage storage]]]
        (with-open [entries (java.nio.file.Files/newDirectoryStream (.toPath directory))]
          (when (.hasNext (.iterator entries))
            (throw (ex-info "Fresh Claim store contains existing data."
                            {:reason :claim-store-not-empty :directory role})))))
      configured)))

(defn startup-options!
  "Keep the bound browser path and the executor's mapped inputs together.
   The launcher owns host configuration, identity and access policy."
  [root bound policy host]
  (let [path (get-in bound [:binding :artifact-binding :path])
        origin (.getCanonicalFile (io/file root))]
    (when-not (and (get-in bound [:plan :selection :operational-supplement])
                   (selection/artifact-path? path)
                   (.startsWith (.toPath (.getCanonicalFile (io/file origin path))) (.toPath origin)))
      (throw (ex-info "Expected a checkout-local Operational artifact" {:reason :invalid-operational-artifact})))
    (when-not (and (map? host)
                   (not-any? #(contains? host %) [:executor :admission :mapped-source :initializer :artifact-path])
                   (every? #(fn? (get host %)) [:principal-fn :may-read? :may-claim? :csrf-for
                                               :authorize-request? :observe!]))
      (throw (ex-info "Invalid Claim startup inputs" {:reason :invalid-claim-host})))
    (assoc (merge host (deployment/executor-inputs! policy)) :artifact-path (str (io/file origin path)))))

(defn- marker [markers job]
  (get markers (str (namespace job) "-" (name job))))

(defn- problem [binding combined markers job]
  (let [rows (marker markers job)
        row (first rows)]
    (cond
      (empty? rows) :missing
      (not= 1 (count rows)) :ambiguous
      (not= job (:job-id row)) :wrong-job
      (not= binding (:binding row)) :wrong-binding
      (not (contains? (:required-supplement-jobs combined) job)) :unselected
      (contains? (:supplement-job-blockers combined) job) :blocked)))

(defn- evidence-inputs [current origin markers]
  (let [floor (requirements/describe!)
        combined (get-in current [:execution-summary :combined-selected])]
    (reduce
     (fn [result [kind id :as duty]]
       (let [packet (get-in floor [:packets id])
             jobs (case kind
                    :packet (:selected-observation-jobs packet)
                    :source-duty (when (= :reservation-initializer id) #{:operational-job/reservation-installed})
                    :writer-premise nil)
             issues (into {} (keep (fn [job]
                                     (when-let [why (problem (:binding current) combined markers job)]
                                       [job why]))) jobs)]
         (cond
           (= kind :writer-premise) (assoc-in result [:unresolved duty] :deployment-evidence-required)
           (seq issues) (assoc-in result [:unresolved duty] issues)
           ;; A submission row can name only one observation. Keep the full
           ;; reviewed job set with it and retain the complete attempt.
           (seq jobs)
           (let [job (first (sort jobs))]
             (-> result
                 (assoc-in [:jobs duty] jobs)
                 (assoc-in [:submitted duty] {:origin origin :observation (first (marker markers job))})))
           :else
           (let [sources (case kind
                           :packet [(:source packet)]
                           :source-duty (get-in floor [:source-duty-consumers id]))]
             (if (and (seq sources) (every? qualified-symbol? sources))
               (assoc-in result [:submitted duty] (str/join " " sources))
               (assoc-in result [:unresolved duty] :missing-source))))))
     {:submitted {} :jobs {} :unresolved {}} (:required-evidence floor))))

(defn assess-operational!
  "Use the same options for candidate preparation and later admission.
   Reconstruct the attempt before selecting any observation. References
   locate reviewed source only. Writer premises stay open."
  [root bound attempt policy host]
  (let [origin (.getCanonicalPath (io/file root))
        options (startup-options! origin bound policy host)
        current (candidate/assess! origin bound attempt options)
        markers (get-in current [:collected-attempt :attempt-input :operational-markers])
        initial (evidence-inputs current origin markers)
        assess #(requirements/assess-submission! current origin markers %)
        writers (admission/writer-submission (assess (:submitted initial)) options)
        inputs (-> initial
                   (update :submitted merge (:submitted writers))
                   (update :unresolved #(merge (apply dissoc % (keys (:submitted writers)))
                                               (:unresolved writers))))]
    (assoc inputs :options options
           :assessment (assess (:submitted inputs)))))

(defn- recovery-pair! [dir]
  (let [read! #(run/read-file! (io/file dir %))
        prior (read! "run.edn")
        previous (read! "adverse-attempt.edn")
        bound (read! "successor/run.edn")
        attempt (read! "successor/attempt.edn")
        stop (io/file dir "adverse-stopped-at.txt")
        a (:binding prior)
        b (:binding bound)]
    (when-not (and (= (read! "plan.edn") (:plan prior) (:plan bound))
                   (= previous (read! "adverse-recollected.edn"))
                   (= prior (:run previous)) (= a (:binding previous))
                   (= bound (:run attempt)) (= b (:binding attempt))
                   (not= (:run-id a) (:run-id b))
                   (not= (:run-fingerprint a) (:run-fingerprint b))
                   (= (dissoc a :run-id :run-fingerprint) (dissoc b :run-id :run-fingerprint))
                   (#{:fail :incomplete} (:shard-overall previous))
                   (= :pass (:shard-overall attempt))
                   (= :selected-checks-passed-only (get-in attempt [:execution-summary :combined-selected :status])))
      (throw (ex-info "Expected the preserved predecessor and its fresh successor"
                      {:reason :recovery-pair-mismatch})))
    (when-not (java.nio.file.Files/isRegularFile (.toPath stop)
                (into-array java.nio.file.LinkOption [java.nio.file.LinkOption/NOFOLLOW_LINKS]))
      (throw (ex-info "Missing stop observation" {:reason :invalid-stop-observation})))
    (let [stopped (str/trim (slurp stop))]
      (try (java.time.Instant/parse stopped)
           (catch java.time.format.DateTimeParseException _
             (throw (ex-info "Invalid stop observation" {:reason :invalid-stop-observation}))))
      {:bound bound :attempt attempt :previous previous :stopped-at stopped})))

(defn- retry-inputs! [root directory policy host]
  (let [origin (.getCanonicalPath (io/file root))
        dir (if (.isAbsolute (io/file directory)) (io/file directory) (io/file origin directory))
        {:keys [bound attempt] :as pair} (recovery-pair! dir)
        {:keys [options submitted unresolved]} (assess-operational! origin bound attempt policy host)]
    (when (seq unresolved)
      (throw (ex-info "Operational submission is incomplete"
                      {:reason :unresolved-retry-inputs :unresolved unresolved})))
    {:dir dir :pair pair :origin origin :options options :submitted submitted}))

(defn- require-current-pair! [dir pair]
  (when-not (= pair (recovery-pair! dir))
    (throw (ex-info "Recovery records changed during preparation" {:reason :recovery-pair-changed}))))

(defn request-retry-review!
  "Return only the unsigned v2 request for independent owner review."
  [root directory policy host]
  (let [{:keys [dir pair origin options submitted]} (retry-inputs! root directory policy host)
        {:keys [bound attempt previous stopped-at]} pair
        request (admission/request-managed-retry-custody-review!
                 origin bound attempt options submitted previous stopped-at)]
    (require-current-pair! dir pair)
    request))

(defn admit-retry!
  "Reassess the recovery directory and require the provisioned owner's
   signed decision for this exact pair. Returns a single-use admission
   only if all Operational duties pass. Does not start the host."
  [root directory policy host]
  (let [{:keys [dir pair origin options submitted]} (retry-inputs! root directory policy host)
        {:keys [bound attempt previous stopped-at]} pair]
    (require-current-pair! dir pair)
    (admission/admit-operational! origin bound attempt options submitted
                                  (custody/retry-subject previous stopped-at))))

(defn retained-report!
  "Exercise candidate preparation and recollection in the native checkout.
   No deployment policies are available here. Refuse any runtime callback
   and return only the diagnostic observations, never the live options."
  [root bound attempt]
  (let [revision (run/revision! root)
        binding (:binding bound)]
    (when-not (= revision (:revision binding))
      (throw (ex-info "Run belongs to a different checkout revision" {:reason :stale-candidate-run})))
    (when-not (and (= bound (:run attempt)) (get-in attempt [:attempt-input :managed-source]))
      (throw (ex-info "Expected this run's managed collection" {:reason :wrong-managed-attempt})))
    (let [deny (fn [& _] (throw (ex-info "Unexpected deployment effect" {:reason :runtime-effect})))
          host (zipmap [:principal-fn :may-read? :may-claim? :csrf-for :authorize-request? :observe!] (repeat deny))
          options (startup-options! root bound {:submission-mode! deny :may-disclose? deny} host)
          current (candidate/assess! root bound attempt options)
          markers (get-in current [:collected-attempt :attempt-input :operational-markers])
          origin (.getCanonicalPath (io/file root))
          inputs (evidence-inputs current origin markers)
          assessment (requirements/assess-submission! current origin
                                                       markers (:submitted inputs))
          work (:retained-workspaces current)
          records (:worker-records current)]
      {:revision revision :run-id (:run-id binding)
       :requirements (get-in current [:candidate :requirements])
       :candidate-blockers (:blockers current)
       :managed-execution-matched? (run/managed-execution-matched? assessment)
       :retained-workspaces (:status work)
       :mount-observations (frequencies (map :observation (:workspaces work)))
       :worker-records (:status records)
       :missing (:missing assessment)
       :mismatches (get-in assessment [:blockers :evidence-subject-mismatches])
       :writer-readiness :not-examined :authority :none :candidate-admission :not-issued})))

(defn -main [& args]
  (try
    (when-not (= 2 (count args))
      (throw (ex-info "Expected run.edn and attempt.edn" {:reason :usage})))
    (println (wire/encode (retained-report! "." (run/read-file! (first args)) (run/read-file! (second args)))))
    (catch Exception e
      (let [data (ex-data e)]
        (println (wire/encode {:refusal (or (:reason data) (:error/kind data) (:error/type data) :candidate-error)
                               :requirement (:candidate-requirement data)
                               :authority :none :candidate-admission :not-issued})))
      (flush)
      (throw e))
    (finally (shutdown-agents))))
