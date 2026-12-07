(ns gesso.assurance.example.claim-profile-selection
  "Freeze a selected Claim profile and export Shard's existing config format.
   Planning is descriptive only; no job is executed or admitted here."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.operational-acceptance-jobs :as operational]
            [gesso.assurance.operational-inventory :as operational-inventory]
            [gesso.assurance.operational-review :as review]
            [gesso.assurance.operational-source-inventory :as source]
            [clojure.set :as set]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.writer-isolation-requirements :as writer])
  (:import [java.io PushbackReader]))

(defn- reject! [reason]
  (throw (ex-info "Invalid Claim qualification selection."
                  {:error/type ::invalid-selection :reason reason})))

(defn artifact-path?
  "The lexical checkout-relative artifact locator shared by selection and build."
  [path]
  (and (string? path) (not (str/blank? path))
       (not (.isAbsolute (io/file path)))
       (every? #(not (contains? #{"" "." ".."} %)) (str/split path #"/" -1))
       (not (str/includes? path "\\"))))

(defn freeze!
  "Request selects the versioned profile, optionally a subset of job IDs,
   a checkout-relative artifact path and reported observer availability.
   The complete original denominator is always retained."
  [request]
  (when-not (and (map? request)
                 (every? #{:profile-id :selected-job-ids :artifact-path :observers :selected-operational-job-ids} (keys request))
                 (= profile/profile-id (:profile-id request)))
    (reject! :unknown-profile-or-request-field))
  (let [ids (get request :selected-job-ids (set (map :id (jobs/jobs))))
        observers (get request :observers {})
        artifact (:artifact-path request)
        selected (jobs/selection! ids observers)
        supplemental (get request :selected-operational-job-ids #{})
        supplement? (contains? request :selected-operational-job-ids)]
    (when-not (and (set? supplemental) (set/subset? supplemental operational/required-job-ids))
      (reject! :invalid-operational-job-selection))
    (when (and (or artifact (some :artifact-required? (:jobs selected)))
               (not (artifact-path? artifact)))
      (reject! :checkout-relative-artifact-required))
    (let [request {:profile-id profile/profile-id :selected-job-ids ids
                   :observers observers :artifact-path artifact}
          original (when supplement? (operational/describe!))
          _ (when original
              (review/require-original! selected (jobs/jobs)
                                        (operational-inventory/describe!) original))
          request (cond-> request original (assoc :selected-operational-job-ids supplemental))
          ;; Retain the selected original source denominator even for a
          ;; strict-only or partial execution. Its entries are plan-bound,
          ;; not inferred from jobs that happened to execute.
          selected (cond-> (assoc selected :source-inventory (source/describe!))
                     original (assoc :operational-supplement
                                     {:original original :selected-job-ids supplemental
                                      :missing-job-ids (set/difference operational/required-job-ids supplemental)})
                     original (update :jobs into
                                      (map (fn [id]
                                             (let [{:keys [namespace lane entry command]} (get-in original [:jobs id])]
                                               {:id id :namespace namespace :lane lane :entry (or entry :test-namespace)
                                                :scope :operational-supplement :controls #{} :supporting-controls #{}
                                                :command (or command ["clojure" "-M:test" "-n" namespace])}))
                                           (sort supplemental))))
          selection (update selected :jobs
                            (fn [rows]
                              (mapv #(-> % (update :namespace str)
                                         (update :command (fn [argv] (mapv (fn [arg] (if (= :claim-artifact-path arg) artifact arg)) argv)))) rows)))
          plan {:format :gesso.assurance/selection :version 1
                :request request :selection selection :execution :not-started}
          identity (subject/describe-subject {:kind :application :id profile/profile-id :interface plan})]
      (assoc plan :plan-fingerprint (:fingerprint identity)))))

(defn require-current! [plan]
  (when-not (and (map? plan) (= plan (freeze! (:request plan))))
    (reject! :stale-or-altered-plan))
  plan)

(defn shard-config!
  "Project an unchanged plan into the existing `shard enumerate` config.
   Runtime names are scheduling identities, not observed environments. No
   Gesso preflight or worker execution is implied by enumeration."
  [plan project-root]
  (require-current! plan)
  (let [selected (get-in plan [:selection :jobs])]
    (when-not (seq selected) (reject! :empty-job-inventory))
    (when-not (and (string? project-root) (.isAbsolute (io/file project-root)))
      (reject! :absolute-project-root-required))
    {:version 1 :project-root project-root
     :runtimes (into {} (map (fn [lane] [lane {:identity (str "gesso-assurance-" (name lane) "-v1")
                                               :execution :subprocess :capabilities #{}}]))
                     (set (map :lane selected)))
     :jobs (mapv (fn [{:keys [id lane command namespace]}]
                   {:id (str (clojure.core/namespace id) "-" (name id))
                    :gate lane :runtime lane :command command
                    :unit {:type :gesso-assurance-job :name namespace :profile-job-id id
                           :plan-fingerprint (:plan-fingerprint plan)}
                    :depends-on [] :timeout-ms 1800000 :requires #{}}) selected)}))

(defn- read-one! [path]
  (with-open [reader (PushbackReader. (io/reader path))]
    (let [end (Object.) options {:eof end}
          value (edn/read options reader)]
      (when (or (identical? end value) (not (identical? end (edn/read options reader))))
        (reject! :expected-one-edn-form))
      value)))

(defn- planning-diagnostic [mode error]
  {:format :gesso.assurance/planning-diagnostic :version 1
   :command mode :status :blocked :scope :selected-claim-planning-only
   :failure (assoc (select-keys (ex-data error)
                                [:error/type :reason :at :source-requirement
                                 :source-application :source-owner :source-path
                                 :rule-path :left-type :right-type :repair
                                 :alternative :construction-error :application
                                 :missing-invariants :unexpected-invariants
                                 :mismatched-use-sites :missing-use-sites
                                 :unexpected-use-sites])
                   :message (ex-message error))
   :planning :not-completed :execution :not-started
   :qualification :not-performed
   :writer-premises (zipmap (map first (writer/specifications)) (repeat :unexamined))
   :authority :none :certificate :not-issued})

(defn -main [& [mode path & extra]]
  (try
    (when-not (and path (empty? extra) (#{"plan" "shard-config"} mode))
      (reject! :usage-plan-or-shard-config-with-edn-file))
    (let [value (read-one! path)]
      (binding [*print-length* nil *print-level* nil]
        (prn (case mode
               "plan" (freeze! value)
               "shard-config" (shard-config! value (.getCanonicalPath (io/file ".")))))))
    (catch clojure.lang.ExceptionInfo error
      ;; Preserve stdout as the plan/config channel and the original failure
      ;; as the nonzero process outcome. Never emit a plan-shaped error.
      (binding [*out* *err* *print-length* nil *print-level* nil]
        (prn (planning-diagnostic mode error)))
      (throw error))))
