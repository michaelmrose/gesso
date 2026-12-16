(ns gesso.assurance.example.claim-operational
  "Launcher inputs for the selected Claim Operational candidate. No host
   acquisition, independent qualification or authority."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.example.claim-deployment :as deployment]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-release-requirements :as requirements]))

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
