(ns gesso.assurance.operational-job-observation
  "Run-bound supplemental diagnostics; trusted observer, not authentication."
  (:require [clojure.edn :as edn]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-build-inputs :as inputs]))

(def marker-prefix "GESSO-ASSURANCE-OPERATIONAL ")

(defn observation [context job-id reports]
  (when (and (= job-id (:job-id context))
             (or (jobs/required-job-ids job-id) (= inputs/framework-job-id job-id))
             (get-in context [:binding :operational-job-fingerprint]))
    {:format :gesso.assurance/operational-observation :version 1
     :binding (:binding context) :job-id job-id :reports reports}))

(defn current-context []
  (some-> (System/getenv controls/context-variable) edn/read-string))

(defn emit! [job-id reports]
  (when-let [context (current-context)]
    (when-let [row (observation context job-id reports)]
      ;; Evidence markers are single-line EDN wire records, not diagnostics.
      (binding [*print-length* nil
                *print-level* nil
                *print-readably* true
                *print-dup* false
                *print-meta* false
                *print-namespace-maps* true]
        (println (str marker-prefix (pr-str row)))
        (flush)))))

(defn- reject! [reason data]
  (throw (ex-info "Invalid supplemental Operational observation."
                  (assoc data :error/type ::invalid-observation :reason reason))))

(defn evaluate! [run correlation markers]
  (let [{:keys [selected-job-ids]} (get-in run [:plan :selection :operational-supplement])
        binding (:binding run)
        shard-id #(str (namespace %) "-" (name %))
        selected (into {} (map (juxt shard-id identity))
                       (cond-> selected-job-ids
                         (and (get-in run [:plan :selection :operational-supplement])
                              (some #(= inputs/framework-job-id (:id %)) (get-in run [:plan :selection :jobs])))
                         (conj inputs/framework-job-id)))]
    (when-not (and (= binding (:binding correlation))
                   (= :gesso.assurance/run-correlation (:format correlation))
                   (= 1 (:version correlation))
                   (map? markers) (every? vector? (vals markers)))
      (reject! :wrong-correlation {}))
    (let [reports
          (reduce-kv
           (fn [acc id rows]
             (when (and (seq rows) (not (contains? selected id)))
               (reject! :unexpected-job {:id id}))
             (when (> (count rows) 1)
               (reject! :duplicate-observation {:id id}))
             (if (seq rows)
               (let [row (first rows)
                     job-id (selected id)
                     execution (get-in correlation [:jobs id])]
                 (when-not (and (map? row)
                                (= row (observation {:binding binding :job-id job-id}
                                                    job-id (:reports row)))
                                (map? (:reports row)))
                   (reject! :wrong-observation {:id id}))
                 ;; A failed or incomplete process may have emitted a valid
                 ;; observation before termination. Never credit that report.
                 (if (and (= :correlated-exit (:status execution))
                          (= :passed (get-in execution [:receipt :status])))
                   (assoc acc job-id (:reports row)) acc))
               acc)) {} markers)]
      (when (get-in run [:plan :selection :operational-supplement])
        (let [review (jobs/review! (dissoc reports inputs/framework-job-id) binding)
              browser-reports (get reports :operational-job/claim-browser)
              join (inputs/browser-join binding
                       (when (contains? (:matched-jobs review) :operational-job/claim-browser) browser-reports)
                       (get-in reports [inputs/framework-job-id :framework-browser]))]
          (assoc review :binding binding :browser-join join
               :receipt-premise :trusted-correlated-terminal-results))))))
