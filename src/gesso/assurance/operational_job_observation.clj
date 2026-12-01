(ns gesso.assurance.operational-job-observation
  "Run-bound supplemental diagnostics; trusted observer, not authentication."
  (:require [clojure.edn :as edn]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.operational-acceptance-jobs :as jobs]))

(def marker-prefix "GESSO-ASSURANCE-OPERATIONAL ")

(defn observation [context job-id reports]
  (when (and (= job-id (:job-id context))
             (jobs/required-job-ids job-id)
             (get-in context [:binding :operational-job-fingerprint]))
    {:format :gesso.assurance/operational-observation :version 1
     :binding (:binding context) :job-id job-id :reports reports}))

(defn current-context []
  (some-> (System/getenv controls/context-variable) edn/read-string))

(defn emit! [job-id reports]
  (when-let [context (current-context)]
    (when-let [row (observation context job-id reports)]
      (binding [*print-length* nil *print-level* nil]
        (println (str marker-prefix (pr-str row)))
        (flush)))))

(defn- reject! [reason data]
  (throw (ex-info "Invalid supplemental Operational observation."
                  (assoc data :error/type ::invalid-observation :reason reason))))

(defn evaluate! [run correlation markers]
  (let [{:keys [selected-job-ids]} (get-in run [:plan :selection :operational-supplement])
        binding (:binding run)
        shard-id #(str (namespace %) "-" (name %))
        selected (into {} (map (juxt shard-id identity)) selected-job-ids)]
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
        (assoc (jobs/review! reports binding) :binding binding
               :receipt-premise :trusted-correlated-terminal-results)))))
