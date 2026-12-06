(ns gesso.assurance.proof.portable-rule-job-runner
  (:require [cljs.test :as t]
            [cljs.reader :as reader]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]
            [gesso.assurance.proof.role-execution-corpus :as role]
            [gesso.choreo.machine-test]
            [gesso.choreo.realization-test]
            [gesso.choreo.reference-approval-test]
            [gesso.choreo.reference-chat-test]
            [gesso.choreo.reference-checkout-test]
            [gesso.choreo.typed-nominal-machine-boundary-test]
            [gesso.choreo.typed-nominal-transition-boundary-test]))

(derive ::reporter ::t/default)
(defmethod t/report [::reporter :end-run-tests] [summary]
  (println "GESSO_PORTABLE_JOB_SUMMARY"
           (pr-str (assoc (select-keys summary [:test :pass :fail :error]) :host :node)))
  (set! (.-exitCode js/process) (if (t/successful? summary) 0 1)))

(derive ::role-reporter ::t/default)
(def ^:private observed-tests (atom {}))
(def ^:private start-counters (atom nil))

(defmethod t/report [::role-reporter :begin-test-var] [_]
  (reset! start-counters (:report-counters (t/get-current-env))))

(defmethod t/report [::role-reporter :end-test-var] [{:keys [var]}]
  (let [{:keys [ns name]} (meta var)
        id (str ns "/" name)
        counts (merge-with - (:report-counters (t/get-current-env)) @start-counters)]
    (when (contains? @observed-tests id)
      (throw (ex-info "Duplicate role test observation." {:id id})))
    (swap! observed-tests assoc id (update counts :test inc))))

(defmethod t/report [::role-reporter :end-run-tests] [summary]
  (println "GESSO_PORTABLE_ROLE_EXECUTION"
           (pr-str {:host :node :corpus (role/observations) :tests @observed-tests}))
  (when-not (t/successful? summary) (set! (.-exitCode js/process) 1)))

(defn -main [operation-input]
  (let [rows (reader/read-string (.readFileSync (js/require "fs") operation-input "utf8"))
        operations (mapv (fn [[id source]] [id (corpus/typed-captured source)]) rows)]
    (println "GESSO_PORTABLE_SEMANTICS_CORPUS" (pr-str (into (corpus/shared-corpus-results) operations))))
  (reset! observed-tests {})
  (t/run-block
   (concat (t/run-tests-block (t/empty-env ::reporter) 'gesso.assurance.proof.jvm-cljs-semantics-test)
           (t/run-tests-block (t/empty-env ::role-reporter)
                              'gesso.choreo.machine-test 'gesso.choreo.realization-test
                              'gesso.choreo.reference-approval-test 'gesso.choreo.reference-chat-test
                              'gesso.choreo.reference-checkout-test 'gesso.choreo.typed-nominal-transition-boundary-test
                              'gesso.choreo.typed-nominal-machine-boundary-test))))

(set! *main-cli-fn* -main)
