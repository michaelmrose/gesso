(ns gesso.assurance.proof.portable-rule-job-runner
  (:require [cljs.test :as t]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]))

(derive ::reporter ::t/default)
(defmethod t/report [::reporter :end-run-tests] [summary]
  (println "GESSO_PORTABLE_JOB_SUMMARY"
           (pr-str (assoc (select-keys summary [:test :pass :fail :error]) :host :node)))
  (set! (.-exitCode js/process) (if (t/successful? summary) 0 1)))

(defn -main []
  (println "GESSO_PORTABLE_SEMANTICS_CORPUS" (pr-str (corpus/shared-corpus-results)))
  (t/run-tests (t/empty-env ::reporter) 'gesso.assurance.proof.jvm-cljs-semantics-test))

(set! *main-cli-fn* -main)
