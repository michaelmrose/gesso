(ns gesso.assurance.proof.portable-rule-job-runner
  (:require [cljs.test :as t]
            [cljs.reader :as reader]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]))

(derive ::reporter ::t/default)
(defmethod t/report [::reporter :end-run-tests] [summary]
  (println "GESSO_PORTABLE_JOB_SUMMARY"
           (pr-str (assoc (select-keys summary [:test :pass :fail :error]) :host :node)))
  (set! (.-exitCode js/process) (if (t/successful? summary) 0 1)))

(defn -main [operation-input]
  (let [rows (reader/read-string (.readFileSync (js/require "fs") operation-input "utf8"))
        operations (mapv (fn [[id source]] [id (corpus/typed-captured source)]) rows)]
    (println "GESSO_PORTABLE_SEMANTICS_CORPUS" (pr-str (into (corpus/shared-corpus-results) operations))))
  (t/run-tests (t/empty-env ::reporter) 'gesso.assurance.proof.jvm-cljs-semantics-test))

(set! *main-cli-fn* -main)
