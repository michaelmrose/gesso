(ns gesso.assurance.operational-rule-reader-job
  "Execute the reviewed original JVM rule-reader regressions in the managed job."
  (:require [clojure.test :as t]
            [gesso.assurance.operational-rule-readers :as contract]))

(defn- observe-namespace! [ns-name expected]
  (let [ns-sym (symbol ns-name)
        _ (require ns-sym)
        vars (into {} (keep (fn [[name v]]
                             (when (:test (meta v)) [(str name) v])))
                   (ns-interns ns-sym))]
    (when-not (= expected (set (keys vars)))
      (throw (ex-info "Rule-reader test inventory changed."
                      {:namespace ns-name :expected expected :actual (set (keys vars))})))
    (into {}
          (for [test-name (sort expected)]
            [(str ns-name "/" test-name)
             (binding [t/*report-counters* (ref t/*initial-report-counters*)]
               (t/test-vars [(get vars test-name)])
               @t/*report-counters*)]))))

(defn observe-tests! [inventory]
  (reduce (fn [results [ns-name expected]]
             (let [rows (observe-namespace! ns-name expected)]
               (println "Rule-reader regressions:" ns-name (count rows) "tests")
               (flush)
               (into results rows)))
           {} (sort-by key inventory)))

(defn execute! []
  (contract/report! (observe-tests! contract/required-tests)))
