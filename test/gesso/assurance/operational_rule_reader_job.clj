(ns gesso.assurance.operational-rule-reader-job
  "Execute the reviewed original JVM rule-reader regressions in the managed job."
  (:require [clojure.test :as t]
            [gesso.assurance.operational-rule-readers :as contract]))

(defn- observe-namespace!
  ([ns-name expected] (observe-namespace! ns-name expected true))
  ([ns-name expected complete?]
   (let [ns-sym (symbol ns-name)
        _ (require ns-sym)
        vars (into {} (keep (fn [[name v]]
                             (when (:test (meta v)) [(str name) v])))
                   (ns-interns ns-sym))]
    (when-not (and (seq expected)
                   (if complete? (= expected (set (keys vars)))
                       (every? (set (keys vars)) expected)))
      (throw (ex-info "Rule-reader test inventory changed."
                      {:namespace ns-name :expected expected :actual (set (keys vars))})))
    (into {}
          (for [test-name (sort expected)]
            [(str ns-name "/" test-name)
             (binding [t/*report-counters* (ref t/*initial-report-counters*)]
               (t/test-vars [(get vars test-name)])
               @t/*report-counters*)])))))

(defn observe-tests! [inventory]
  (reduce (fn [results [ns-name expected]]
             (let [rows (observe-namespace! ns-name expected)]
               (println "Rule-reader regressions:" ns-name (count rows) "tests")
               (flush)
               (into results rows)))
           {} (sort-by key inventory)))

(defn observe-selected-tests! [inventory]
  ;; Explicit selected floors retain exact required result identities while
  ;; leaving unrelated vars in their ordinary scheduled test namespace.
  (reduce (fn [results [ns-name expected]]
            (into results (observe-namespace! ns-name expected false)))
          {} (sort-by key inventory)))

(defn execute! []
  (contract/report! (observe-tests! contract/required-tests)))
