(ns gesso.assurance.operational-rule-reader-job
  "Execute the reviewed original JVM rule-reader regressions in the managed job."
  (:require [clojure.test :as t]
            [gesso.assurance.operational-rule-readers :as contract]))

(defn- observe-var! [ns-name test-name v]
  ;; Diagnostic progress only. The exact counter row remains the sole
  ;; test result; an interrupted fixture cannot acquire a completion line.
  (let [id (str ns-name "/" test-name)
        started (System/nanoTime)]
    (println "Regression observation START" id)
    (flush)
    (let [row (binding [t/*report-counters* (ref t/*initial-report-counters*)]
                (t/test-vars [v])
                @t/*report-counters*)]
      (println "Regression observation END" id "elapsed-ms"
               (quot (- (System/nanoTime) started) 1000000) (pr-str row))
      (flush)
      [id row])))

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
            (observe-var! ns-name test-name (get vars test-name)))))))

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
