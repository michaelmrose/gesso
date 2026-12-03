(ns gesso.assurance.proof.operation-interface-ordering-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.operation-interface-composition :as composition]))

(deftest interaction-index-retains-all-directed-pairs-under-print-bindings
  (let [interfaces {:request/claim {:reads #{:status} :writes #{:status}}
                    :request/unclaim {:reads #{:status} :writes #{:status}}
                    :request/refresh {:reads #{:status} :writes #{:version}}}
        interactions #'composition/interactions
        expected (interactions interfaces)
        pairs (set (for [a (keys interfaces), b (keys interfaces) :when (not= a b)] [a b]))]
    (is (= 6 (count expected)))
    (is (= pairs (set (keys expected))))
    (doseq [settings [{#'*print-length* 0}
                      {#'*print-level* 0}
                      {#'*print-readably* false}
                      {#'*print-dup* true}
                      {#'*print-meta* true}
                      {#'*print-namespace-maps* false}]]
      (let [observed (with-bindings settings (interactions interfaces))]
        (is (= pairs (set (keys observed))))
        (is (= (vec expected) (vec observed)))
        (doseq [pair pairs]
          ;; Comparators also execute at lookup time, after construction.
          (is (= (get expected pair)
                 (with-bindings settings (get expected pair))))
          (is (= (get expected pair) (get observed pair))))))))
