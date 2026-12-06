(ns gesso.assurance.operational-portable-rules-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]
            [gesso.assurance.operational-operation-rules :as operations]))

(deftest require-independent-complete-node-observations
  (let [cases (into (corpus/shared-corpus-results) (operations/results (operations/portable-cases)))
        serialized (pr-str cases)
        summary {:test 1 :pass 1 :fail 0 :error 0}
        compiled {:exit 0}
        node (fn [rows summary] {:exit 0 :out (str portable/corpus-prefix (pr-str rows) "\n"
                                                    portable/summary-prefix (pr-str (assoc summary :host :node)) "\n")})
        passing (node cases summary)
        compare! #(portable/compare! serialized summary compiled %)
        report (compare! passing)]
    ;; Synthetic process inputs exercise the comparison, not actual Node execution.
    (is (= 41 (count portable/required-typed-ids)))
    (is (= portable/required-typed-ids (set (map first (corpus/typed-admission-cases)))))
    (is (= (count cases) (:case-count report)))
    (is (portable/complete-report? report))
    (is (not (portable/complete-report? (dissoc report :node-summary))))
    (is (not (portable/complete-report? (assoc-in report [:jvm-summary :fail] 1))))
    (is (= #{portable/job-id} (:matched-jobs (jobs/review! {portable/job-id {:portable report :build-inputs (inputs/required-report :node)}}))))
    (is (= #{portable/job-id} (:mismatched-jobs (jobs/review! {portable/job-id {:portable (assoc report :hosts #{:jvm})}}))))
    (doseq [bad [{:exit 0 :out ""}
                 (assoc passing :exit 7)
                 (update passing :out str (:out passing))
                 (node cases (assoc summary :test 0))
                 (node cases (assoc summary :fail 1))
                 (node (pop cases) summary)
                 (node (assoc cases 0 (second cases)) summary)
                 (node (assoc-in cases [0 1] [:ok :different]) summary)
                 (assoc passing :out (str portable/corpus-prefix serialized " :extra\n" portable/summary-prefix (pr-str (assoc summary :host :node))))]]
      (is (thrown? clojure.lang.ExceptionInfo (compare! bad))))
    (is (= portable/required-operation-ids (set (map first (operations/portable-cases)))))
    (doseq [id (conj (into portable/required-typed-ids portable/required-operation-ids)
                      "integer/</-101/7" "overbudget" "v1349/safe-literal/minimum")]
      (let [substituted (mapv (fn [[k v]] [(if (= k id) (str "other/" k) k) v]) cases)]
        (is (thrown? clojure.lang.ExceptionInfo (portable/compare! (pr-str substituted) summary compiled (node substituted summary))))))
    (is (thrown? clojure.lang.ExceptionInfo (portable/compare! serialized (assoc summary :error 1) compiled passing)))
    (is (thrown? clojure.lang.ExceptionInfo (portable/compare! serialized summary {:exit 1} passing)))))
