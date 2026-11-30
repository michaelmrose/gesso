(ns gesso.assurance.proof.formal-derivation-v1-acceptance-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.formal-derivation-v1-acceptance :as formal]
            [gesso.assurance.proof.formal-derivation-v1-decoder-test :as fixture]
            [gesso.assurance.proof.kernel :as kernel]
            [gesso.assurance.proof.propositional-normalization-audit :as normalization]))

(defn- production [source]
  (try {:accepted? true :report (kernel/check-derivation! source)}
       (catch clojure.lang.ExceptionInfo e
         {:accepted? false :reason (:reason (ex-data e))})))

(defn- compare! [source expected]
  (let [shadow (formal/compare-subject source)
        actual (production source)]
    (is (not= :outside-fragment (:status shadow)))
    (is (= expected (:production-envelope-accepted? shadow) (:accepted? actual)))
    (is (= :none (:authority shadow)))
    (when expected
      (is (= (:open-premises shadow) (get-in actual [:report :open-premises])))
      (is (= (set (map :id (:steps source))) (:reached shadow))))))

(deftest finite-formal-shadow-compares-all-seven-rule-claims
  (let [s fixture/source a fixture/a b fixture/b]
    (compare! s true)
    ;; Every rule gets an in-fragment negative control, without repairing it.
    (doseq [[i form] [[0 b] [1 b] [2 [:false]] [3 [:implies a b]]
                      [4 b] [5 [:and a a a [:true]]] [6 b] [7 [:or a b b]]]]
      (compare! (assoc-in s [:steps i :conclusion] form) false))
    (doseq [[i refs] [[4 [:step/z :step/w]] [4 []] [4 [:step/w]]
                       [5 [:step/v :step/x :step/y :step/v]] [5 [:step/v]]
                       [6 [:step/u :step/y]] [7 []]]]
      (compare! (assoc-in s [:steps i :from] refs) false))
    (doseq [index (range 6)]
      (compare! (assoc-in s [:steps 6 :index] index) (contains? #{0 1 3} index))
      (compare! (assoc-in s [:steps 7 :index] index) (= 2 index)))
    (compare! (assoc s :goal b) false)
    (compare! (assoc-in s [:premises :premise/alias] a) false)
    (compare! (update s :steps #(into [{:id :step/dead :rule :truth-introduction :conclusion [:true]}] %)) false)
    (let [extra (assoc-in s [:variables :result/unused] {:type :integer})]
      (is (= :accepted (:status (formal/compare-subject extra))))
      (is (= :unused-variables (:reason (production extra))))
      (compare! extra false))))

(deftest production-normalization-preserves-covered-formulas
  (let [s fixture/source
        formulas (concat (vals (:premises s)) (map :conclusion (:steps s)) [(:goal s)])]
    (doseq [formula formulas]
      (let [readers (into #{} (mapcat :readers) (filter map? (tree-seq vector? rest formula)))
            ;; Atom declarations are leaves under this traversal.
            report (normalization/audit-proposition!
                    {:subject (:subject s) :variables (select-keys (:variables s) readers)
                     :proposition formula})]
        (is (= :preserved-for-all-opaque-valuations (:status report)))
        (is (pos? (:valuations-checked report)))))))

(deftest decoder-exclusions-are-not-formal-rejections
  (let [s fixture/source
        bad (assoc-in s [:steps 4 :from] [:step/w :step/a])
        outside (assoc s :goal [:atom (assoc fixture/p :expression [:>= [:read :result/a] [:literal 0]])])]
    (is (= :outside-fragment (:status (formal/compare-subject bad))))
    (is (= :unknown-or-forward-step (:reason (production bad))))
    (is (= :outside-fragment (:status (formal/compare-subject outside))))))
