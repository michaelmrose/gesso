(ns gesso.assurance.proof.formal-formula-v1-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture]
            [gesso.assurance.proof.propositional-semantics :as reference]))

(def ^:private p fixture/p)
(def ^:private q fixture/q)
(def ^:private a [:atom p])
(def ^:private b [:atom q])

(deftest nominal-atoms-and-ordered-connectives-survive-export
  (let [encode #(fixture/reduction-example! [p q] % {p true q false})]
    (is (= "example : eval (fun i => if i = 0 then true else false) (Formula.impl (Formula.atom 0) (Formula.atom 1)) = false := rfl"
           (encode [:implies a b])))
    (is (= "example : eval (fun i => if i = 0 then true else false) (Formula.impl (Formula.atom 1) (Formula.atom 0)) = true := rfl"
           (encode [:implies b a])))
    (is (= "example : eval (fun i => if i = 0 then true else false) (Formula.conj (Formula.atom 0) (Formula.atom 1) (Tail.cons (Formula.atom 0) Tail.nil)) = false := rfl"
           (encode [:and a b a])))
    (is (= "example : eval (fun i => if i = 0 then true else false) (Formula.disj (Formula.atom 1) (Formula.atom 1) (Tail.cons (Formula.atom 0) Tail.nil)) = true := rfl"
           (encode [:or b b a])))))

(deftest invalid-source-does-not-generate-a-formal-example
  (doseq [form [[:and a] [:or] [:not a b] [:implies a] [:true a]
                (into [:or] (repeat 128 a)) [:unknown a]]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (fixture/reduction-example! [p q] form {p true}))))
  (doseq [[table valuation] [[[p p] {p true}] [[] {p true}]
                             [[p] {}] [[p] {p nil}] [[p q] {p true q false}]]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (fixture/reduction-example! table a valuation)))))

(deftest comparison-corpus-includes-all-shapes-and-both-boolean-outcomes
  (let [examples (vec (fixture/examples))]
    (is (= 52 (count examples) (count (distinct examples))))
    (is (= #{:true :false :atom :not :implies :and :or}
           (set (map first fixture/corpus))))
    (is (= examples (vec (fixture/examples))))
    (is (some #(str/ends-with? % "= true := rfl") examples))
    (is (some #(str/ends-with? % "= false := rfl") examples))
    (doseq [formula (take-last 2 fixture/corpus)]
      (is (= 127 (dec (count formula))))
      (is (= 125 (count (re-seq #"Tail.cons" (fixture/reduction-example!
                                             [p q] formula
                                             (zipmap (reference/atoms! formula) (repeat true))))))))))
