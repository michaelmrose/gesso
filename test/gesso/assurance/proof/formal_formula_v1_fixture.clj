(ns gesso.assurance.proof.formal-formula-v1-fixture
  "Generate closed Lean reduction examples from the independent v1331
   reference interpretation. Test tooling only: never a proof or admission."
  (:require [gesso.assurance.proof.propositional-semantics :as reference]))

(defn- reject! [reason]
  (throw (ex-info "Invalid formal formula comparison fixture" {:reason reason})))

(defn- formula-term [indices form]
  (letfn [(tail-term [children]
            (reduce (fn [rest child]
                      (str "(Tail.cons " (formula-term indices child) " " rest ")"))
                    "Tail.nil" (reverse children)))]
    (case (first form)
      :true "Formula.top"
      :false "Formula.bot"
      :atom (str "(Formula.atom " (get indices (second form)) ")")
      :not (str "(Formula.neg " (formula-term indices (second form)) ")")
      :implies (str "(Formula.impl " (formula-term indices (second form)) " "
                    (formula-term indices (nth form 2)) ")")
      (:and :or) (str "(Formula." (if (= :and (first form)) "conj" "disj") " "
                      (formula-term indices (second form)) " "
                      (formula-term indices (nth form 2)) " "
                      (tail-term (subvec form 3)) ")"))))

(defn reduction-example!
  "Encode one checked raw formula and exact Boolean valuation. The caller
   supplies a unique ordered nominal table, which may cover additional
   formulas in the same corpus. No atom data is interpolated as Lean code.
   Unmentioned natural IDs have false values; reference evaluation requires
   a total assignment on the support of this formula."
  [atom-table form valuation]
  (let [atoms (reference/atoms! form)
        table-set (when (vector? atom-table) (set atom-table))]
    (when-not (and table-set
                   (= (count atom-table) (count table-set))
                   (every? table-set atoms))
      (reject! :invalid-atom-table))
    (let [expected (reference/truth-at! form valuation)
          indices (zipmap atom-table (range))
          true-ids (keep-indexed (fn [id atom] (when (true? (get valuation atom)) id)) atom-table)
          valuation-term (reduce (fn [rest id] (str "if i = " id " then true else " rest))
                                 "false" (reverse true-ids))]
      (str "example : eval (fun i => " valuation-term ") "
           (formula-term indices form) " = " expected " := rfl"))))

(def p {:readers #{:result/a} :expression [:> [:read :result/a] [:literal 0]]})
(def q {:readers #{:result/b} :expression [:> [:read :result/b] [:literal 0]]})
(def ^:private a [:atom p])
(def ^:private b [:atom q])

(def corpus
  [[:true] [:false] a b [:not a] [:not b]
   [:implies a b] [:implies b a] [:implies a a]
   [:and a b] [:and b a] [:and a b a [:not b]]
   [:or a b] [:or b a] [:or b a b [:not a]]
   [:and [:implies a b] [:or a [:not b]]]
   (into [:and] (concat (repeat 126 [:true]) [a]))
   (into [:or] (concat (repeat 126 [:false]) [b]))])

(defn examples []
  (for [formula corpus
        :let [support (reference/atoms! formula)]
        valuation (distinct (for [x [false true] y [false true]]
                              (select-keys {p x q y} support)))]
    (reduction-example! [p q] formula valuation)))

(defn -main [& _]
  (print (slurp "formal/PropositionalV1.lean"))
  (println "\nopen Gesso.PropositionalV1\n")
  (doseq [line (examples)] (println line)))
