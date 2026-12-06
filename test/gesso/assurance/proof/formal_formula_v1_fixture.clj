(ns gesso.assurance.proof.formal-formula-v1-fixture
  "Generate closed Lean reduction examples from the independent v1331
   reference interpretation. Test tooling only: never a proof or admission."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.proof.propositional-rule-obligations :as obligations]
            [gesso.assurance.proof.propositional-semantics :as reference]))

(defn- reject! [reason]
  (throw (ex-info "Invalid formal formula comparison fixture" {:reason reason})))

(declare formula-term)

(defn- tail-term [indices children]
  (reduce (fn [rest child]
            (str "(Tail.cons " (formula-term indices child) " " rest ")"))
          "Tail.nil" (reverse children)))

(defn- formula-term [indices form]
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
                    (tail-term indices (subvec form 3)) ")")))

(defn- atom-indices! [atom-table forms]
  (let [atoms (mapcat reference/atoms! forms)
        table-set (when (vector? atom-table) (set atom-table))]
    (when-not (and table-set
                   (= (count atom-table) (count table-set))
                   (every? table-set atoms))
      (reject! :invalid-atom-table))
    (zipmap atom-table (range))))

(defn reduction-example!
  "Encode one checked raw formula and exact Boolean valuation. The caller
   supplies a unique ordered nominal table, which may cover additional
   formulas in the same corpus. No atom data is interpolated as Lean code.
   Unmentioned natural IDs have false values; reference evaluation requires
   a total assignment on the support of this formula."
  [atom-table form valuation]
  (let [indices (atom-indices! atom-table [form])
        expected (reference/truth-at! form valuation)
        true-ids (keep-indexed (fn [id atom] (when (true? (get valuation atom)) id)) atom-table)
        valuation-term (reduce (fn [rest id] (str "if i = " id " then true else " rest))
                               "false" (reverse true-ids))]
    (str "example : eval (fun " (if (seq true-ids) "i" "_") " => " valuation-term ") "
         (formula-term indices form) " = " expected " := rfl")))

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

(defn step-example!
  "Export a validated local rule instance as an indexed Lean constructor
   example. The reference obligation supplies the exact expected judgment;
   the candidate constructor supplies the term. No generated text is proof
   evidence until independently checked. Names are nominal table indices."
  [atom-table premise-table source]
  (let [{:keys [rule hypotheses hypothesis-order conclusion]} (obligations/instantiate! source)
        inputs (mapv hypotheses hypothesis-order)
        indices (atom-indices! atom-table (conj inputs conclusion))
        encode (partial formula-term indices)
        premise-indices (when (and (vector? premise-table)
                                   (every? qualified-keyword? premise-table)
                                   (= (count premise-table) (count (set premise-table))))
                          (zipmap premise-table (range)))
        premise-index (get premise-indices (:premise-id source))]
    (when-not (and premise-indices (or (not= :premise rule) (some? premise-index)))
      (reject! :invalid-premise-table))
    (let [env (if (= :premise rule)
                (str "(fun i => if i = " premise-index " then some "
                     (encode (:formula source)) " else none)")
                "(fun _ => none)")
          sources (if (= :premise rule) [] inputs)
          children (fn [form] (str (encode (second form)) " "
                                  (encode (nth form 2)) " "
                                  (tail-term indices (subvec form 3))))
          index-term (fn [i] (str " ⟨" i ", by decide⟩"))
          term (case rule
                 :premise (str "premise _ " premise-index " " (encode (:formula source)) " rfl")
                 :truth-introduction "truthIntroduction _"
                 :implication-reflexivity (str "implicationReflexivity _ " (encode (:formula source)))
                 :conjunction-introduction (str "conjunctionIntroduction _ " (children conclusion))
                 :conjunction-elimination (str "conjunctionElimination _ " (children (:conjunction source))
                                               (index-term (:index source)))
                 :implication-elimination (str "implicationElimination _ "
                                               (encode (:antecedent source)) " " (encode conclusion))
                 :disjunction-introduction (str "disjunctionIntroduction _ " (children conclusion)
                                               (index-term (:index source))))]
      (str "example : Step " env " [" (str/join ", " (map encode sources)) "] "
           (encode conclusion) " := @Step." term))))

(def rule-corpus
  [{:rule :premise :premise-id :premise/p :formula a}
   {:rule :premise :premise-id :premise/q :formula a}
   {:rule :truth-introduction}
   {:rule :implication-reflexivity :formula a}
   {:rule :conjunction-introduction :sources [a b a]}
   {:rule :conjunction-elimination :conjunction [:and a b a] :index 0}
   {:rule :conjunction-elimination :conjunction [:and a b a] :index 2}
   {:rule :implication-elimination :implication [:implies a b] :antecedent a}
   {:rule :disjunction-introduction :source a :disjunction [:or a b a] :index 0}
   {:rule :disjunction-introduction :source a :disjunction [:or a b a] :index 2}])

(defn step-examples []
  (map #(step-example! [p q] [:premise/p :premise/q] %) rule-corpus))

(defn write-examples! [out]
  ;; System/out can have a legacy charset even on a UTF-8 source checkout.
  (binding [*out* (io/writer out :encoding "UTF-8")]
    (print (slurp "formal/PropositionalV1.lean" :encoding "UTF-8"))
    (println "\nopen Gesso.PropositionalV1\n")
    ;; The full 127-operand reductions need more elaborator recursion than
    ;; the default. Keep the finite allowance local to each reduction, not
    ;; the model, theorem checks or mutation controls.
    (doseq [line (examples)]
      (println "set_option maxRecDepth 4096 in")
      (println line))
    (doseq [line (step-examples)] (println line))
    (flush)))

;; Test-only build mutants: remove exactly one explicit S0 constructor case.
;; A successful baseline Lean build is a prerequisite for interpreting any
;; mutant failure. These strings alone are not independent proof evidence.
(def s0-cases
  ["premise" "truthIntroduction" "implicationReflexivity"
   "conjunctionIntroduction" "conjunctionElimination"
   "implicationElimination" "disjunctionIntroduction"])

(defn omit-s0-case! [source constructor]
  (when-not (some #{constructor} s0-cases)
    (reject! :unknown-s0-case))
  (let [marker "theorem step_sound "
        start (str/index-of source marker)]
    (when-not (and start (= start (str/last-index-of source marker)))
      (reject! :invalid-s0-theorem))
    (let [prefix (subs source 0 start)
          suffix (subs source start)
          pattern (re-pattern (str "(?m)^  \\| " constructor "(?: | =>)[^\\n]*\\n"))]
      (when-not (= 1 (count (re-seq pattern suffix)))
        (reject! :invalid-s0-case))
      (str prefix (str/replace suffix pattern "")))))

(defn -main [& args]
  (cond
    (empty? args) (write-examples! System/out)
    (and (= 2 (count args)) (= "--omit-s0-case" (first args)))
    (binding [*out* (io/writer System/out :encoding "UTF-8")]
      (print (omit-s0-case! (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
                            (second args)))
      (flush))
    :else (reject! :invalid-arguments)))
