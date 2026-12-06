(ns gesso.assurance.proof.formal-formula-v1-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture]
            [gesso.assurance.proof.kernel :as kernel]
            [gesso.assurance.proof.propositional-semantics :as reference]
            [gesso.assurance.rule-eval :as rule-eval]))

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

(deftest seven-rule-constructors-preserve-names-order-and-indices
  (let [examples (vec (fixture/step-examples))
        [premise-p premise-q truth reflexivity intro elim-first elim-last mp or-first or-last] examples]
    (is (= 10 (count examples) (count (distinct examples))))
    (is (= #{:premise :truth-introduction :implication-reflexivity
             :conjunction-introduction :conjunction-elimination
             :implication-elimination :disjunction-introduction}
           (set (map :rule fixture/rule-corpus))))
    (is (= "example : Step (fun i => if i = 0 then some (Formula.atom 0) else none) [] (Formula.atom 0) := @Step.premise _ 0 (Formula.atom 0) rfl" premise-p))
    (is (= "example : Step (fun i => if i = 1 then some (Formula.atom 0) else none) [] (Formula.atom 0) := @Step.premise _ 1 (Formula.atom 0) rfl" premise-q))
    (is (= "example : Step (fun _ => none) [] Formula.top := @Step.truthIntroduction _" truth))
    (is (= "example : Step (fun _ => none) [] (Formula.impl (Formula.atom 0) (Formula.atom 0)) := @Step.implicationReflexivity _ (Formula.atom 0)" reflexivity))
    (is (= "example : Step (fun _ => none) [(Formula.atom 0), (Formula.atom 1), (Formula.atom 0)] (Formula.conj (Formula.atom 0) (Formula.atom 1) (Tail.cons (Formula.atom 0) Tail.nil)) := @Step.conjunctionIntroduction _ (Formula.atom 0) (Formula.atom 1) (Tail.cons (Formula.atom 0) Tail.nil)" intro))
    (is (str/ends-with? elim-first "⟨0, by decide⟩"))
    (is (= elim-last (str/replace elim-first "⟨0," "⟨2,")))
    (is (= "example : Step (fun _ => none) [(Formula.impl (Formula.atom 0) (Formula.atom 1)), (Formula.atom 0)] (Formula.atom 1) := @Step.implicationElimination _ (Formula.atom 0) (Formula.atom 1)" mp))
    (is (str/ends-with? or-first "⟨0, by decide⟩"))
    (is (= or-last (str/replace or-first "⟨0," "⟨2,")))))

(deftest malformed-rule-instances-cannot-export-constructors
  (let [encode #(fixture/step-example! [p q] [:premise/p :premise/q] %)]
    (doseq [source [{:rule :premise :premise-id :premise/missing :formula a}
                    {:rule :truth-introduction :conclusion a}
                    {:rule :implication-reflexivity :formula a :conclusion [:implies a b]}
                    {:rule :conjunction-introduction :sources [a]}
                    {:rule :conjunction-elimination :conjunction [:and a b] :index 2}
                    {:rule :implication-elimination :implication [:implies a b] :antecedent b}
                    {:rule :disjunction-introduction :source a :disjunction [:or a b] :index 1}]]
      (is (thrown? clojure.lang.ExceptionInfo (encode source)) (:rule source)))
    (doseq [names [[:premise/p :premise/p] [:p] []]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fixture/step-example! [p q] names (first fixture/rule-corpus)))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (fixture/step-example! [p] [] {:rule :conjunction-introduction :sources [a b]})))))

(deftest absent-named-premise-does-not-entail-an-opaque-atom
  ;; Executed finite semantic control for the candidate Lean theorem.
  ;; This does not establish the Step-to-Entails correspondence.
  (doseq [[declaration atom] [[p a] [q b]]]
    (let [absent (reference/enumerate-entailment! {} atom)
          present (reference/enumerate-entailment! {:premise/selected atom} atom)]
      (is (= :counterexample (:result absent)))
      (is (= {declaration false} (:valuation absent)))
      (is (false? (reference/entailment-at! {} atom (:valuation absent))))
      (is (= :entails (:result present)))
      (is (= 1 (:premise-satisfying-valuations present)))
      (is (= :none (:authority present))))))

(deftest generated-document-preserves-utf8-formal-syntax
  (let [out (java.io.ByteArrayOutputStream.)
        _ (fixture/write-examples! out)
        document (.toString out "UTF-8")
        source (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
        generated (subs document (count source))]
    (is (str/starts-with? document source))
    (is (= 52 (count (re-seq #"(?m)^example : eval " generated))))
    (is (= 52 (count (re-seq #"(?m)^set_option maxRecDepth 4096 in\nexample : eval " generated))))
    (is (some #{"example : eval (fun _ => false) Formula.top = true := rfl"}
              (fixture/examples)))
    (is (not-any? #(str/includes? % "fun i => false") (fixture/examples)))
    (is (= 10 (count (re-seq #"(?m)^example : Step " generated))))
    (is (= 2 (count (re-seq #"⟨0, by decide⟩" generated))))
    (is (= 2 (count (re-seq #"⟨2, by decide⟩" generated))))))

(deftest named-premise-witness-is-not-interchangeable-with-semantic-entailment
  (let [source {:subject {:kind :operation :id :example/premise
                          :interface {:operation :example/premise}}
                :variables {:result/a {:type :integer}}
                :premises {:premise/selected a}
                :steps [{:id :step/p :rule :premise :premise :premise/selected
                         :conclusion a}]
                :goal a}
        checked (kernel/check-derivation! source)
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    (is (= #{:premise/selected} (:open-premises checked)))
    (is (= :conditional-on-open-premises (:conclusion-status checked)))
    (is (= :none (:authority checked)))
    ;; The renamed premise still entails a semantically, but cannot witness
    ;; this rule's selected name in the executable derivation.
    (is (= :entails (:result (reference/enumerate-entailment! {:premise/other a} a))))
    (is (= :unknown-premise (rejection (assoc source :premises {:premise/other a}))))
    (is (= :unknown-premise (rejection (assoc source :premises {}))))
    (is (= :wrong-premise-conclusion (rejection (-> source
                                                      (assoc :premises {:premise/selected b})
                                                      (assoc-in [:variables :result/b] {:type :integer})))))
    (is (= :counterexample (:result (reference/enumerate-entailment! {:premise/selected b} a))))))

(deftest truth-needs-no-premise-even-in-the-presence-of-opaque-atoms
  (let [truth (reference/enumerate-entailment! {} [:true])
        false-assumption (reference/enumerate-entailment! {:premise/false [:false]} [:false])]
    (is (= :entails (:result truth)))
    (is (= 1 (:premise-satisfying-valuations truth)))
    (is (= :vacuously-entails (:result false-assumption)))
    (doseq [valuation [{p false} {p true}]]
      (is (true? (reference/entailment-at! {:premise/opaque a} [:true] valuation))))
    (doseq [formula [a b [:false]]]
      (is (= :counterexample (:result (reference/enumerate-entailment! {} formula)))))))

(deftest reflexivity-holds-without-premises-for-each-formula-shape
  (doseq [formula fixture/corpus]
    (let [goal [:implies formula formula]
          atoms (reference/atoms! formula)
          variables (into {} (for [atom atoms reader (:readers atom)]
                              [reader {:type :integer}]))
          source {:subject {:kind :operation :id :example/reflexivity
                            :interface {:operation :example/reflexivity}}
                  :variables variables :premises {}
                  :steps [{:id :step/reflex :rule :implication-reflexivity
                           :conclusion goal}]
                  :goal goal}
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! {} goal)]
      (is (= :checked-without-premises (:conclusion-status checked)))
      (is (= #{} (:open-premises checked)))
      (is (= :none (:authority checked)))
      (is (= :entails (:result finite)))
      (is (= (bit-shift-left 1 (count atoms))
             (:premise-satisfying-valuations finite))))))

(deftest reflexivity-cannot-substitute-a-different-consequent
  (let [goal [:implies a b]
        source {:subject {:kind :operation :id :example/reflexivity
                          :interface {:operation :example/reflexivity}}
                :variables {:result/a {:type :integer}
                            :result/b {:type :integer}}
                :premises {}
                :steps [{:id :step/reflex :rule :implication-reflexivity
                         :conclusion goal}]
                :goal goal}
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))
        finite (reference/enumerate-entailment! {} goal)]
    (is (= :invalid-implication-reflexivity (rejection source)))
    (is (= :counterexample (:result finite)))
    (is (= {p true q false} (:valuation finite)))
    (is (false? (reference/truth-at! goal (:valuation finite))))
    ;; Semantic equivalence is not an admitted rewriting rule.
    (let [equivalent [:implies a [:and a a]]]
      (is (= :entails (:result (reference/enumerate-entailment! {} equivalent))))
      (is (= :invalid-implication-reflexivity
             (rejection (-> source
                            (update :variables dissoc :result/b)
                            (assoc :goal equivalent)
                            (assoc-in [:steps 0 :conclusion] equivalent))))))))

(deftest conjunction-introduction-covers-every-admitted-arity
  (doseq [arity (range 2 128)]
    (let [children (vec (take arity (cycle [a b])))
          goal (into [:and] children)
          premises {:premise/p a :premise/q b}
          source {:subject {:kind :operation :id :example/conjunction
                            :interface {:operation :example/conjunction}}
                  :variables {:result/a {:type :integer}
                              :result/b {:type :integer}}
                  :premises premises
                  :steps [{:id :step/p :rule :premise :premise :premise/p :conclusion a}
                          {:id :step/q :rule :premise :premise :premise/q :conclusion b}
                          {:id :step/and :rule :conjunction-introduction
                           :from (vec (take arity (cycle [:step/p :step/q])))
                           :conclusion goal}]
                  :goal goal}
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! premises goal)]
      (is (= (set (keys premises)) (:open-premises checked)) arity)
      (is (= :conditional-on-open-premises (:conclusion-status checked)) arity)
      (is (= :none (:authority checked)) arity)
      (is (= :entails (:result finite)) arity)
      (is (= 1 (:premise-satisfying-valuations finite)) arity))))

(deftest conjunction-introduction-rejects-missing-and-reordered-children
  (let [goal [:and a [:true] b]
        premises {:premise/p a}
        source {:subject {:kind :operation :id :example/conjunction
                          :interface {:operation :example/conjunction}}
                :variables {:result/a {:type :integer}
                            :result/b {:type :integer}}
                :premises premises
                :steps [{:id :step/p :rule :premise :premise :premise/p :conclusion a}
                        {:id :step/t :rule :truth-introduction :conclusion [:true]}
                        {:id :step/and :rule :conjunction-introduction
                         :from [:step/p :step/t] :conclusion goal}]
                :goal goal}
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))
        finite (reference/enumerate-entailment! premises goal)
        valid (-> source
                  (update :variables dissoc :result/b)
                  (assoc :goal [:and a [:true]])
                  (assoc-in [:steps 2 :conclusion] [:and a [:true]]))]
    (is (= :invalid-conjunction-introduction (rejection source)))
    (is (= :counterexample (:result finite)))
    (is (= {p true q false} (:valuation finite)))
    (is (false? (reference/entailment-at! premises goal (:valuation finite))))
    (is (= :conditional-on-open-premises
           (:conclusion-status (kernel/check-derivation! valid))))
    (is (= :invalid-sources (rejection (assoc-in valid [:steps 2 :from] [:step/p]))))
    (is (= :invalid-conjunction-introduction
           (rejection (assoc-in valid [:steps 2 :from] [:step/t :step/p]))))
    (is (= :entails (:result (reference/enumerate-entailment! premises [:and [:true] a]))))))

(defn- conjunction-selection [children index goal]
  (let [conjunction (into [:and] children)]
    {:subject {:kind :operation :id :example/conjunction-selection
               :interface {:operation :example/conjunction-selection}}
     :variables {:result/a {:type :integer} :result/b {:type :integer}}
     :premises {:premise/all conjunction}
     :steps [{:id :step/all :rule :premise :premise :premise/all
              :conclusion conjunction}
             {:id :step/select :rule :conjunction-elimination
              :from [:step/all] :index index :conclusion goal}]
     :goal goal}))

(deftest conjunction-elimination-covers-boundaries-and-all-maximal-positions
  (doseq [arity (range 2 128)
          :let [children (vec (take arity (cycle [a b])))]
          index (if (= 127 arity) (range arity) [0 (dec arity)])]
    (let [goal (nth children index)
          source (conjunction-selection children index goal)
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! (:premises source) goal)]
      (is (= #{:premise/all} (:open-premises checked)) [arity index])
      (is (= :conditional-on-open-premises (:conclusion-status checked)) [arity index])
      (is (= :none (:authority checked)) [arity index])
      (is (= :entails (:result finite)) [arity index])
      (is (= 1 (:premise-satisfying-valuations finite)) [arity index]))))

(deftest conjunction-elimination-requires-exact-indexed-child
  (let [children [a b a]
        source (conjunction-selection children 0 a)
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    ;; Equal children at different valid positions are independently selectable.
    (is (= #{:premise/all}
           (:open-premises (kernel/check-derivation! (assoc-in source [:steps 1 :index] 2)))))
    (doseq [index [-1 3 0.0 nil]]
      (is (= :invalid-index (rejection (assoc-in source [:steps 1 :index] index))) index))
    (is (= :invalid-conjunction-elimination
           (rejection (assoc-in source [:steps 1 :index] 1))))
    ;; Both a and b are semantically entailed; the rule still requires the selected child.
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) b))))
    (is (= :invalid-conjunction-elimination
           (rejection (-> source (assoc :goal b) (assoc-in [:steps 1 :conclusion] b)))))
    (let [disjunction (into [:or] children)
          changed (-> source
                      (assoc-in [:premises :premise/all] disjunction)
                      (assoc-in [:steps 0 :conclusion] disjunction))]
      (is (= :expected-conjunction (rejection changed)))
      (is (= :counterexample
             (:result (reference/enumerate-entailment! (:premises changed) a)))))))

(defn- implication-application [antecedent consequent]
  (let [implication [:implies antecedent consequent]
        variables (into {} (for [atom (reference/atoms! implication)
                                 reader (:readers atom)]
                             [reader {:type :integer}]))]
    {:subject {:kind :operation :id :example/implication-application
               :interface {:operation :example/implication-application}}
     :variables variables
     :premises {:premise/implication implication :premise/antecedent antecedent}
     :steps [{:id :step/implication :rule :premise :premise :premise/implication
              :conclusion implication}
             {:id :step/antecedent :rule :premise :premise :premise/antecedent
              :conclusion antecedent}
             {:id :step/apply :rule :implication-elimination
              :from [:step/implication :step/antecedent] :conclusion consequent}]
     :goal consequent}))

(deftest implication-elimination-preserves-premises-across-formula-shapes
  (doseq [[antecedent consequent] (concat (map vector fixture/corpus (reverse fixture/corpus))
                                          (for [x [[:true] [:false]] y [[:true] [:false]]]
                                            [x y]))]
    (let [source (implication-application antecedent consequent)
          premises (:premises source)
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! premises consequent)
          support (reference/atoms! [:implies antecedent consequent])
          valuations (distinct (for [x [false true] y [false true]]
                                 (select-keys {p x q y} support)))
          satisfying (count (filter (fn [v] (every? #(reference/truth-at! % (select-keys v (reference/atoms! %)))
                                                   (vals premises)))
                                    valuations))]
      (is (= (set (keys premises)) (:open-premises checked)))
      (is (= :conditional-on-open-premises (:conclusion-status checked)))
      (is (= :none (:authority checked)))
      (is (= (if (zero? satisfying) :vacuously-entails :entails) (:result finite)))
      (is (= satisfying (:premise-satisfying-valuations finite)))
      (is (= (count valuations) (:valuations-checked finite))))))

(deftest implication-elimination-requires-exact-ordered-sources
  (let [source (implication-application a b)
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))
        equivalent [:or a a]
        wrong-antecedent (-> source
                             (assoc-in [:premises :premise/antecedent] equivalent)
                             (assoc-in [:steps 1 :conclusion] equivalent))]
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) b))))
    (is (= :invalid-implication-elimination
           (rejection (assoc-in source [:steps 2 :from] [:step/antecedent :step/implication]))))
    (is (= :invalid-sources
           (rejection (assoc-in source [:steps 2 :from] [:step/implication]))))
    (is (= :unknown-or-forward-step
           (rejection (assoc-in source [:steps 2 :from] [:step/implication :step/apply]))))
    ;; Semantic entailment cannot authorize a different antecedent or conclusion.
    (is (= :entails (:result (reference/enumerate-entailment! (:premises wrong-antecedent) b))))
    (is (= :invalid-implication-elimination (rejection wrong-antecedent)))
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) a))))
    (is (= :invalid-implication-elimination
           (rejection (-> source (assoc :goal a) (assoc-in [:steps 2 :conclusion] a)))))
    ;; Neither of the original sources independently entails the consequent.
    (doseq [premise [:premise/implication :premise/antecedent]]
      (let [premises (select-keys (:premises source) [premise])
            finite (reference/enumerate-entailment! premises b)]
        (is (= :counterexample (:result finite)))
        (is (false? (reference/entailment-at! premises b (:valuation finite))))))))

(defn- disjunction-selection [children index selected]
  (let [goal (into [:or] children)
        variables (into {} (for [atom (reference/atoms! [:and selected goal])
                                 reader (:readers atom)]
                             [reader {:type :integer}]))]
    {:subject {:kind :operation :id :example/disjunction-selection
               :interface {:operation :example/disjunction-selection}}
     :variables variables
     :premises {:premise/selected selected}
     :steps [{:id :step/selected :rule :premise :premise :premise/selected
              :conclusion selected}
             {:id :step/introduce :rule :disjunction-introduction
              :from [:step/selected] :index index :conclusion goal}]
     :goal goal}))

(deftest disjunction-introduction-covers-boundaries-and-all-maximal-positions
  (doseq [arity (range 2 128)
          :let [children (vec (take arity (cycle [a b])))]
          index (if (= 127 arity) (range arity) [0 (dec arity)])]
    (let [selected (nth children index)
          source (disjunction-selection children index selected)
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! (:premises source) (:goal source))]
      (is (= #{:premise/selected} (:open-premises checked)) [arity index])
      (is (= :conditional-on-open-premises (:conclusion-status checked)) [arity index])
      (is (= :none (:authority checked)) [arity index])
      (is (= :entails (:result finite)) [arity index])
      (is (= 2 (:premise-satisfying-valuations finite)) [arity index]))))

(deftest disjunction-introduction-requires-exact-indexed-source
  (let [children [a b a]
        source (disjunction-selection children 0 a)
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    (is (= #{:premise/selected}
           (:open-premises (kernel/check-derivation! (assoc-in source [:steps 1 :index] 2)))))
    (doseq [index [-1 3 0.0 nil]]
      (is (= :invalid-index (rejection (assoc-in source [:steps 1 :index] index))) index))
    (is (= :invalid-disjunction-introduction
           (rejection (assoc-in source [:steps 1 :index] 1))))
    (is (= :invalid-sources (rejection (assoc-in source [:steps 1 :from] []))))
    (is (= :unknown-or-forward-step
           (rejection (assoc-in source [:steps 1 :from] [:step/introduce]))))
    (let [equivalent (disjunction-selection children 0 [:and a a])]
      (is (= :entails (:result (reference/enumerate-entailment! (:premises equivalent)
                                                               (:goal equivalent)))))
      (is (= :invalid-disjunction-introduction (rejection equivalent))))
    (let [unrelated (disjunction-selection [b b] 0 a)
          finite (reference/enumerate-entailment! (:premises unrelated) (:goal unrelated))]
      (is (= :invalid-disjunction-introduction (rejection unrelated)))
      (is (= :counterexample (:result finite)))
      (is (= {p true q false} (:valuation finite))))
    (let [conjunction (into [:and] children)]
      (is (= :expected-disjunction
             (rejection (-> source (assoc :goal conjunction)
                            (assoc-in [:steps 1 :conclusion] conjunction))))))))

(deftest combined-s0-build-mutants-remove-exactly-one-constructor-case
  (let [source (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
        start (str/index-of source "theorem step_sound ")
        prefix (subs source 0 start)
        suffix (subs source start)
        section (first (str/split suffix #"\n\n" 2))
        branches (re-seq #"(?m)^  \| (\w+).*" section)]
    (is (= fixture/s0-cases (mapv second branches)))
    (is (= 7 (count branches) (count (distinct (map second branches)))))
    (doseq [[line constructor] branches]
      (let [mutant (fixture/omit-s0-case! source constructor)]
        (is (= (str prefix (str/replace suffix (str line "\n") "")) mutant) constructor)
        (is (= (remove #{constructor} fixture/s0-cases)
               (map second (re-seq #"(?m)^  \| (\w+).*"
                                   (first (str/split (subs mutant start) #"\n\n" 2))))) constructor)))
    (is (thrown? clojure.lang.ExceptionInfo (fixture/omit-s0-case! source "unknown")))
    (is (thrown? clojure.lang.ExceptionInfo (fixture/omit-s0-case! prefix "premise")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (fixture/omit-s0-case! (fixture/omit-s0-case! source "premise") "premise")))))

(deftest ordered-derivations-use-nominal-identifiers-and-select-the-last-line
  (let [truth [:true]
        implication [:implies truth truth]
        first-line {:id :step/z :rule :truth-introduction :conclusion truth}
        second-line {:id :step/y :rule :implication-reflexivity :conclusion implication}
        final-line {:id :step/a :rule :implication-elimination
                    :from [:step/y :step/z] :conclusion truth}
        source {:subject {:kind :operation :id :example/ordered-derivation
                          :interface {:operation :example/ordered-derivation}}
                :variables {} :premises {}
                :steps [first-line second-line final-line] :goal truth}
        rejection (fn [candidate]
                    (try (kernel/check-derivation! candidate) nil
                         (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    (let [checked (kernel/check-derivation! source)]
      (is (= :checked-without-premises (:conclusion-status checked)))
      (is (= 3 (:rule-count checked)))
      (is (= #{} (:open-premises checked)))
      (is (= :none (:authority checked))))
    ;; Reordering independent predecessors is legal; reordering their
    ;; references or making a predecessor unavailable at lookup is not.
    (is (= :checked-without-premises
           (:conclusion-status (kernel/check-derivation!
                                (assoc source :steps [second-line first-line final-line])))))
    (is (= :invalid-implication-elimination
           (rejection (assoc-in source [:steps 2 :from] [:step/z :step/y]))))
    (doseq [steps [[first-line final-line second-line]
                   [final-line first-line second-line]]]
      (is (= :unknown-or-forward-step (rejection (assoc source :steps steps)))))
    (doseq [id [:step/a :step/absent]]
      (is (= :unknown-or-forward-step (rejection (assoc-in source [:steps 2 :from 1] id)))))
    (is (= :duplicate-step-id (rejection (assoc-in source [:steps 2 :id] :step/z))))
    (is (= :invalid-steps (rejection (assoc source :steps []))))
    (is (= :wrong-final-conclusion (rejection (assoc source :goal implication))))
    (let [goal [:and implication truth implication]
          repeated (-> source
                       (assoc :goal goal)
                       (assoc-in [:steps 2] {:id :step/a :rule :conjunction-introduction
                                             :from [:step/y :step/z :step/y]
                                             :conclusion goal}))]
      (is (= :checked-without-premises (:conclusion-status (kernel/check-derivation! repeated))))
      (is (= :invalid-conjunction-introduction
             (rejection (assoc-in repeated [:steps 2 :from] [:step/y :step/y :step/z]))))
      (is (= :invalid-conjunction-introduction
             (rejection (assoc-in repeated [:steps 2 :from] [:step/y :step/z])))))))

(deftest named-premise-inheritance-is-transitive-and-reachability-is-exact
  (let [joined [:and a a a]
        source {:subject {:kind :operation :id :example/tracked-derivation
                          :interface {:operation :example/tracked-derivation}}
                :variables {:result/a {:type :integer}}
                :premises {:premise/first a :premise/second a}
                :steps [{:id :step/first :rule :premise :premise :premise/first
                         :conclusion a}
                        {:id :step/second :rule :premise :premise :premise/second
                         :conclusion a}
                        {:id :step/join :rule :conjunction-introduction
                         :from [:step/first :step/second :step/first] :conclusion joined}
                        {:id :step/select :rule :conjunction-elimination
                         :from [:step/join] :index 0 :conclusion a}
                        {:id :step/final :rule :disjunction-introduction
                         :from [:step/select] :index 1 :conclusion [:or a a]}]
                :goal [:or a a]}
        checked (kernel/check-derivation! source)
        reject (fn [candidate]
                 (try (kernel/check-derivation! candidate) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e))))
        first-only (-> source
                       (assoc-in [:steps 2 :from] [:step/first :step/first :step/first])
                       (update :steps #(vec (concat [(first %)] (drop 2 %)))))
        unreachable (update source :steps #(vec (cons {:id :step/dead :rule :truth-introduction
                                                        :conclusion [:true]} %)))]
    (is (= #{:premise/first :premise/second} (:open-premises checked)))
    (is (= 5 (:rule-count checked)))
    (is (= :conditional-on-open-premises (:conclusion-status checked)))
    (is (= :not-performed (:assumption-discharge checked)))
    (is (= :none (:authority checked)))
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) (:goal source)))))
    ;; The selected child follows from either name alone, but the other
    ;; name cannot be erased from the declared proof's accounting.
    (is (= :unused-premises (:reason (reject first-only))))
    (is (= #{:premise/second} (:unused (reject first-only))))
    (is (= #{:premise/first} (:open-premises (kernel/check-derivation!
                                               (update first-only :premises dissoc :premise/second)))))
    (is (= :unused-proof-steps (:reason (reject unreachable))))
    (is (= #{:step/dead} (:unused (reject unreachable))))
    (let [unused-name (assoc-in source [:premises :premise/alias] a)]
      (is (= :unused-premises (:reason (reject unused-name))))
      (is (= #{:premise/alias} (:unused (reject unused-name)))))
    (is (= :unused-premises (:reason (reject (assoc-in source [:steps 1 :premise] :premise/first)))))
    (is (= :unknown-premise (:reason (reject (assoc-in source [:steps 1 :premise] :premise/absent)))))
    (is (= :unknown-or-forward-step
           (:reason (reject (assoc-in source [:steps 2 :from 1] :step/select)))))))

(deftest prefix-truth-depends-on-inherited-names-not-the-whole-environment
  (let [disjunction [:or a b]
        joined [:and disjunction b]
        first-line {:id :step/a :rule :premise :premise :premise/a :conclusion a}
        second-line {:id :step/or :rule :disjunction-introduction
                     :from [:step/a] :index 0 :conclusion disjunction}
        third-line {:id :step/b :rule :premise :premise :premise/b :conclusion b}
        final-line {:id :step/join :rule :conjunction-introduction
                    :from [:step/or :step/b] :conclusion joined}
        source {:subject {:kind :operation :id :example/prefix-extension
                          :interface {:operation :example/prefix-extension}}
                :variables {:result/a {:type :integer} :result/b {:type :integer}}
                :premises {:premise/a a :premise/b b}
                :steps [first-line second-line third-line final-line] :goal joined}
        prefix (-> source (update :premises dissoc :premise/b)
                   (assoc :steps [first-line second-line] :goal disjunction))
        prefix-result (kernel/check-derivation! prefix)
        full-result (kernel/check-derivation! source)
        reject (fn [candidate]
                 (try (kernel/check-derivation! candidate) nil
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    (is (= #{:premise/a} (:open-premises prefix-result)))
    (is (= #{:premise/a :premise/b} (:open-premises full-result)))
    (is (= :none (:authority prefix-result) (:authority full-result)))
    (is (= :entails (:result (reference/enumerate-entailment! (:premises prefix) disjunction))))
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) joined))))
    ;; A valuation can satisfy every inherited name of the earlier line
    ;; while failing a later premise. The earlier conclusion must be true,
    ;; not merely vacuously entailed by the full environment.
    (doseq [x [false true] y [false true]
            :let [valuation {p x q y}]]
      (when x
        (is (true? (reference/truth-at! disjunction valuation))))
      (when (and x y)
        (is (true? (reference/truth-at! joined valuation)))))
    (is (true? (reference/truth-at! disjunction {p true q false})))
    (is (false? (reference/truth-at! joined {p true q false})))
    (is (= :counterexample (:result (reference/enumerate-entailment! (:premises prefix) joined))))
    (is (= :unused-premises (reject (assoc prefix :premises (:premises source)))))
    (is (= :unknown-or-forward-step (reject (assoc source :steps
                                                   [first-line second-line final-line third-line]))))
    (is (= :invalid-conjunction-introduction
           (reject (assoc-in source [:steps 3 :from] [:step/or :step/or]))))))

(defn- chained-derivation [formula premises n]
  (let [id #(keyword "step" (str "line-" %))
        implication [:implies formula formula]
        first-line (if (seq premises)
                     {:id (id 0) :rule :premise :premise :premise/initial :conclusion formula}
                     {:id (id 0) :rule :truth-introduction :conclusion formula})
        steps (if (= n 1)
                [first-line]
                (into [first-line {:id (id 1) :rule :implication-reflexivity
                                   :conclusion implication}]
                      (for [i (range 2 n)]
                        {:id (id i) :rule :implication-elimination
                         :from [(id 1) (id (if (= i 2) 0 (dec i)))]
                         :conclusion formula})))]
    {:subject {:kind :operation :id :example/inductive-derivation
               :interface {:operation :example/inductive-derivation}}
     :variables (if (seq premises) {:result/a {:type :integer}} {})
     :premises premises :steps steps :goal formula}))

(deftest checked-derivation-chains-retain-exact-assumptions-through-the-step-limit
  (doseq [[formula premises] [[a {:premise/initial a}] [[:true] {}]]
          n [1 3 4 16 64 128 256]]
    (let [source (chained-derivation formula premises n)
          checked (kernel/check-derivation! source)
          finite (reference/enumerate-entailment! premises formula)]
      (is (= n (:rule-count checked)) n)
      (is (= (set (keys premises)) (:open-premises checked)) n)
      (is (= (if (seq premises) :conditional-on-open-premises :checked-without-premises)
             (:conclusion-status checked)) n)
      (is (= :none (:authority checked)) n)
      (is (= :entails (:result finite)) n)
      (is (= 1 (:premise-satisfying-valuations finite)) n))))

(deftest deep-derivation-does-not-hide-invalid-or-unreachable-intermediate-lines
  (let [source (chained-derivation a {:premise/initial a} 256)
        reject (fn [candidate]
                 (try (kernel/check-derivation! candidate) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= :invalid-steps (:reason (reject (chained-derivation a {:premise/initial a} 257)))))
    (doseq [i [2 128 255]]
      (let [id (get-in source [:steps i :id])]
        (is (= :unknown-or-forward-step
               (:reason (reject (assoc-in source [:steps i :from 1] id)))) i)
        (is (= :invalid-implication-elimination
               (:reason (reject (assoc-in source [:steps i :from 1] :step/line-1)))) i)))
    ;; The final formula is still entailed, but skipping one intermediate
    ;; step must not allow a proof with an unreachable line to be accepted.
    (let [result (reject (assoc-in source [:steps 128 :from 1] :step/line-126))]
      (is (= :unused-proof-steps (:reason result)))
      (is (= #{:step/line-127} (:unused result))))
    (is (= :entails (:result (reference/enumerate-entailment! (:premises source) (:goal source)))))))

(deftest selected-claim-guard-goal-distinguishes-witness-from-vacuity
  (let [{:keys [subject state-types guard]} (claim/source "helper-1" :accept)
        atom-form [:atom guard]
        variables (select-keys state-types (:readers guard))
        bindings (select-keys (assoc claim/open-state :membership/one true) (:readers guard))
        direct {:id :step/guard :rule :premise :premise :premise/guard :conclusion atom-form}
        source {:subject subject :variables variables
                :premises {:premise/guard atom-form}
                :steps [direct] :goal atom-form}
        negated [:not atom-form]
        joined [:and atom-form negated]
        contradictory (-> source
                          (assoc-in [:premises :premise/negated] negated)
                          (assoc :steps [direct
                                         {:id :step/negated :rule :premise :premise :premise/negated
                                          :conclusion negated}
                                         {:id :step/join :rule :conjunction-introduction
                                          :from [:step/guard :step/negated] :conclusion joined}
                                         {:id :step/final :rule :conjunction-elimination
                                          :from [:step/join] :index 0 :conclusion atom-form}]))
        checked (kernel/check-derivation! source)
        vacuous (kernel/check-derivation! contradictory)
        positive-report (reference/enumerate-entailment! (:premises source) atom-form)
        vacuous-report (reference/enumerate-entailment! (:premises contradictory) atom-form)
        reject (fn [candidate]
                 (try (kernel/check-derivation! candidate) nil
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    ;; Use the actual selected Claim declaration, and separately observe a
    ;; concrete open-state guard witness. Neither observation is admission.
    (is (= (:readers guard) (set (keys bindings))))
    (is (true? (:value (rule-eval/evaluate-rule! guard variables bindings))))
    (is (false? (:value (rule-eval/evaluate-rule! guard variables
                                                  (assoc bindings :membership/one false)))))
    (is (= #{:premise/guard} (:open-premises checked)))
    (is (= #{:premise/guard :premise/negated} (:open-premises vacuous)))
    (doseq [report [checked vacuous]]
      (is (= :conditional-on-open-premises (:conclusion-status report)))
      (is (= :not-performed (:assumption-discharge report)))
      (is (= :none (:authority report))))
    (is (= :entails (:result positive-report)))
    (is (= 1 (:premise-satisfying-valuations positive-report)))
    (is (= :vacuously-entails (:result vacuous-report)))
    (is (= 0 (:premise-satisfying-valuations vacuous-report)))
    (is (= 2 (:valuations-checked positive-report) (:valuations-checked vacuous-report)))
    (is (= :counterexample (:result (reference/enumerate-entailment! {} atom-form))))
    (is (= :unknown-premise (reject (assoc source :premises {}))))
    (is (= :unused-premises (reject (assoc source :premises (:premises contradictory)))))
    (is (= :wrong-final-conclusion (reject (assoc source :goal negated))))))
