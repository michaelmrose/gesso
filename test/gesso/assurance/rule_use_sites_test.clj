(ns gesso.assurance.rule-use-sites-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.rule-use-sites :as sites]
            [gesso.assurance.rule-type :as rule-type]
            [gesso.assurance.rule-eval :as rule-eval]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.live.application-preflight.fixture :as fixture]))

(deftest original-syntax-operand-paths
  ;; Independent expected vocabulary, including operand-free values and a
  ;; literal set whose members must not be treated as expression nodes.
  (let [expr [:and [:present [:read :field/a]]
              [:not [:literal false]]
              [:or [:= [:read :field/a] [:literal nil]]
               [:not= [:read :field/a] [:literal 0]]
               [:< [:read :field/a] [:literal 1]]
               [:<= [:read :field/a] [:literal 2]]
               [:> [:read :field/a] [:literal 3]]
               [:>= [:read :field/a] [:literal 4]]
               [:in [:read :field/a] [:literal #{:read :literal}]]
               [:implies [:literal true] [:literal false]]]]
        result (sites/describe-rule! {:readers #{:field/a} :expression expr})
        nodes (:sites result)]
    (is (= #{:and :or :not :present := :not= :< :<= :> :>= :in :implies :read :literal}
           (set (map :operator (vals nodes)))))
    (is (= 30 (count nodes)))
    (is (= {:operator :and :arity 3} (get nodes [])))
    (is (= {:operator :read :operand :field/a} (get nodes [1 1])))
    (is (= {:operator :literal :operand nil} (get nodes [3 1 2])))
    (is (= {:operator :literal :operand #{:read :literal}} (get nodes [3 7 2])))
    (is (= 8 (reduce + (vals (sites/operand-uses nodes :read)))))
    (is (= :none (:authority result)))
    (is (= :gesso.assurance.rule/invalid-rule
           (:error/type (fixture/error-data #(sites/describe-rule! {:readers #{} :expression [:unknown]})))))))

(deftest catalog-retains-write-targets-and-frames-separately
  (let [catalog (pilot/reservation-catalog)
        result (sites/describe-operation-set! catalog)
        nodes (:sites result)]
    (is (= #{[:initial-condition] [:invariants :slot/status-domain]
             [:invariants :slot/nonnegative-claims] [:invariants :slot/at-most-one-claim]
             [:guards :slot/reserve] [:guards :slot/release]
             [:replacements :slot/reserve :slot/status] [:replacements :slot/reserve :slot/active-claims]
             [:replacements :slot/release :slot/status] [:replacements :slot/release :slot/active-claims]}
           (set (keys nodes))))
    (is (= {[] {:operator :literal :operand 1}} (get nodes [:replacements :slot/reserve :slot/active-claims])))
    (is (= {[] {:operator :literal :operand 0}} (get nodes [:replacements :slot/release :slot/active-claims])))
    (is (= {:slot/reserve #{:slot/audit-tag} :slot/release #{:slot/audit-tag}} (:frames result)))
    (is (= :none (:authority result)))))

(deftest generic-inventory-retains-read-assignment-and-empty-frame
  ;; This is a valid typed catalog, not an acceptable selected Reservation.
  ;; The generic extractor records it without inferring a business policy.
  (let [catalog (update-in (pilot/reservation-catalog) [:operations 0 :construction]
                           #(-> %
                                (assoc-in [:replacements :slot/status] [:read :slot/status])
                                (assoc-in [:replacements :slot/audit-tag] [:literal :audit])
                                (update :writes conj :slot/audit-tag)
                                (update :frame disj :slot/audit-tag)))
        result (sites/describe-operation-set! catalog)]
    (is (= {[] {:operator :read :operand :slot/status}}
           (get-in result [:sites [:replacements :slot/reserve :slot/status]])))
    (is (= {[:root 0 :slot/status] 1}
           (sites/operand-uses (get-in result [:sites [:replacements :slot/reserve :slot/status]]) :read)))
    (is (= #{} (get-in result [:frames :slot/reserve])))
    (is (= #{:slot/audit-tag} (get-in result [:frames :slot/release])))
    (is (= :none (:authority result)))))


(deftest supported-operator-witnesses-cross-original-checking-boundaries
  ;; Each operator is required independently here. Each witness retains its
  ;; original path and exercises the actual typed/evaluated rule, not a mock
  ;; interpreter. Finite witness coverage is not universal semantic soundness.
  (let [x :field/x
        cases [[:literal [:literal true] {} {} true]
               [:read [:read x] {x {:type :boolean}} {x false} false]
               [:present [:present [:read x]] {x {:type :integer :optional? true}} {} false]
               [:not [:not [:literal false]] {} {} true]
               [:and [:and [:literal true] [:literal false]] {} {} false]
               [:or [:or [:literal false] [:literal true]] {} {} true]
               [:= [:= [:read x] [:literal 2]] {x {:type :integer}} {x 2} true]
               [:not= [:not= [:literal 2] [:literal 2]] {} {} false]
               [:< [:< [:literal 1] [:literal 2]] {} {} true]
               [:<= [:<= [:literal 2] [:literal 1]] {} {} false]
               [:> [:> [:literal 2] [:literal 1]] {} {} true]
               [:>= [:>= [:literal 1] [:literal 2]] {} {} false]
               [:in [:in [:literal :a] [:literal #{:b :c}]] {} {} false]
               [:implies [:implies [:literal true] [:literal false]] {} {} false]]]
    (is (= #{:literal :read :present :not :and :or := :not= :< :<= :> :>= :in :implies}
           (set (map first cases))))
    (doseq [[operator expression types bindings expected] cases]
      (let [source {:readers (set (keys types)) :expression expression}
            inventory (sites/describe-rule! source)
            typed (rule-type/check-rule-type! source types)
            evaluated (rule-eval/evaluate-rule! source types bindings)]
        (is (= operator (get-in inventory [:sites [] :operator])))
        (is (= expression (:expression typed) (:expression evaluated)))
        (is (= :boolean (:result-type typed)))
        (is (= expected (:value evaluated)))
        (is (= :none (:authority inventory) (:authority typed) (:authority evaluated)))))))
