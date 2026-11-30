(ns gesso.assurance.proof.formal-derivation-v1-decoder-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.formal-derivation-v1-decoder :as decoder]
            [gesso.assurance.proof.kernel :as kernel]))

(def p {:readers #{:result/a} :expression [:> [:read :result/a] [:literal 0]]})
(def q {:readers #{:result/a} :expression [:> [:read :result/a] [:literal 1]]})
(def a [:atom p])
(def b [:atom q])
(def source
  {:subject {:kind :operation :id :example/decode :interface {:operation :example/decode}}
   :variables {:result/a {:type :integer}}
   :premises {:premise/z a :premise/a a}
   :steps [{:id :step/z :rule :premise :premise :premise/z :conclusion a}
           {:id :step/y :rule :premise :premise :premise/a :conclusion a}
           {:id :step/x :rule :truth-introduction :conclusion [:true]}
           {:id :step/w :rule :implication-reflexivity :conclusion [:implies a a]}
           {:id :step/v :rule :implication-elimination :from [:step/w :step/z] :conclusion a}
           {:id :step/u :rule :conjunction-introduction :from [:step/v :step/y :step/x :step/v]
            :conclusion [:and a a [:true] a]}
           {:id :step/t :rule :conjunction-elimination :from [:step/u] :index 3 :conclusion a}
           {:id :step/a :rule :disjunction-introduction :from [:step/t] :index 2
            :conclusion [:or [:false] [:not b] a]}]
   :goal [:or [:false] [:not b] a]})

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest decoding-keeps-exact-nominal-tables-and-ordered-source-claims
  (let [d (decoder/decode! source) lines (:lines d)]
    (is (= :decoded (:status d)))
    (is (= :none (:authority d)))
    (is (= decoder/version (:version d)))
    (is (= (:subject source) (:subject d)))
    (is (= (:variables source) (:variables d)))
    (is (= [p q] (:atom-table d)))
    (is (= [:premise/a :premise/z] (:premise-table d)))
    (is (= [[:atom 0] [:atom 0]] (:premises d)))
    (is (= [:step/a :step/t :step/u :step/v :step/w :step/x :step/y :step/z] (:step-table d)))
    (is (= [7 6 5 4 3 2 1 0] (mapv :id lines)))
    (is (= [1 0 nil nil nil nil nil nil] (mapv :direct lines)))
    (is (= [3 6 5 3] (:references (nth lines 5))))
    (is (= [:and [:atom 0] [:atom 0] [:true] [:atom 0]] (:conclusion (nth lines 5))))
    (is (= [3 2] (mapv :index (take-last 2 lines))))
    (is (= [:or [:false] [:not [:atom 1]] [:atom 0]] (:goal d)))
    (is (= (set (keys decoder/rules)) (set (map :rule lines))))
    (is (= d (decoder/decode! (update source :premises #(into {} (reverse (seq %)))))))
    (is (= #{:premise/a :premise/z} (:open-premises (kernel/check-derivation! source))))))

(deftest unsupported-inputs-are-explicit-not-coerced
  (doseq [[candidate expected]
          [[(assoc-in source [:steps 0 :id] :z) :invalid-id]
           [(assoc-in source [:steps 1 :id] :step/z) :duplicate-step-id]
           [(assoc-in source [:steps 0 :premise] :premise/absent) :invalid-premise-reference]
           [(assoc-in source [:steps 4 :from] [:step/w :step/a]) :unknown-or-forward-step]
           [(assoc-in source [:steps 4 :from] [:step/w :step/v]) :unknown-or-forward-step]
           [(assoc-in source [:steps 4 :from] [:step/w :z]) :invalid-id]
           [(assoc-in source [:steps 4 :from] [:step/w :step/absent]) :unknown-or-forward-step]
           [(assoc-in source [:steps 6 :index] -1) :invalid-index]
           [(assoc-in source [:steps 6 :index] 0.0) :invalid-index]
           [(assoc-in source [:variables :result/a] {:type :boolean}) :unsupported-reader-type]
           [(assoc source :goal [:atom (assoc p :expression [:>= [:read :result/a] [:literal 0]])]) :unsupported-typed-atom]
           [(assoc source :goal [:atom (assoc p :expression [:> [:read :result/a] [:literal 0N]])]) :unsupported-typed-atom]
           [(assoc source :goal [:atom (assoc p :readers #{:result/b})]) :unsupported-typed-atom]
           [(assoc source :goal [:and a]) :invalid-connective-or-arity]
           [(assoc source :goal (with-meta a {:extra true})) :invalid-formula]
           [(assoc-in source [:steps 0 :authority] :proved) :invalid-map]]]
    (is (= expected (reason #(decoder/decode! candidate))) expected)))

(deftest decoding-does-not-repair-invalid-local-claims-or-certify-acceptance
  (doseq [[candidate expected]
          [[(assoc-in source [:steps 4 :from] [:step/z :step/w]) :invalid-implication-elimination]
           [(assoc-in source [:steps 6 :index] 127) :invalid-index]
           [(assoc source :goal a) :wrong-final-conclusion]
           [(assoc-in source [:premises :premise/unused] a) :unused-premises]]]
    (is (= :decoded (:status (decoder/decode! candidate))))
    (is (= :none (:authority (decoder/decode! candidate))))
    (is (= expected (reason #(kernel/check-derivation! candidate))))))

(deftest outside-fragment-does-not-mean-invalid-production-input
  (let [form [:atom (assoc p :expression [:>= [:read :result/a] [:literal 0]])]
        candidate (assoc source :premises {:premise/one form}
                         :steps [{:id :step/one :rule :premise :premise :premise/one
                                  :conclusion form}] :goal form)]
    (is (= :unsupported-typed-atom (reason #(decoder/decode! candidate))))
    (is (= :conditional-on-open-premises (:conclusion-status (kernel/check-derivation! candidate))))))
