(ns gesso.assurance.proof.typed-value-observation-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.proof.literal-evaluator-refinement :as refinement]
            [clojure.test :refer [deftest is testing]]
            [gesso.assurance.proof.typed-value-semantics :as values]
            [gesso.assurance.proof.typed-presence-semantics :as presence]
            [gesso.assurance.proof.typed-comparison-semantics :as comparison]))

(deftest rejects-changed-original-observation
  (let [types {:sample/n {:type :integer}}
        state {:sample/n 0}
        expr [:= [:read :sample/n] [:literal 1]]
        original values/observe-state!
        consumers {:presence #(presence/evaluate-expression! expr types state)
                   :comparison #(comparison/evaluate-atom! expr types state)
                   :field #(values/observe-field! types state :sample/n)}
        mutations {:wrong-field-value #(assoc-in % [:fields :sample/n :value] 1)
                   :wrong-presence #(assoc % :present-readers #{} :absent-readers #{:sample/n})
                   :missing-version #(dissoc % :version)
                   :false-authority #(assoc % :authority :forged)
                   :extra-field #(assoc-in % [:fields :sample/unrelated]
                                           {:presence :present :kind :integer :value 9})
                   :metadata #(with-meta % {:forged true})
                   :field-metadata #(update-in % [:fields :sample/n] with-meta {:forged true})}]
    (doseq [[consumer run] consumers]
      (testing (name consumer)
        (is (= (if (= :field consumer) 0 false) (:value (run))))
        (doseq [[kind mutate] mutations]
          (testing (name kind)
            (with-redefs [values/observe-state! (fn [t s] (mutate (original t s)))]
              (is (= :observation-source-mismatch
                     (try (run) nil
                          (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))))))))

(deftest retained-original-presence-distinctions
  (let [types {:sample/flag {:type :boolean :optional? true :nullable? true}}]
    (doseq [state [{} {:sample/flag nil} {:sample/flag false} {:sample/flag true}]]
      (let [report (values/observe-state! types state)]
        (is (= report (values/require-original-observation! types state report)))
        (is (= (get-in report [:fields :sample/flag])
               (values/observe-field! types state :sample/flag)))
        (is (= (contains? state :sample/flag)
               (:value (presence/evaluate-expression! [:present [:read :sample/flag]] types state))))))))

(deftest source-refinement-retains-observation-handoff
  (let [rule {:readers #{:sample/n} :expression [:>= [:read :sample/n] [:literal 0]]}
        types {:sample/n {:type :integer}}
        result (refinement/derive! rule types)]
    (is (= :conditional-source-refinement (:status result)))
    (is (= #{'observation 'state-observation! 'observe-state! 'require-original-observation!}
           (get-in result [:admission-source :checked-functions :observation])))
    (doseq [[side before after]
            [[:independent "(values/require-original-observation!\n                  reader-types state (values/observe-state! reader-types state))"
              "(values/observe-state! reader-types state)"]
             [:observation "(= expected observed)" "true"]]]
      (let [spec (get @#'refinement/reviewed-sources side)
            source (slurp (io/resource (:path spec)))
            mutated (str/replace source before after)
            candidate-spec (assoc spec :sha256 (#'refinement/digest mutated))]
        (is (not= source mutated))
        (is (= :admission-handoff-mismatch
               (try (#'refinement/check-source! side candidate-spec mutated) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))))))
