(ns gesso.assurance.proof.typed-result-correspondence-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.literal-partition-reduction :as reduction]
            [gesso.assurance.proof.literal-partition-substitution :as substitution]
            [gesso.assurance.proof.typed-rule-admission-correspondence :as admission]
            [gesso.assurance.proof.typed-portability-correspondence :as portability]
            [gesso.assurance.proof.typed-presence-semantics :as presence]
            [gesso.assurance.proof.jvm-cljs-semantics :as portable]))

(def types {:fixture/x {:type :integer}})
(def rule {:readers #{:fixture/x} :expression [:> [:read :fixture/x] [:literal 0]]})
(def bindings {:fixture/x 8})
(def mutations [#(dissoc % :evaluated-paths)
                #(assoc % :snapshot-provenance :established)
                #(with-meta % {:forged true})
                #(update % :observed-presence assoc :present-readers #{})])

(defn- failure [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest partition-consumers-require-exact-evaluation-results
  (let [evaluate presence/evaluate-expression!
        cases [[#'reduction/original-independent #(reduction/derive! rule types)
                :conditional-abstract-reduction :truth-table]
               [#'substitution/original-independent #(substitution/check-substitution! rule types bindings)
                :matched :value]]]
    (doseq [[captured run status evidence] cases]
      (let [expected (run)]
        (doseq [mutate mutations]
          (let [fault (fn [& args] (mutate (apply evaluate args)))
                result (with-redefs-fn {captured fault #'presence/evaluate-expression! fault} run)]
            (is (= :not-established (:status result)))
            (is (= :expression-result-mismatch (:reason result)))
            (is (not (contains? result evidence)))))
        (is (= status (:status expected)))
        (is (= expected (run)))))))

(deftest admission-cannot-credit-substituted-witness-results
  (let [evaluate presence/evaluate-expression!
        run #(admission/audit-rule! rule types)
        expected (run)]
    (doseq [mutate (conj mutations #(update % :value not))]
      (let [fault (fn [& args] (mutate (apply evaluate args)))
            error (with-redefs [presence/evaluate-expression! fault] (failure run))]
        (is (= :gesso.assurance.proof.typed-rule-admission-correspondence/independent-source-mismatch
               (:error/type error)))
        (is (= :expression-result-mismatch (:reason error)))))
    (is (= :witness-supported (:status expected)))
    (is (= [false false false] (mapv :value (:witnesses expected))))
    (is (= expected (run)))))

(deftest portability-cannot-credit-substituted-witness-results
  (let [evaluate presence/evaluate-expression!
        probe portable/probe!]
    (doseq [[b status] [[bindings :witness-agreement]
                        [{:fixture/x 9007199254740992N} :nonportable]]]
      (let [run #(portability/audit-witness! {:rule rule :reader-types types :bindings b})
            expected (run)]
        (doseq [mutate (conj mutations #(update % :value not))]
          (let [calls (atom 0)
                fault (fn [& args] (mutate (apply evaluate args)))
                error (with-redefs [presence/evaluate-expression! fault
                                    portable/probe! (fn [source] (swap! calls inc) (probe source))]
                        (failure run))]
            (is (= :gesso.assurance.proof.typed-portability-correspondence/invalid-evidence
                   (:error/type error)))
            (is (= :independent-source-mismatch (:reason error)))
            (is (zero? @calls))))
        (is (= status (:status expected)))
        (is (= expected (run)))))))
