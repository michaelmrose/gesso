(ns gesso.assurance.proof.s0-qualification-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture]
            [gesso.assurance.proof.s0-qualification :as s0]))

(defn- report [axiom-text]
  (str/join "\n" (for [theorem s0/theorem-names]
                   (str "'Gesso.PropositionalV1." theorem "' " axiom-text))))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest exact-axiom-inventory
  (let [clean (report "does not depend on any axioms")]
    (is (= (zipmap s0/theorem-names (repeat #{})) (s0/check-axioms! clean)))
    (is (= (zipmap s0/theorem-names (repeat #{"propext" "Quot.sound"}))
           (s0/check-axioms! (report "depends on axioms: [propext, Quot.sound]"))))
    (doseq [output ["" (str clean "\n" clean)]]
      (is (= :missing-or-duplicate-axiom-report (reason #(s0/check-axioms! output)))))
    (doseq [text ["depends on axioms: [sorryAx]" "depends on axioms: [user_axiom]" "unexpected format"]]
      (is (= :unqualified-axioms (reason #(s0/check-axioms! (report text))))))))

(deftest exact-mutant-rejection
  (let [result {:exit 1 :out "Omitpremise.lean:1:2: error: Alternative `premise` has not been provided" :err ""}]
    (is (= "premise" (s0/check-mutant! "premise" result)))
    (doseq [bad [(assoc result :exit 0) (assoc result :exit 137)
                 (assoc result :out "error: syntax error")
                 (update result :out str "\nerror: another error")
                 (update result :out str/replace "`premise`" "`truthIntroduction`")]]
      (is (= :unqualified-mutant-rejection (reason #(s0/check-mutant! "premise" bad)))))))

(deftest qualification-orders-baseline-before-mutants
  (let [source (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
        generated (str source "\n-- generated fixture\n")
        version {:exit 0 :out (str "Lean (version " s0/lean-version ", mock)") :err ""}
        calls (atom [])
        run (fn [args]
              (swap! calls conj args)
              (if (= args ["--version"]) version
                (let [content (slurp (last args) :encoding "UTF-8")]
                  (if (str/includes? content "#print axioms")
                    {:exit 0 :out (report "does not depend on any axioms") :err ""}
                    (let [constructor (some #(when (= content (fixture/omit-s0-case! source %)) %) fixture/s0-cases)]
                      {:exit 1 :out (str "error: Alternative `" constructor "` has not been provided") :err ""})))))
        result (s0/run-qualification! run source generated)]
    (is (= fixture/s0-cases (:rejected-mutants result)))
    (is (= :none (:authority result)))
    (is (= 9 (count @calls)))
    (is (every? #(= "-DwarningAsError=true" (first %)) (rest @calls)))
    (is (= :fixture-source-mismatch (reason #(s0/run-qualification! run source "wrong"))))
    (is (= :unexpected-lean-version
           (reason #(s0/run-qualification! (constantly {:exit 0 :out "Lean (version 4.20.0, mock)"}) source generated))))
    (let [calls (atom [])
          fail (fn [args] (swap! calls conj args)
                 (if (= args ["--version"]) version {:exit 1 :out "error: unsolved goals" :err ""}))]
      (is (= :baseline-build-failed (reason #(s0/run-qualification! fail source generated))))
      (is (= 2 (count @calls))))))
