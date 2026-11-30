(ns gesso.assurance.proof.s1-qualification-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture]
            [gesso.assurance.proof.s1-qualification :as s1])
  (:import [java.io ByteArrayOutputStream]))

(defn- inputs []
  (let [out (ByteArrayOutputStream.)]
    (fixture/write-examples! out)
    [(slurp "formal/PropositionalV1.lean" :encoding "UTF-8") (.toString out "UTF-8")]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest exact-formal-source-and-generated-fixture-identity
  (let [[source generated] (inputs)
        calls (atom [])
        run #(swap! calls conj %)]
    (is (nil? (s1/verify-subject! source generated)))
    (doseq [changed [(str source "\n")
                     (str/replace source "(accepted : AcceptedDerivation Γ lines goal)" "(accepted : True)")
                     (str/replace source "import Init" "import Init\nimport Lean")]]
      (is (not= source changed))
      (is (= :formal-source-mismatch (reason #(s1/run-qualification! run changed generated)))))
    (is (= :generated-fixture-mismatch (reason #(s1/run-qualification! run source (str generated "\n")))))
    (is (empty? @calls))))

(deftest type-mutants-are-distinct-from-the-exact-theorem
  (let [baseline (s1/baseline-checks)
        mutants (s1/type-mutants)]
    (is (str/includes? baseline (get s1/statements "step_sound")))
    (is (str/includes? baseline (get s1/statements "accepted_derivation_sound")))
    (is (not (str/includes? (get mutants "MissingAcceptance") "AcceptedDerivation")))
    (is (str/includes? (get mutants "WeakerTheorem") ": True := True.intro"))
    (is (str/includes? (get mutants "WeakerTheorem") (get s1/statements "accepted_derivation_sound")))
    (let [valid {:exit 1 :out "MissingAcceptance.lean:1:2: error: type mismatch" :err ""}]
      (is (= "MissingAcceptance" (s1/check-type-mutant! "MissingAcceptance" valid)))
      (doseq [bad [(assoc valid :exit 0) (assoc valid :exit 137)
                   (assoc valid :out "MissingAcceptance.lean:1:2: error: syntax error")
                   (assoc valid :out "Other.lean:1:2: error: type mismatch")
                   (update valid :out str "\nerror: unrelated failure")]]
        (is (= :unqualified-type-mutant (reason #(s1/check-type-mutant! "MissingAcceptance" bad))))))))

(deftest qualification-is-ordered-and-reports-exact-subject-without-authority
  (let [[source generated] (inputs)
        calls (atom [])
        version {:exit 0 :out "Lean (version 4.19.0, mock)" :err ""}
        report (str/join "\n" (for [name s1/audited-theorems]
                                (str "'Gesso.PropositionalV1." name "' does not depend on any axioms")))
        run (fn [args]
              (swap! calls conj args)
              (if (= ["--version"] args) version
                (let [file (java.io.File. (last args))
                      name (.getName file)
                      content (slurp file :encoding "UTF-8")]
                  (if (= "Baseline.lean" name)
                    (do (is (= (str generated (s1/baseline-checks)) content))
                        {:exit 0 :out report :err ""})
                    (do (is (= (str generated (get (s1/type-mutants) (str/replace name ".lean" ""))) content))
                        {:exit 1 :out (str name ":1:2: error: type mismatch") :err ""})))))
        result (s1/run-qualification! run source generated)]
    (is (= s1/subject (:subject result)))
    (is (= s1/statements (:statements result)))
    (is (= (:out version) (:checker-version result)))
    (is (= (set s1/audited-theorems) (set (keys (:axioms result)))))
    (is (= ["MissingAcceptance" "WeakerTheorem"] (:rejected-type-mutants result)))
    (is (= :none (:authority result)))
    (is (= 4 (count @calls)))
    (doseq [[bad expected] [[{:exit 1 :out "error: baseline failed" :err ""} :baseline-build-failed]
                            [{:exit 0 :out "" :err ""} :missing-or-duplicate-axiom-report]]]
      (let [calls (atom [])
            run (fn [args] (swap! calls conj args) (if (= args ["--version"]) version bad))]
        (is (= expected (reason #(s1/run-qualification! run source generated))))
        (is (= 2 (count @calls)))))))
