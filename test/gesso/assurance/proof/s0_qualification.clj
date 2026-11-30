(ns gesso.assurance.proof.s0-qualification
  "Independent Lean build driver; not an admission capability."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def lean-version "4.19.0")
(def theorem-names
  ["premise_introduction_sound" "truth_introduction_sound"
   "implication_reflexivity_sound" "conjunction_introduction_sound"
   "conjunction_elimination_sound" "implication_elimination_sound"
   "disjunction_introduction_sound" "step_sound"])
(def allowed-axioms #{"propext" "Quot.sound" "Classical.choice"})

(defn- reject! [reason data]
  (throw (ex-info "S0 qualification blocked" (assoc data :reason reason))))

(defn check-axioms!
  ([output] (check-axioms! theorem-names output))
  ([names output]
   (into {}
        (for [theorem names
              :let [name (str "'Gesso.PropositionalV1." theorem "'")
                    matches (filter #(str/starts-with? % (str name " "))
                                    (str/split-lines output))]]
          (do
            (when-not (= 1 (count matches))
              (reject! :missing-or-duplicate-axiom-report {:theorem theorem :output output}))
            (let [line (first matches)
                  axioms (if (= line (str name " does not depend on any axioms"))
                           #{}
                           (when-let [[_ listed] (re-matches #".* depends on axioms: \[([^\]]*)\]" line)]
                             (set (map str/trim (str/split listed #",")))))]
              (when-not (and (some? axioms) (every? allowed-axioms axioms))
                (reject! :unqualified-axioms {:theorem theorem :report line}))
              [theorem axioms]))))))

(defn check-mutant! [constructor {:keys [exit out err] :as result}]
  (let [errors (filter #(str/includes? % "error:") (str/split-lines (str out "\n" err)))
        expected (re-pattern (str "(?i)alternative ['`]?" constructor "['`]? has not been provided"))]
    (when-not (and (= 1 exit) (= 1 (count errors)) (re-find expected (first errors)))
      (reject! :unqualified-mutant-rejection {:constructor constructor :result result}))
    constructor))

(defn run-qualification! [run-lean source generated]
  (when-not (str/starts-with? generated source)
    (reject! :fixture-source-mismatch {}))
  (let [{:keys [exit out] :as version} (run-lean ["--version"])]
    (when-not (and (= 0 exit) (str/starts-with? out (str "Lean (version " lean-version ",")))
      (reject! :unexpected-lean-version {:result version})))
  (let [dir (.toFile (Files/createTempDirectory "gesso-s0-" (make-array FileAttribute 0)))
        build! (fn [name content]
                 (let [file (io/file dir name)]
                   (spit file content :encoding "UTF-8")
                   (run-lean ["-DwarningAsError=true" (str "--root=" (.getAbsolutePath dir))
                              (.getAbsolutePath file)])))
        checks (apply str (for [theorem theorem-names]
                            (str "\n#print axioms Gesso.PropositionalV1." theorem "\n")))]
    (try
      (let [baseline (build! "Baseline.lean" (str generated checks))]
        (when-not (= 0 (:exit baseline))
          (reject! :baseline-build-failed {:result baseline}))
        (let [axioms (check-axioms! (str (:out baseline) "\n" (:err baseline)))
              mutants (mapv (fn [constructor]
                              (check-mutant! constructor
                                (build! (str "Omit" constructor ".lean")
                                        (fixture/omit-s0-case! source constructor))))
                            fixture/s0-cases)]
          {:lean-version lean-version :axioms axioms :rejected-mutants mutants :authority :none}))
      (finally
        (doseq [file (reverse (file-seq dir))] (io/delete-file file true))))))

(defn qualify! [_]
  (let [source (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
        output (ByteArrayOutputStream.)
        lean (or (System/getenv "LEAN") "lean")]
    (fixture/write-examples! output)
    (prn (run-qualification! #(apply shell/sh lean %) source (.toString output "UTF-8")))))
