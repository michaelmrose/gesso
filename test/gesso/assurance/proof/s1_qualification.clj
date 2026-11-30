(ns gesso.assurance.proof.s1-qualification
  "Exact-subject independent build; diagnostic only, not admission evidence."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [gesso.assurance.proof.formal-formula-v1-fixture :as fixture]
            [gesso.assurance.proof.s0-qualification :as s0])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]))

;; Review this identity explicitly when the formal subject or fixture changes.
(def subject
  {:schema :gesso.formal/propositional-v1-s1
   :source-sha256 "39270df748c89ab1955d6ba71958a486c54fb4786f5782d28e6ce254c581d3f4"
   :generated-sha256 "2c3310b66c8b36e607bebac06470efcaa3bb3722a31d8bebd4bb929fee6f22f8"
   :imports ["Init"] :lean-version s0/lean-version
   :allowed-axioms s0/allowed-axioms})

(defn sha256 [^String text]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256")
                       (.getBytes text StandardCharsets/UTF_8))))

(def statements
  {"step_sound" "∀ (Γ : PremiseEnv) (sources : List Formula) (goal : Formula), Step Γ sources goal → Entails Γ sources goal"
   "accepted_derivation_sound" "∀ (Γ : PremiseEnv) (lines : List TrackedLine) (goal : Formula), AcceptedDerivation Γ lines goal → Entails Γ [] goal"})

(def audited-theorems (conj s0/theorem-names "accepted_derivation_sound"))

(defn- reject! [reason data]
  (throw (ex-info "S1 qualification blocked" (assoc data :reason reason))))

(defn verify-subject! [source generated]
  (when-not (= (:source-sha256 subject) (sha256 source))
    (reject! :formal-source-mismatch {}))
  (when-not (and (str/starts-with? generated source)
                 (= (:generated-sha256 subject) (sha256 generated)))
    (reject! :generated-fixture-mismatch {})))

(defn- ascribe [statement term]
  (str "\nexample : " statement " := @" term "\n"))

(defn baseline-checks []
  (str (apply str (for [[name statement] (sort-by key statements)]
                    (ascribe statement (str "Gesso.PropositionalV1." name))))
       (apply str (for [name audited-theorems]
                    (str "\n#print axioms Gesso.PropositionalV1." name "\n")))))

(defn type-mutants []
  ;; Both controls use the unchanged formal model. The weaker theorem is
  ;; independently well-typed, but is not the required result.
  {"MissingAcceptance" (ascribe
                         "∀ (Γ : PremiseEnv) (lines : List TrackedLine) (goal : Formula), Entails Γ [] goal"
                         "Gesso.PropositionalV1.accepted_derivation_sound")
   "WeakerTheorem" (str "\ntheorem weaker_s1 (Γ : PremiseEnv) (lines : List TrackedLine) (goal : Formula) (_accepted : AcceptedDerivation Γ lines goal) : True := True.intro\n"
                        (ascribe (get statements "accepted_derivation_sound") "weaker_s1"))})

(defn check-type-mutant! [name {:keys [exit out err] :as result}]
  (let [output (str out "\n" err)
        errors (filter #(str/includes? % "error:") (str/split-lines output))]
    (when-not (and (= 1 exit) (= 1 (count errors))
                   (str/includes? (first errors) (str name ".lean:"))
                   (str/includes? (str/lower-case output) "type mismatch"))
      (reject! :unqualified-type-mutant {:name name :result result}))
    name))

(defn run-qualification! [run-lean source generated]
  (verify-subject! source generated)
  (let [{:keys [exit out] :as version} (run-lean ["--version"])]
    (when-not (and (= 0 exit) (str/starts-with? out (str "Lean (version " (:lean-version subject) ",")))
      (reject! :unexpected-lean-version {:result version}))
    (let [dir (.toFile (Files/createTempDirectory "gesso-s1-" (make-array FileAttribute 0)))
          build! (fn [name content]
                   (let [file (io/file dir (str name ".lean"))]
                     (spit file content :encoding "UTF-8")
                     (run-lean ["-DwarningAsError=true" (str "--root=" (.getAbsolutePath dir))
                                (.getAbsolutePath file)])))]
      (try
        (let [baseline (build! "Baseline" (str generated (baseline-checks)))]
          (when-not (= 0 (:exit baseline))
            (reject! :baseline-build-failed {:result baseline}))
          (let [axioms (s0/check-axioms! audited-theorems (str (:out baseline) "\n" (:err baseline)))
                mutants (mapv (fn [[name suffix]]
                                (check-type-mutant! name (build! name (str generated suffix))))
                              (sort-by key (type-mutants)))]
            {:subject subject :statements statements :checker-version (str/trim out)
             :axioms axioms :rejected-type-mutants mutants :authority :none}))
        (finally
          (doseq [file (reverse (file-seq dir))] (io/delete-file file true)))))))

(defn qualify! [_]
  (let [source (slurp "formal/PropositionalV1.lean" :encoding "UTF-8")
        output (ByteArrayOutputStream.)
        lean (or (System/getenv "LEAN") "lean")]
    (fixture/write-examples! output)
    (prn (run-qualification! #(apply shell/sh lean %) source (.toString output "UTF-8")))))
