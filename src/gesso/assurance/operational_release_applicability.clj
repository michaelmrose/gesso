(ns gesso.assurance.operational-release-applicability
  "Selected issuer resource origins and current conditional evidence (36).
   Honest JVM/source observations, not loaded-bytecode attestation."
  (:require [clojure.java.io :as io]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-rule-readers :as readers]))

(def issuer-resources
  #{"gesso/assurance/example/claim_release_admission.clj"
    "gesso/assurance/example/claim_release_evidence.clj"
    "gesso/assurance/example/claim_candidate_evidence.clj"
    "gesso/assurance/example/claim_profile_run.clj"
    "gesso/assurance/example/claim_managed_custody_qualification.clj"
    "gesso/assurance/example/claim_boot.clj"
    "gesso/assurance/example/claim_model.clj"
    "gesso/assurance/operational_release_applicability.clj"
    "gesso/assurance/operational_test_floors.clj"
    "gesso/assurance/operational_release_build.clj"
    "gesso/model/inductive_plan.clj"
    "gesso/assurance/proof/certificate.clj"
    "gesso/assurance/proof/induction.clj"
    "gesso/assurance/proof/induction_dependency.clj"
    "gesso/assurance/proof/application_dependency.clj"
    "gesso/assurance/proof/unified_preservation.clj"
    "gesso/assurance/proof/kernel.clj"})

(defn observe! [root binding]
  (let [root (.getCanonicalFile (io/file root))
        src (io/file root "src")
        before (inputs/tree-identity! src)
        resources (into {} (for [path issuer-resources]
                            (let [file (io/file src path)
                                  urls (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) path)))
                                  url (first urls)]
                              (when-not (and (= 1 (count urls)) (= "file" (.getProtocol url))
                                             (= file (.getCanonicalFile file) (io/file (.toURI url))))
                                (throw (ex-info "Issuer resource origin mismatch." {:resource path})))
                              [path (inputs/file-identity! file)])))]
    (when-not (= before (inputs/tree-identity! src))
      (throw (ex-info "Issuer source cut changed." {})))
    {:scope :reviewed-issuer-source-v1 :revision (:revision binding)
     :run-fingerprint (:run-fingerprint binding) :source-tree before :resources resources}))

(defn candidate-observation [root binding]
  ;; Missing evidence remains diagnostic; never manufacture a source cut.
  (try (observe! root binding) (catch Exception _ nil)))

(def proof-keys
  [:catalog-fingerprint :induction-fingerprint :original-open-obligations
   :open-obligations :open-premises :transaction-authority :runtime-induction-gating])

(defn proof-cut [proof] (select-keys proof proof-keys))

(defn- sha? [x] (and (string? x) (boolean (re-matches #"[0-9a-f]{64}" x))))
(defn- file-id? [x]
  (and (= #{:size :sha256} (set (keys x))) (pos-int? (:size x)) (sha? (:sha256 x))))

(defn- proof-matches? [proof]
  (and (= proof (proof-cut proof))
       (every? #(and (string? %) (re-matches #"sha256:[0-9a-f]{64}" %))
               ((juxt :catalog-fingerprint :induction-fingerprint) proof))
       (map? (:original-open-obligations proof)) (seq (:original-open-obligations proof))
       (= :none (:transaction-authority proof))
       (= :not-established (:runtime-induction-gating proof))))

(def required-tests
  {"gesso.assurance.proof.claim-proof-binding-test"
   #{"real-claim-preservation-result-is-bound-to-exact-source-and-generation"}
   "gesso.assurance.proof.certificate-test"
   #{"stale-proof-source-fails-after-valid-change-in-derivation"
     "stale-graph-dependency-rejects-freshness-even-with-identical-proof"
     "copied-certificate-description-and-unissued-handles-do-not-authenticate"
     "source-revalidation-rejects-copied-identity-stamps"}
   "gesso.assurance.proof.kernel-acceptance-rejection-correspondence-test"
   #{"cached-reports-are-not-alternate-proof-sources"
     "changing-source-after-acceptance-rechecks-instead-of-replaying-report"}
   "gesso.assurance.example.reservation-rebuild-test"
   #{"source-change-rebuilds-only-valid-dependencies"}
   "gesso.assurance.application-induction-mutation-test"
   #{"earlier-report-becomes-stale-when-the-host-snapshot-changes"}})

(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding candidate report]
  (let [cut (:issuer-source candidate)
        tree (:source-tree cut)
        source-entries (get-in candidate [:release-build :snapshot :source :classpath])
        proof (get-in candidate [:candidate :conditional-induction])]
    (and (= #{:scope :source :conditional-induction :tests} (set (keys report)))
         (= :reviewed-release-applicability-v1 (:scope report))
         (= #{:scope :revision :run-fingerprint :source-tree :resources} (set (keys cut)))
         (= :reviewed-issuer-source-v1 (:scope cut))
         (string? (:revision binding)) (= (:revision binding) (:revision cut))
         (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint cut))
         (= cut (:source report))
         (= #{:files :sha256} (set (keys tree))) (pos-int? (:files tree)) (sha? (:sha256 tree))
         (= [[[:checkout "src"] [:directory tree]]]
            (filterv #(= [:checkout "src"] (first %)) source-entries))
         (= issuer-resources (set (keys (:resources cut))))
         (every? file-id? (vals (:resources cut)))
         (proof-matches? proof) (= proof (:conditional-induction report))
         (readers/complete-tests? required-test-ids (:tests report)))))
