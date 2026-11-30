(ns gesso.assurance.proof.claim-proof-binding
  "Diagnostic, generation-local binding for a real Claim preservation result.
   No certificate, external proof import, or admission authority."
  (:require [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.proof.unified-preservation :as preservation]))

(def operation (claim/alternative-id "helper-1" :accept))
(def obligation-id [:preservation :claim/nonnegative-revision])
(def ^:private original-checker preservation/check-unified-preservation!)
(def ^:private original-version preservation/unified-preservation-version)

(defn- reject! [reason]
  (throw (ex-info "Claim proof result is not current" {:reason reason})))

(defn- source! [model]
  (let [catalog (:catalog model)
        matches (filter #(= operation (:id %)) (:operations catalog))]
    (when-not (= 1 (count matches)) (reject! :missing-or-ambiguous-operation))
    {:construction (:construction (first matches))
     :initial-condition (:initial-condition catalog)
     :invariants (:invariants catalog)}))

(defn- check! [checker source]
  (let [report (checker source)
        rows (filter #(= obligation-id (:obligation-id %)) (:preservation-outcomes report))]
    (when-not (and (= preservation/report-type (:type report))
                   (= preservation/unified-preservation-version (:version report))
                   (= 1 (count rows))
                   (= :checked-conditional-inference (:status (first rows)))
                   (contains? (:conditionally-checked-preservation-ids report) obligation-id)
                   (= :none (:authority report))
                   (= :not-admitted (:admission report)))
      (reject! :selected-obligation-not-checked))
    report))

(defn bind!
  "Capture original model and checked result, not a caller-supplied proof report.
   generation is a trusted caller's opaque identity for this diagnostic session.
   Rechecking requires that same object and the exact source and checker."
  [model generation]
  (when-not (= Object (class generation)) (reject! :invalid-generation))
  (when-not (and (identical? original-checker preservation/check-unified-preservation!)
                 (= original-version preservation/unified-preservation-version))
    (reject! :checker-changed))
  (let [application (requirements/describe! model)
        source (source! model)
        checker original-checker
        version original-version
        result (check! checker source)
        observation {:application-id (:application-id application)
                     :application-fingerprint (:source-fingerprint application)
                     :operation operation :obligation-id obligation-id
                     :obligation-fingerprint (:obligation-fingerprint result)
                     :checker :gesso.assurance.proof/unified-preservation
                     :checker-version version :result-fingerprint (:fingerprint result)
                     :status :conditional-result-bound :authority :none
                     :open-meta-obligations (:open-meta-obligations result)}]
    {:observation observation
     :require-current!
     (fn [current-model current-generation]
       (when-not (identical? generation current-generation) (reject! :stale-generation))
       (when-not (and (identical? checker preservation/check-unified-preservation!)
                      (= version preservation/unified-preservation-version))
         (reject! :checker-changed))
       (let [current-source (source! current-model)]
         (when-not (= source current-source) (reject! :obligation-source-changed))
         (when-not (and (= model current-model)
                        (= application (requirements/describe! current-model)))
           (reject! :application-source-changed))
         (when-not (= result (check! checker current-source)) (reject! :proof-result-changed))
         observation))}))
