(ns gesso.assurance.example.claim-release-admission
  "Owner of the Operational candidate-to-private-installation decision.
   Production qualification is not yet implemented. No caller-supplied
   verifier, report or fixture credential can open this entry. Like the
   other in-process issuers, this boundary assumes trusted JVM code."
  (:require [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-boot :as boot]))

(def ^:private operational-scope :release-scope/operational)
(deftype ^:private CandidateAdmission [])
(def ^:private issued (java.util.WeakHashMap.))

(defn- refuse! [reason & [data]]
  (throw (ex-info "Claim release candidate admission refused."
                  (merge {:error/type ::admission-refused :reason reason}
                         data))))

(defn- require-qualified! [scope assessment qualify!]
  (when (or (seq (:missing assessment)) (seq (:unexpected assessment))
            (seq (get-in assessment [:blockers :evidence-subject-mismatches]))
            (not= {:profile :operational-release-qualification-required}
                  (:candidate-blockers assessment)))
    (refuse! :candidate-incomplete {:assessment assessment}))
  ;; Only the issuer's independent qualification mechanism can produce this
  ;; decision. The precheck itself never qualifies an offered duty.
  (let [required (get-in assessment [:requirements :required-evidence])
        qualification (qualify! assessment)]
    (when-not (and (seq required)
                   (= qualification {:scope scope :assessment assessment
                                     :qualified-duties required}))
      (refuse! :qualification-incomplete {:assessment assessment})))
  assessment)

(defn- issue! [scope current! qualify! options]
  (let [assessment (require-qualified! scope (current!) qualify!)
        handle (CandidateAdmission.)]
    (locking issued
      (.put issued handle {:scope scope :assessment assessment
                           :current! current! :qualify! qualify! :options options}))
    handle))

(defn- consume! [scope handle]
  (when-not (instance? CandidateAdmission handle) (refuse! :unissued-admission))
  (let [entry (locking issued
                (let [entry (.get issued handle)]
                  (when-not entry (refuse! :unissued-admission))
                  (when-not (= scope (:scope entry)) (refuse! :wrong-admission-scope))
                  ;; A failed or successful acquisition requires a new decision.
                  (.remove issued handle)
                  entry))
        {:keys [assessment current! qualify! options]} entry
        current (current!)]
    (when-not (= assessment current) (refuse! :candidate-changed))
    (require-qualified! scope current qualify!)
    (boot/install-private! options)))

(defn- qualify-operational! [_assessment]
  ;; No independent production qualification mechanism has been connected.
  ;; In particular, never promote selected observations or fixture receipts.
  nil)

(defn admit-operational!
  "Reconstruct the actual candidate and require independent qualification.
   Throws typed refusal before acquiring a host until qualification exists."
  [root bound attempt options submitted]
  (issue! operational-scope
          #(evidence/assess-operational-admission! root bound attempt options submitted)
          qualify-operational! options))

(defn install-admitted!
  "Consume an exact, current Operational admission once. Acquisition uses
   the captured options, not caller replacements, and remains private.
   This entry neither activates the owner nor declares Operational completion."
  [handle]
  (consume! operational-scope handle))
