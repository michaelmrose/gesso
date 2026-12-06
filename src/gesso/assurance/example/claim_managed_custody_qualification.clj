(ns gesso.assurance.example.claim-managed-custody-qualification
  "Consume a narrowly scoped decision from the independently provisioned
   managed-execution owner. The owner and its key custody are trusted
   deployment premises, not facts established by an Ed25519 signature."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [java.io PushbackReader StringReader]
           [java.nio.charset StandardCharsets]
           [java.security KeyFactory Signature]
           [java.security.spec X509EncodedKeySpec]
           [java.time Instant]
           [java.util Base64]))

;; Provisioned by the trusted admission launcher before this namespace loads,
;; not by the application, a collected basket, or an admission request. No
;; default key, implicit trust in a basket file, or per-call key override.
(def ^:private provisioned
  {:key (System/getProperty "gesso.operational.custody.public-key")
   :decision (System/getProperty "gesso.operational.custody.decision")})

(defn- subject [assessment]
  {:origin (:origin assessment)
   :binding (:binding assessment)
   :managed-source (get-in assessment [:collection-evidence :managed-source])
   :attempt-input (get-in assessment [:candidate-evidence :collected-attempt :attempt-input])
   :retained-workspaces (:retained-workspaces assessment)
   :worker-records (:worker-records assessment)})

(defn- eligible? [assessment]
  (let [{:keys [origin binding managed-source attempt-input retained-workspaces worker-records]}
        (subject assessment)]
    (and (string? origin) (seq origin) (seq binding) (seq managed-source)
         (= managed-source (:managed-source attempt-input))
         (= :managed-recollected (get-in assessment [:collection-evidence :status]))
         (= :not-observed (get-in assessment [:collection-evidence :boundary :workspace]))
         (= :current-mounts-matched (:status retained-workspaces))
         (= :terminal-records-matched (:status worker-records))
         (= :wrapper-records-matched (get-in worker-records [:supervisor-observations :status]))
         (= :boundary-records-matched (get-in worker-records [:native-observations :status]))
         (= :dataset-records-matched (get-in worker-records [:zfs-observations :status]))
         (= :phase-pairs-matched (get-in worker-records [:namespace-observations :status]))
         (= :dispatch-records-matched (get-in worker-records [:namespace-execution-observations :status])))))

(defn- read-bounded [file limit]
  (with-open [stream (io/input-stream file)]
    (let [bytes (.readNBytes stream (inc limit))]
      (when (<= (alength bytes) limit) bytes))))

(defn- read-one [bytes]
  (with-open [reader (PushbackReader. (StringReader. (String. ^bytes bytes StandardCharsets/UTF_8)))]
    (let [eof (Object.)
          value (edn/read {:eof eof} reader)]
      (when (and (map? value) (identical? eof (edn/read {:eof eof} reader))) value))))

(defn- require! [condition reason]
  (when-not condition
    (throw (ex-info "Managed custody qualification refused."
                    {::refusal reason}))))

(defn- checked [reason f]
  (try (f)
       (catch Exception _ (require! false reason))))

(def ^:private decision-format :gesso.assurance/managed-custody-decision-v1)
(def ^:private required-observations
  #{:historical-workspace-custody :worker-confinement :descendant-termination})

(defn review-request!
  "Describe exactly what the independent execution owner must review.
   This unsigned request is not a decision, proof of custody or authority."
  [assessment]
  (require! (eligible? assessment) :ineligible-assessment)
  {:decision-format decision-format
   :subject (subject assessment)
   :required-observations required-observations
   :status :independent-review-required
   :authority :none})

(defn- verify-decision [assessment {:keys [key decision]}]
  (require! (eligible? assessment) :ineligible-assessment)
  (require! (some? key) :public-key-not-provisioned)
  (require! (and (string? key) (<= 1 (count key) 512)) :invalid-public-key)
  (require! (some? decision) :decision-not-provisioned)
  (require! (and (string? decision) (.isAbsolute (io/file decision))) :invalid-decision-path)
  (let [public-key (checked :invalid-public-key
                           #(.generatePublic (KeyFactory/getInstance "Ed25519")
                                             (X509EncodedKeySpec. (.decode (Base64/getDecoder) ^String key))))
        payload (checked :decision-unreadable #(read-bounded decision (* 16 1024 1024)))
        signature (checked :signature-unreadable #(read-bounded (str decision ".sig") 64))]
    (require! payload :decision-too-large)
    (require! (and signature (= 64 (alength signature))) :invalid-signature-length)
    (require! (checked :signature-verification-error
                        #(let [verifier (Signature/getInstance "Ed25519")]
                           (.initVerify verifier public-key)
                           (.update verifier ^bytes payload)
                           (.verify verifier ^bytes signature)))
              :signature-mismatch)
    (let [{:keys [issued-at valid-until] :as record}
          (checked :invalid-decision-record #(read-one payload))]
      (require! (and record (= record {:format decision-format
                                       :subject (:subject record)
                                       :decision :accepted
                                       :observations required-observations
                                       :issued-at issued-at :valid-until valid-until}))
                :invalid-decision-record)
      (require! (= (:subject record) (subject assessment)) :subject-mismatch)
      (require! (and (string? issued-at) (string? valid-until)) :invalid-decision-time)
      (let [issued (checked :invalid-decision-time #(Instant/parse issued-at))
            expires (checked :invalid-decision-time #(Instant/parse valid-until))
            now (Instant/now)]
        (require! (not (.isAfter issued now)) :decision-not-yet-valid)
        (require! (.isAfter expires now) :decision-expired)
        {:workspace-custody :independently-qualified
         :trust-premise :independently-provisioned-managed-execution-owner
         :valid-until valid-until}))))

(defn qualify!
  "Read the owner's current signed decision, independently of caller-provided
   references. A match qualifies only the managed workspace custody premise,
   conditional on the provisioned owner's independent observation and key
   custody. It cannot discharge packet 61 or any other original duty alone.
   Refusals contain a bounded reason, never key material or decision contents."
  [assessment]
  (try
    (verify-decision assessment provisioned)
    (catch Exception e
      {:workspace-custody :unqualified
       :custody-refusal (or (::refusal (ex-data e)) :verification-error)})))
