(ns gesso.assurance.example.claim-managed-custody-qualification
  "Consume a narrowly scoped decision from the independently provisioned
   managed-execution owner and separately provisioned deployment reviewer.
   The owners and their key custody are trusted
   deployment premises, not facts established by an Ed25519 signature."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [gesso.assurance.wire-edn :as wire]
            [gesso.assurance.writer-isolation-requirements :as writer]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-run :as run])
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
(def ^:private retry-decision-format :gesso.assurance/managed-custody-decision-v2)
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

(def ^:private retry-observations
  #{:predecessor-worker-confinement :predecessor-descendant-termination
    :predecessor-stopped-before-fresh-full-rerun})

(defn- instant<=? [a b]
  (and (string? a) (string? b)
       (not (.isAfter (Instant/parse a) (Instant/parse b)))))

(defn- decision-after-retirement? [assessment issued-at]
  ;; A terminal job receipt precedes wrapper exit and native retirement.
  ;; Check every retained phase, including idle workers, not just job owners.
  ;; These timestamps constrain the signed claim; they do not prove custody.
  (try
    (let [{:keys [managed-source attempt-input worker-records]} (subject assessment)
          receipts (:receipts attempt-input)
          phase-times (mapv (fn [[report field]]
                              (mapv field (get-in worker-records [report :phases])))
                            [[:supervisor-observations :exit-observed-at]
                             [:native-observations :retired-at]
                             [:zfs-observations :retired-at]])]
      (and (seq receipts) (every? seq phase-times)
           (instant<=? (get-in managed-source [:preflight :completed-at]) issued-at)
           (every? #(instant<=? % issued-at)
                   (concat (map :completed-at receipts) (mapcat identity phase-times)))))
    (catch Exception _ false)))

(defn- retry-matched? [assessment retry]
  ;; Recollect the predecessor on the same original plan and artifact.
  ;; Never carry any predecessor result into the successful basket.
  (try
    (let [{:keys [previous-run-id attempt-input stopped-at observations]} retry
          {:keys [origin binding]} assessment
          current (get-in assessment [:candidate-evidence :collected-attempt])
          current-source (:managed-source current)
          previous-source (:managed-source attempt-input)
          plan (get-in current [:run :plan])
          manifest (:manifest attempt-input)
          report (:supervisor-report attempt-input)
          receipts (:receipts attempt-input)]
      (and (= #{:previous-run-id :attempt-input :stopped-at :observations} (set (keys retry)))
           (= retry-observations observations)
           (= (:retained-workspaces assessment) (get-in assessment [:candidate-evidence :retained-workspaces]))
           (= (:worker-records assessment) (get-in assessment [:candidate-evidence :worker-records]))
           (string? previous-run-id) (not= previous-run-id (:run-id binding))
           (= 2 (:version manifest)) (= 18 (count (:jobs manifest)))
           (#{:fail :incomplete} (:overall report))
           ;; A merely prepared, never-started basket is not an adverse run.
           (or (some #(contains? #{:failed :timed-out :aborted :execution-error} (:status %)) receipts)
               (some #(and (not= :passed (:status %)) (:start-evidence %)) (:jobs report)))
           (not= (:ygg-run-id previous-source) (:ygg-run-id current-source))
           (not= (:ygg-snapshot previous-source) (:ygg-snapshot current-source))
           (empty? (set/intersection (set (map :guid (:clones previous-source)))
                                     (set (map :guid (:clones current-source)))))
           (instant<=? (get-in previous-source [:preflight :completed-at]) stopped-at)
           (every? #(instant<=? (:completed-at %) stopped-at) receipts)
           (every? #(instant<=? (:started-at %) stopped-at) (keep :start-evidence (:jobs report)))
           (instant<=? stopped-at (get-in current-source [:preflight :completed-at]))
           (let [prior (run/bind-run! plan previous-run-id (:revision binding) (:environment binding)
                                      (get-in binding [:artifact-binding :receipt]))
                 prior-binding (:binding prior)]
             (and (= (dissoc binding :run-id :run-fingerprint)
                     (dissoc prior-binding :run-id :run-fingerprint))
                  (= previous-source (managed/verify-source! prior-binding origin manifest previous-source))
                  (let [recollected (run/collect! prior origin (managed/basket-path origin previous-source))]
                    (and (= prior (:run recollected))
                         (= previous-source (:managed-source recollected))
                         (= attempt-input (:attempt-input recollected))
                         (= (:overall report) (:shard-overall recollected))))))))
    (catch Exception _ false)))

(defn retry-subject
  "Select the exact predecessor fields shared by review and admission.
   This describes the requested scope and confers no trust."
  [previous-attempt stopped-at]
  {:previous-run-id (get-in previous-attempt [:binding :run-id])
   :attempt-input (:attempt-input previous-attempt)
   :stopped-at stopped-at :observations retry-observations})

(defn retry-review-request!
  "Describe the v2 review of an unsuccessful predecessor and fresh full rerun.
   The stopped-at instant and observations need independent owner verification."
  [assessment previous-attempt stopped-at]
  (let [base (review-request! assessment)
        retry (retry-subject previous-attempt stopped-at)]
    (require! (retry-matched? assessment retry) :retry-evidence-mismatch)
    (assoc base :decision-format retry-decision-format :retry retry)))

(defn- read-signed-record! [{:keys [key decision]}]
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
    (checked :invalid-decision-record #(read-one payload))))

(defn- verify-decision [assessment provision expected-retry]
  (require! (eligible? assessment) :ineligible-assessment)
  (let [{:keys [issued-at valid-until] :as record} (read-signed-record! provision)]
      (require! (and record (contains? #{decision-format retry-decision-format} (:format record))
                     (= record (cond-> {:format (:format record)
                                        :subject (:subject record)
                                        :decision :accepted
                                        :observations required-observations
                                        :issued-at issued-at :valid-until valid-until}
                                 (= retry-decision-format (:format record)) (assoc :retry (:retry record)))))
                :invalid-decision-record)
      (require! (= (:subject record) (subject assessment)) :subject-mismatch)
      (require! (and (string? issued-at) (string? valid-until)) :invalid-decision-time)
      (let [issued (checked :invalid-decision-time #(Instant/parse issued-at))
            expires (checked :invalid-decision-time #(Instant/parse valid-until))
            now (Instant/now)]
        (require! (not (.isAfter issued now)) :decision-not-yet-valid)
        (require! (.isAfter expires now) :decision-expired)
        (require! (decision-after-retirement? assessment issued-at)
                  :decision-before-managed-retirement)
        (let [retry? (= retry-decision-format (:format record))]
          (when (some? expected-retry)
            (require! (and retry? (= expected-retry (:retry record))) :retry-subject-mismatch))
          (when retry?
            (require! (and (retry-matched? assessment (:retry record))
                           (instant<=? (get-in record [:retry :stopped-at]) issued-at))
                      :retry-evidence-mismatch)
            ;; Recollection can take time. The independently provisioned
            ;; decision is outside the candidate's own freshness checks.
            (require! (= record (read-signed-record! provision))
                      :decision-changed-during-retry)
            (require! (.isAfter expires (Instant/now)) :decision-expired))
          (cond-> {:workspace-custody :independently-qualified
                   :trust-premise :independently-provisioned-managed-execution-owner
                   :valid-until valid-until}
            retry? (assoc :managed-retry :matched))))))

(defn qualify!
  "Read the owner's current signed decision, independently of caller-provided
   references. A match qualifies only the managed workspace custody premise,
   conditional on the provisioned owner's independent observation and key
   custody. Version 2 additionally checks the separately retained adverse
   attempt. Neither decision alone discharges packet 61.
   Refusals contain a bounded reason, never key material or decision contents."
  ([assessment] (qualify! assessment nil))
  ([assessment expected-retry]
   (try
     (verify-decision assessment provisioned expected-retry)
     (catch Exception e
       {:workspace-custody :unqualified
        :custody-refusal (or (::refusal (ex-data e)) :verification-error)}))))

;; Distinct provision: a managed-execution signature never grants deployment
;; approval. The trusted launcher provisions the independent deployment owner.
(def ^:private deployment-provisioned
  {:key (System/getProperty "gesso.operational.deployment.public-key")
   :decision (System/getProperty "gesso.operational.deployment.decision")
   :closed-decision (System/getProperty "gesso.operational.deployment.closed-decision")})

(def completion-decision-format :gesso.assurance/deployment-completion-decision-v1)
(def completion-review-scope :acquisition-through-selected-completion)

(defn completion-review-subject!
  "Require the original five writer propositions and an exact EDN transport.
   This is a review of the observed prefix, never the full lifecycle duty."
  [subject]
  (let [premises (into {} (map (fn [[id proposition dependencies]]
                               [id {:proposition [proposition] :dependencies dependencies
                                    :required-subject :exact-installed-deployment
                                    :required-interval :one-owned-generation-from-acquisition-through-close}]))
                       (writer/specifications))
        duties (set (map #(vector :writer-premise %) (keys premises)))]
    (require! (and (= premises (:required-writer-premises subject))
                   (= duties (:matched-writer-premises subject))
                   (= duties (into #{} (filter #(= :writer-premise (first %))) (:required-evidence subject))))
              :writer-premises-mismatch)
    (require! (and (string? (:completed-at subject))
                   (checked :invalid-completion-time #(Instant/parse (:completed-at subject))))
              :invalid-completion-time)
    (require! (= subject (checked :unserializable-completion-subject
                                  #(read-one (.getBytes (wire/encode subject) StandardCharsets/UTF_8))))
              :unserializable-completion-subject)
    subject))

(defn qualify-completion!
  "Authenticate an independently signed review of an exact current completion
   subject, conditional on trusted deployment owner and key custody. No caller
   key override and no assertion about the still-unobserved drain/close suffix."
  [subject]
  (try
    (completion-review-subject! subject)
    (let [{:keys [issued-at valid-until] :as record} (read-signed-record! deployment-provisioned)]
      (require! (= record {:format completion-decision-format
                           :subject (:subject record) :decision :accepted
                           :review-scope completion-review-scope
                           :observations (:matched-writer-premises subject)
                           :issued-at issued-at :valid-until valid-until})
                :invalid-decision-record)
      (require! (= subject (:subject record)) :subject-mismatch)
      (require! (and (string? issued-at) (string? valid-until)) :invalid-decision-time)
      (let [issued (checked :invalid-decision-time #(Instant/parse issued-at))
            expires (checked :invalid-decision-time #(Instant/parse valid-until))
            completed (Instant/parse (:completed-at subject))
            now (Instant/now)]
        (require! (not (.isBefore issued completed)) :decision-before-completion)
        (require! (not (.isAfter issued now)) :decision-not-yet-valid)
        (require! (.isAfter expires now) :decision-expired)
        {:deployment-review :independently-approved
         :review-scope completion-review-scope
         :trust-premise :independently-provisioned-deployment-owner
         :issued-at issued-at :valid-until valid-until}))
    (catch Exception e
      {:deployment-review :unqualified
       :custody-refusal (or (::refusal (ex-data e)) :verification-error)})))

(def closed-decision-format :gesso.assurance/deployment-closed-decision-v1)
(def closed-review-scope :one-owned-generation-from-acquisition-through-close)

(defn closed-review-subject!
  "Validate the transport and selected close observations. Only the original
   registered owner may supply this subject to the completion consumer."
  [{:keys [active-prefix prefix-approval retirement] :as subject}]
  (completion-review-subject! active-prefix)
  (let [activation (get-in active-prefix [:active-owner :activation])
        {:keys [began-at closed-at]} retirement
        {:keys [issued-at valid-until]} prefix-approval]
    (require! (and (= #{:active-prefix :prefix-approval :retirement} (set (keys subject)))
                   (= retirement {:status :selected-drain-and-close-observed
                                  :source-id (:source-id activation)
                                  :worker-ref (:worker-ref activation)
                                  :began-at began-at :closed-at closed-at
                                  :worker-status :stopped :http-admission :closed
                                  :listener :drained :live :closed :native-stop :returned})
                   (some? (:source-id activation)) (some? (:worker-ref activation)))
              :closed-witness-mismatch)
    (require! (= prefix-approval {:deployment-review :independently-approved
                                  :review-scope completion-review-scope
                                  :trust-premise :independently-provisioned-deployment-owner
                                  :issued-at issued-at :valid-until valid-until})
              :prefix-approval-mismatch)
    (require! (checked :invalid-closed-interval
                       #(and (instant<=? (:completed-at active-prefix) issued-at)
                             (instant<=? issued-at began-at)
                             (string? valid-until)
                             (.isBefore (Instant/parse began-at) (Instant/parse valid-until))
                             (instant<=? began-at closed-at)))
              :invalid-closed-interval)
    (require! (= subject (checked :unserializable-closed-subject
                                  #(read-one (.getBytes (wire/encode subject) StandardCharsets/UTF_8))))
              :unserializable-closed-subject)
    subject))

(defn qualify-closed!
  "Verify the independent deployment review of the exact closed generation.
   A signature authenticates an external premise, not continuous isolation
   by itself. No authority for another deployment follows from this result."
  [subject]
  (try
    (closed-review-subject! subject)
    (let [duties (get-in subject [:active-prefix :matched-writer-premises])
          {:keys [issued-at valid-until] :as record}
          (read-signed-record! (assoc deployment-provisioned :decision (:closed-decision deployment-provisioned)))]
      (require! (= record {:format closed-decision-format
                           :subject (:subject record) :decision :accepted
                           :review-scope closed-review-scope :observations duties
                           :issued-at issued-at :valid-until valid-until})
                :invalid-decision-record)
      (require! (= subject (:subject record)) :subject-mismatch)
      (require! (and (string? issued-at) (string? valid-until)) :invalid-decision-time)
      (let [issued (checked :invalid-decision-time #(Instant/parse issued-at))
            expires (checked :invalid-decision-time #(Instant/parse valid-until))
            closed (Instant/parse (get-in subject [:retirement :closed-at]))
            now (Instant/now)]
        (require! (not (.isBefore issued closed)) :decision-before-close)
        (require! (not (.isAfter issued now)) :decision-not-yet-valid)
        (require! (.isAfter expires now) :decision-expired)
        {:deployment-review :independently-approved
         :review-scope closed-review-scope
         :trust-premise :independently-provisioned-deployment-owner
         :issued-at issued-at :valid-until valid-until}))
    (catch Exception e
      {:deployment-review :unqualified
       :custody-refusal (or (::refusal (ex-data e)) :verification-error)})))
