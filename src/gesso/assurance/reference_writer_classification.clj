(ns gesso.assurance.reference-writer-classification
  "Closed declared alternatives and reviewed mapped-policy branch inventory.
   Source coverage is not physical writer or temporal coverage."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [gesso.assurance.reference-recovery-projection :as projection]
            [gesso.assurance.reference-source-transition-argument :as commit]
            [gesso.assurance.reference-read-only-replay-argument :as replay]
            [gesso.assurance.reference-transition-argument :as transition])
  (:import (java.security MessageDigest) (java.util HexFormat)))

(def profile :conditional-declared-writer-classification-v1)
(def ^:private check-catalog projection/check-catalog!)
(def ^:private derive-commit commit/derive!)
(def ^:private derive-replay replay/derive!)
(def ^:private derive-transition transition/derive!)
(def ^:private reviewed-sources
  {"gesso/live/outbox/writer_policy.clj" "37ab4ba6a69bd778bb14abdcd97681b4a4f5c42ff2b2ddc2f3578dc805cdabea"
   "gesso/live/outbox/delivery.clj" "ba9fd70286c4c322314676dbbac9223f66f8a8f009a8b08b7bc4c9fccfc564e2"
   "gesso/live/core.clj" "d009b5bfa16ae6c0b3d4ab1795fc219be3738892104b8e8bafba1fa144865f27"
   "gesso/live/source.clj" "4afe52d94d00042cca32f2611d9fcc0f2b044a84cc0c9fbd256c941c887176dc"
   "gesso/live/dispatch.clj" "c9630e375f45a047f291fcd7927de5f472d3848553aadbe997197107bd25c2c2"
   "gesso/live/outbox/maintenance_policy.clj" "59e7463ada951a30944d189913f29399fd3217e6676c93b1ac3eb4db8490109b"
   "gesso/live/outbox/initialization.clj" "36aac083e410e05b806137bf4540559f1ef3d77d4284dc6f387604aff3d81de7"
   "gesso/assurance/reference_writer_code.clj" "d3b6237d5b5de8931367cd194b22dda9acad5becef13240fe4fd810ce3b1e595"
   "gesso/assurance/wire_edn.clj" "db6f9fcc860bbd8abcbf6482905beac165188e812ea8fba6d66c4d9aad021e9e"
   ;; v3260 adds the owned policy factory and selected maintenance helper.
   ;; v3268 extends custody without admitting a non-mapped initialization root.
   ;; v3346 binds the private activation check at acquisition and v3349
   ;; observes the exact owner under the retirement lock. Neither introduces
   ;; a policy branch; the selected qualification callback remains trusted.
   ;; v3379 reserves local provider paths through failed owner cleanup.
   ;; This is same-registry exclusion, not external writer exclusion.
   ;; v3441 checks selected raw config before acquisition, separately from
   ;; the installed comparison; no new writer policy branch.
   ;; v3442 binds the original selected verifier; no new writer branch.
   ;; v3446 passes exact assembly and delegate through the pre-acquisition
   ;; check, without adding any writer policy branch.
   ;; v3567 observes declared local store and exact fenced mapped owner.
   ;; v3568 observes the registered current mapped writer and code cut.
   ;; v3569 observes the selected actual provider listeners and network scope.
   ;; v3585 observes the existing owner-local retirement chain under its lock.
   ;; The trusted final observation adds no writer policy branch.
   ;; v3594 refuses owner-local retirement during the selected exercise.
   ;; The callback still uses the existing admitted HTTP/transaction paths;
   ;; no new policy branch or transaction authority is introduced.
   ;; The 2.2.1 host declares schema privately before installing any policy;
   ;; this precedes the initialization root and is not a post-root branch.
   "gesso/live/outbox/host.clj" "1a28d8872a7499cd911a873bc5ebc0159baba637f90b8e40d1394787d50a3175"
   "gesso/live/outbox/local_store_owner.clj" "fb2b60af3fb1fabe79e763a86bb0963f5470fffd939b5c7311d3b1311cb95515"
   "gesso/live/outbox/local_custody.clj" "00e765f3e382a954fb6faf1609cd70851cca54cf744c7f66e445f59fcec41bf5"
   "gesso/live/outbox/lifecycle.clj" "93390e2548f7a6b1836f61e888b9644bab20ea432f8c58ad75e7f73a7dd36d93"
   ;; The owner-local activation fence and concrete listener now participate
   ;; in the reviewed host boundary. Their digests are not runtime attestation.
   "gesso/live/outbox/activation.clj" "241881860341cb51285bd5650ed7e87b7b7227a489341b7f2bce74847af0ae3b"
   ;; v3424 bounds queued exchanges before Ring admission, rejects overflow
   ;; and clears unadmitted work after listener stop. No new writer branch.
   "gesso/live/outbox/http_jdk.clj" "e046cef1dfcc2dff0b076a6b2a6bca6476443fc22ae9a2f87151ce33b6797453"
   "gesso/live/outbox/http_listener.clj" "a83df61e56eb2b89dc7a5d5af1e4166082dc00786864a82209659e6942e5e750"
   "gesso/live/outbox/worker_capture.clj" "d521ae73e94a40260e566b80224d5d89713d6c765d40a5a3967ee162612d0f66"
   "gesso/live/outbox/biff.clj" "0b55fd108f787a14ad6373fe1aeaaee70902a0912b297bbb676f4153201ad111"
   ;; The exception capture now recognizes xtdb.api.error.Anomaly.
   "gesso/live/consistency/xtdb.clj" "86aacba921ba76f77d23b9eb342b92b75f6c35089ce9a61e8c40df16c8a99de4"})

(defn- reject! [reason]
  (throw (ex-info "Unqualified declared writer classification" {:reason reason})))

(defn- source-digest [path]
  (when-let [r (io/resource path)]
    (with-open [in (io/input-stream r)]
      (.formatHex (HexFormat/of)
                  (.digest (MessageDigest/getInstance "SHA-256") (.readAllBytes in))))))

(defn- boundaries! []
  (when-not (and (identical? check-catalog projection/check-catalog!)
                 (identical? derive-commit commit/derive!)
                 (identical? derive-replay replay/derive!)
                 (identical? derive-transition transition/derive!))
    (reject! :classification-boundary-replaced))
  (when-not (every? (fn [[path digest]] (= digest (source-digest path))) reviewed-sources)
    (reject! :unreviewed-writer-policy-source)))

(defn checked-reviewed-sources!
  "Return the pinned reviewed source inventory after checking its current
   resource bytes. This is not authentication of loaded executable code."
  []
  (boundaries!)
  reviewed-sources)

(defn- mapped-tables [coordinates]
  (into #{:gesso_commands}
        (keep (fn [[kind table]] (when (#{:document :nullable-document} kind) table)))
        (vals coordinates)))

(defn- policy-branches! [protected]
  ;; This inventory is a review of the pinned policy, not a fresh host survey.
  ;; Initialization is a root obligation, not an induction stutter step.
  (let [manifest #{:gesso_publication_manifests}
        worker #{:gesso_live_outbox}
        reserved (set/union manifest worker #{:gesso_initializations :gesso_transition_evidence})]
    (when (seq (set/intersection protected reserved))
      (reject! :protected-infrastructure-overlap))
    {:mapped-operation {:policy-kind :mapped-operation :effect :conditional-abstract-transition
                        :requires :exact-framed-handoff}
     :initializer {:policy-kind :initializer :effect :initial-root
                   :requires :guarded-seed-and-pinned-initial-readback}
     :manifest {:policy-kind :manifest :effect :infrastructure-establishment
                :write-tables manifest :requires :exact-source-manifest-establishment}
     :lease-acquisition {:policy-kind :worker :effect :conditional-mapped-stutter
                         :write-tables worker :activation :current-activated-generation :installed-origin :matched-scheduled-maintenance :installed-lineage :current-managed-lifecycle :requires :pending-row-cas-and-clock}
     :lease-reclaim {:policy-kind :worker :effect :conditional-mapped-stutter
                     :write-tables worker :activation :current-activated-generation :installed-origin :matched-scheduled-maintenance :installed-lineage :current-managed-lifecycle :requires :expired-lease-cas-and-clock}
     :dispatch-acknowledgment {:policy-kind :worker :effect :conditional-mapped-stutter
                               :write-tables worker :activation :current-activated-generation :installed-origin :matched-scheduled-maintenance :installed-lineage :current-managed-lifecycle :requires :current-lease-cas-and-receipt}}))

(defn- classify! [checked writes reads generic]
  (let [mappings (:operation-mappings checked)
        w (:alternatives writes) r (:alternatives reads)
        ids (set (keys mappings)) wi (set (keys w)) ri (set (keys r))
        expected-w (into #{} (keep (fn [[id m]] (when (seq (:write-coordinates m)) id))) mappings)]
    (when-not (and (= :matched (:status checked))
                   (= :conditional-catalog-commit-composition (:status writes))
                   (= :conditional-catalog-replay-derivation (:status reads))
                   (= :conditional-equational-derivation (:status generic))
                   (= :not-performed (:proof-discharge checked) (:proof-discharge writes)
                      (:proof-discharge reads) (:proof-discharge generic))
                   (= (:catalog-id checked) (:catalog-id writes) (:catalog-id reads))
                   (= (:catalog-fingerprint checked) (:catalog-fingerprint writes) (:catalog-fingerprint reads))
                   (seq wi) (seq ri) (= ids (set/union wi ri))
                   (empty? (set/intersection wi ri))
                   (= wi expected-w (set (vals (:case-alternatives checked))))
                   (= ri (:outside-fragment writes)))
      (reject! :incomplete-declared-alternative-partition))
    (doseq [[id a] (merge w r)]
      (let [m (mappings id) identity (:identity a)]
        (when-not (and (= id (:alternative-id identity))
                       (= (:catalog-id checked) (:catalog-id identity))
                       (= (:catalog-fingerprint checked) (:catalog-fingerprint identity))
                       (= (:mapping-fingerprint m) (:mapping-fingerprint identity))
                       (if (wi id)
                         (and (= :conditional-committed-transition-derivation (:status a))
                              (= id (get (:case-alternatives checked) (:case-key a))))
                         (and (= :conditional-read-only-transition-derivation (:status a))
                              (= #{} (:writes a)) (= {} (:write-coordinates m))
                              (= (:field-coordinates checked) (:frame-coordinates m))
                              (let [origin (w (get-in a [:origin :alternative-id]))]
                                (and origin (= (:identity origin) (:origin a))
                                     (= (:case-key origin) (:case-key a)))))))
          (reject! :classification-alternative-identity-mismatch))))
    (let [protected (mapped-tables (:field-coordinates checked))]
      {:declared-alternative-coverage :complete
       :journal-writing-alternatives wi :read-only-alternatives ri
       :alternative-identities (into {} (map (fn [[id a]] [id (:identity a)])) (merge w r))
       :protected-tables protected :reviewed-policy-branches (policy-branches! protected)
       :physical-step-classes {:committed-mapped :conditional-abstract-transition
                               :aborted-attempt :conditional-stutter
                               :committed-worker :conditional-mapped-stutter
                               :initialization :initial-root
                               :manifest :infrastructure-establishment}
       :nontransaction-observations #{:read-only-replay :locally-refused-submission}
       :remaining-conditions (set/union (:remaining-conditions checked)
                                        (:remaining-conditions writes) (:remaining-conditions reads)
                                        (disj (:remaining-general-conditions generic)
                                              :source-derived-put-image-satisfies-original-abstract-relation)
                                        #{:faithful-reviewed-policy-and-loaded-code
                                          :all-physical-writers-mediated-by-exact-installed-policy
                                          :exact-admitted-envelope-and-alternative-attribution
                                          :qualified-initialization-and-manifest-root
                                          :complete-committed-aborted-and-temporal-boundary-classification
                                          :maintenance-exact-footprint-and-provider-effect-correspondence
                                          :complete-admitted-writer-and-temporal-boundary-coverage})})))

(defn derive!
  "Re-derive the declared partition and pin the reviewed policy inventory.
   No report is an admission credential; raw writers and temporal effects
   are still open even if every declared alternative is classified."
  [source declarations fingerprint cases]
  (let [base {:profile profile :scope :original-declared-catalog-and-reviewed-policy-only
              :writer-coverage :not-established :universal-refinement :not-established
              :proof-discharge :not-performed :authority :none :certificate :not-issued}]
    (try
      (boundaries!)
      (let [args [source declarations fingerprint cases]
            result (classify! (apply check-catalog args) (apply derive-commit args)
                              (apply derive-replay args) (derive-transition))]
        (boundaries!)
        (merge base result {:status :conditional-declared-writer-classification
                            :catalog-fingerprint fingerprint :reviewed-sources reviewed-sources}))
      (catch clojure.lang.ExceptionInfo e
        (assoc base :status :not-established :reason (or (:reason (ex-data e)) :unqualified-classification))))))
