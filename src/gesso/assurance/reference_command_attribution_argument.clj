(ns gesso.assurance.reference-command-attribution-argument
  "Selected conditional attribution support, not an authentication checker."
  (:require [clojure.java.io :as io]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.reference-command-authority :as authority]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox.http-route :as route])
  (:import (java.security MessageDigest) (java.util HexFormat)))

(def profile :conditional-selected-command-attribution-v1)
(def ^:private reviewed-sources
  {"gesso/live/optimistic/server.clj" "7e9c7f00bb29e3b89d11bdad16d31fd760af84029181d2eb5a07d2ce391b740c"
   ;; v3344 refuses a disappeared principal only before authority entry;
   ;; the original context binding and post-entry failure semantics remain.
   "gesso/live/outbox/http_operation.clj" "ca006dd8d98dc89c95eece2a0874d5b38770fe4aa41f08127d6e4a0a85963e3d"
   "gesso/live/outbox/http_route.clj" "60ba3b739da635767c3518085a1230d64997da869c6cf5f56b586aab16e41eef"
   "gesso/live/optimistic/resolved_operation.clj" "14f95bfa69770e91b8a9c720d2dae3d4f6b97c0c7b8e0331179e185d4d707b81"
   "gesso/live/outbox/model_publication.clj" "43dd7efbef7e08c3d557254740cc3303501a6089f7255326adbe1997a6fe5ae6"
   ;; v3671 reads clock-qualified retained transactions, preserving the
   ;; exact-key matching, competing-abort refusal and physical row checks.
   "gesso/assurance/reference_mapped_submission.clj" "96f3bf399c9726f77791ba9b9b6686181c9138a9fa5d164133212e1211242e66"
   "gesso/assurance/reference_mapped_observed_recovery.clj" "341356221ceab527ca9a3b5ed2c991232b161b0e0007fe8019309c72e43cda5a"
   "gesso/assurance/reference_command_authority.clj" "a092914c7a339a4b2fe424071c2d51e33858d8e336f7dc728c622a01eee964f5"})
(def ^:private boundaries
  (into {} (map (juxt identity deref))
        [#'authority/describe! #'assumption/describe-assumption
         #'route/authority-binding? #'route/authority-acceptance?
         #'identity/principal? #'identity/command-id? #'identity/execution-id?]))

(defn- require! [condition reason]
  (when-not condition
    (throw (ex-info "Unqualified selected command attribution" {:reason reason}))))

(defn- boundaries! []
  (require! (every? (fn [[v f]] (identical? f @v)) boundaries)
            :command-attribution-boundary-replaced)
  (doseq [[path digest] reviewed-sources]
    (let [resource (io/resource path)]
      (require! (and resource (= digest (with-open [in (io/input-stream resource)]
                                           (.formatHex (HexFormat/of)
                                                       (.digest (MessageDigest/getInstance "SHA-256") (.readAllBytes in))))))
                :unreviewed-command-attribution-source))))

(defn- encode-origin [origin]
  (reduce (fn [m k]
            (update-in m [k :gesso.choreo.identity/value]
                       #(if (uuid? %) [:uuid (str %)] [:structural %])))
          origin [:principal :command-id :execution-id]))

(defn derive!
  "Structural support for an already owner-qualified original cut. Recheck
   the exact descriptions and selected origins. No report supplied here is
   an issued handle; provenance comes from the calling owner-locked join.
   Source review and structural correspondence do not prove the callback
   semantics, loaded code, or association of an aborted call to a log row."
  [command adopted]
  (boundaries!)
  (let [scope (:scope command)
        origins (:selected-command-origins command)
        ids (:selected-tx-ids scope)
        commitments (:selected-commitments scope)
        binding (:installation-binding adopted)
        declaration (:deployment-acceptance adopted)
        original (:open-premise-fingerprints command)
        [_ aborted recovered] origins
        relation (if (= (:execution-id aborted) (:execution-id recovered))
                   :same-observed-execution :distinct-observed-executions)]
    (require! (and (route/authority-binding? binding) (route/authority-acceptance? declaration)
                   (vector? ids) (= 3 (count ids)) (every? #(and (integer? %) (not (neg? %))) ids)
                   (apply < ids) (= [:committed :aborted :committed] commitments)
                   (vector? origins) (= 3 (count origins))
                   (every? #(and (identity/principal? (:principal %))
                                 (identity/command-id? (:command-id %))
                                 (identity/execution-id? (:execution-id %))
                                 (= binding (get-in % [:http-route :authority-binding]))) origins)
                   (= (mapv encode-origin origins) (:selected-command-origins scope))
                   (= relation (:abort-recovery-execution command) (:abort-recovery-execution scope))
                   (every? #(= % (assumption/describe-assumption (:assumption %))) (:obligations command)))
              :command-attribution-origin-mismatch)
    (let [description (authority/describe! command (:policy binding))
          expected (assoc description :status :conditional-configured-command-authority
                          :subject-provenance :matched-original-issued-cut
                          :configured-authority :matched-current-local-installation
                          :installation-binding binding :deployment-adoption :configured-local-host
                          :premise-acceptance :explicit-declaration-only
                          :trusted-assumptions (:open-premise-fingerprints description)
                          :deployment-acceptance declaration)
          by-id (into {} (map (fn [p] [(get-in p [:assumption :id]) (:premise-fingerprint p)]))
                      (:obligations description))
          gate (by-id :reference-command-authority/request-gate)
          session (by-id :reference-command-authority/principal-session)]
      (require! (= adopted expected) :command-attribution-adoption-mismatch)
      (boundaries!)
      {:profile profile :status :conditional-selected-command-attribution-support
       :scope scope :installation-binding binding
       :structural-evidence :matched-selected-origin-subject
       :reviewed-sources reviewed-sources
       :selected-associations
       (mapv (fn [origin commitment]
               {:origin origin :commitment commitment
                :association (if (= :aborted commitment)
                               :observed-order-and-retained-payload-not-receipt
                               :matched-returned-transaction-key)})
             (:selected-command-origins scope) commitments)
       :abort-recovery-execution relation
       :conditional-conclusion
       {:request-gate {:proposition :selected-requests-satisfy-declared-gate-policy
                       :conditional-on #{gate}
                       :remaining-conditions #{:faithful-reviewed-command-and-loaded-code
                                               :faithful-issued-command-observation-and-retained-payload-attribution}}
        :principal-resolution {:proposition :selected-resolved-principals-authenticated-by-declared-policy
                               :conditional-on #{session}
                               :remaining-conditions #{:faithful-reviewed-command-and-loaded-code
                                                       :faithful-issued-command-observation-and-retained-payload-attribution}}
        :command-attribution {:proposition :selected-command-bindings-attributed-to-resolved-principals
                              :conditional-on #{gate session}
                              :remaining-conditions #{:faithful-reviewed-command-and-loaded-code
                                                      :faithful-issued-command-observation-and-retained-payload-attribution
                                                      :faithful-aborted-call-ordering-association}}}
       :trusted-assumptions #{gate session}
       :remaining-implementation-conditions
       #{:faithful-reviewed-command-and-loaded-code
         :faithful-issued-command-observation-and-retained-payload-attribution
         :faithful-aborted-call-ordering-association}
       :original-open-premise-fingerprints original
       :support-semantics :conditional-not-entailment-checker
       :command-authentication :not-established :aborted-receipt-identity :not-established
       :universal-refinement :not-established :proof-discharge :not-performed
       :authority :none :certificate :not-issued})))
