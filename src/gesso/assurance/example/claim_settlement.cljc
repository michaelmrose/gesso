(ns gesso.assurance.example.claim-settlement
  "Portable selected Claim response contract. Shape is not authority or proof
   of snapshot-token authenticity; server checks the physical XTDB basis."
  (:require [clojure.string :as str]
            [gesso.live.progression :as progression]))

(def helpers #{"helper-1" "helper-2"})
(def arguments {:request-id "r1"})
(def operation :request/claim)

(defn projection? [row]
  (and (map? row)
       (every? #{:status :helper} (keys row))
       (case (:status row)
         :open (nil? (:helper row))
         :claimed (contains? helpers (:helper row))
         false)))

(defn portable-basis? [basis]
  (and (map? basis)
       (= #{:gesso.live.consistency.xtdb/type :gesso.live.consistency.xtdb/version
            :database :tx-id :snapshot-token} (set (keys basis)))
       (= :gesso.live.consistency.xtdb/basis (:gesso.live.consistency.xtdb/type basis))
       (= 1 (:gesso.live.consistency.xtdb/version basis))
       (= "xtdb" (:database basis))
       (string? (:tx-id basis))
       (boolean (re-matches #"0|[1-9][0-9]*" (:tx-id basis)))
       (string? (:snapshot-token basis))
       (not (str/blank? (:snapshot-token basis)))))

(defn observation? [value]
  (and (map? value)
       (= #{:authority :presence :basis :projection} (set (keys value)))
       (= :authoritative (:authority value))
       (= :present (:presence value))
       (portable-basis? (:basis value))
       (projection? (:projection value))))

(defn accepts?
  "Require the selected response shape and exact wire correlation. Historical
   outcome and current projection remain distinct, including on replay."
  [command settlement]
  (and (= operation (:operation command))
       (= arguments (:arguments command))
       (= (:command-id command) (:command-id settlement))
       (= (:execution-id command) (:execution-id settlement))
       (= "3" (:protocol-version settlement))
       (observation? (:authoritative settlement))
       (case (:outcome settlement)
         :request/claimed (contains? #{:confirmed :reconciled :already-incorporated} (:resolution settlement))
         :request/not-claimable (= :rejected (:resolution settlement))
         false)))


(defn refresh-requirement
  "Preserve the exact basis of a correlated selected settlement as minimum
   read debt. It is not a grant, an installed basis or advancement evidence."
  [command settlement]
  (when (accepts? command settlement)
    (progression/requirement (get-in settlement [:authoritative :basis]))))
