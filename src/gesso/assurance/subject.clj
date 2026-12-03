(ns gesso.assurance.subject
  "Canonical *structural* identity for declarative R4 semantic subjects (v1211).

   A subject names one semantic interface, not an executing Clojure function:
     {:kind :operation
      :id :example/claim
      :interface {:inputs {:actor :identity/user}
                  :guard [:and [:equals [:field :owner] nil]]
                  :effects [[:set :owner [:input :actor]]]}}

   Accepted interfaces are pure, bounded EDN-like values. The versioned encoder
   distinguishes data types and preserves vector order and meaningful string
   whitespace; maps and sets are order-independent. EDN reader whitespace and
   source metadata are deliberately not identity-bearing. Integer literals are
   interpreted as mathematical integers (1 and 1N have identical identity),
   not Java/Clojure arithmetic execution promises. This is a STRUCTURAL digest,
   not a claim of denotational equivalence or a proof of implementation fidelity.

   Identities are descriptive and UNADMITTED. No caller-supplied fingerprint,
   proof flag, or certificate enters this API. Later admission/checking layers
   must bind checked evidence to exact semantic and implementation subjects."
  (:require [clojure.set :as set]
            [gesso.assurance.claim :as claim])
  (:import (java.nio.charset StandardCharsets)
           (java.security MessageDigest)
           (java.util HashMap HexFormat)))

(def identity-type :gesso.assurance.subject/unadmitted-identity)
(def identity-version 1)
(def canonical-format :gesso.assurance.subject/canonical-v1)

(def ^:private required-keys #{:kind :id :interface})
(def ^:private max-depth 64)
(def ^:private max-nodes 100000)
(def ^:private max-canonical-chars 2000000)

(defn- subject-error!
  [reason data]
  (throw (ex-info "Invalid unadmitted Gesso semantic subject."
                  (merge {:error/type ::invalid-semantic-subject
                          :reason reason}
                         data))))

(defn- qualified-keyword?
  [x]
  (and (keyword? x) (some? (namespace x))))

(def ^:private ^String hex-digits "0123456789abcdef")

(defn- text-token
  "A reversible, length-delimited UTF-16 encoding, including lone surrogates.
   The output uses ASCII only, so digest encoding cannot replace characters."
  [^String value]
  (let [n (.length value)
        out (StringBuilder.)]
    (.append out "s")
    (.append out n)
    (.append out ":")
    (dotimes [i n]
      (let [unit (int (.charAt value i))]
        (.append out (.charAt hex-digits (bit-and 15 (unsigned-bit-shift-right unit 12))))
        (.append out (.charAt hex-digits (bit-and 15 (unsigned-bit-shift-right unit 8))))
        (.append out (.charAt hex-digits (bit-and 15 (unsigned-bit-shift-right unit 4))))
        (.append out (.charAt hex-digits (bit-and 15 unit)))))
    (.append out ";")
    (.toString out)))

(defn- keyword-token [^HashMap tokens value]
  ;; This cache lives for one encoding only. Every occurrence still consumes
  ;; its own node budget and is subject to the same depth and collision checks.
  (or (.get tokens value)
      (let [encoded (str "K" (if-let [ns (namespace value)] (text-token ns) "n;")
                         (text-token (name value)))]
        (.put tokens value encoded)
        encoded)))

(defn- encode-value
  "Encode a narrowly defined EDN value; never invoke application callbacks.
   A local budget and depth bound prevent unbounded accidental structures."
  [value path depth budget tokens]
  (when (> depth max-depth)
    (subject-error! :depth-limit {:at path :maximum max-depth}))
  (when (> (vswap! budget inc) max-nodes)
    (subject-error! :size-limit {:at path :maximum max-nodes}))
  (cond
    (nil? value) "n;"
    (true? value) "b1;"
    (false? value) "b0;"
    (integer? value) (str "i" (bigint value) ";")
    (string? value) (str "S" (text-token value))
    (keyword? value)
    (keyword-token tokens value)
    (vector? value)
    (let [out (StringBuilder.)]
      (.append out "V")
      (.append out (int (count value)))
      (.append out "[")
      (reduce-kv (fn [^StringBuilder acc index item]
                   (.append acc ^String (encode-value item (conj path index)
                                                      (inc depth) budget tokens)))
                 out value)
      (.append out "]")
      (.toString out))
    (set? value)
    (let [items (mapv #(encode-value % (conj path :set-element) (inc depth) budget tokens)
                      value)
          out (StringBuilder.)]
      (.append out "T")
      (.append out (int (count items)))
      (.append out "[")
      ;; Equal encodings are adjacent after sorting. Check while emitting,
      ;; without constructing a second collection of all encoded members.
      (loop [remaining (seq (sort items)), previous nil]
        (when remaining
          (let [^String item (first remaining)]
            (when (.equals item previous)
              (subject-error! :normalized-collision {:at path :collection :set}))
            (.append out item)
            (recur (next remaining) item))))
      (.append out "]")
      (.toString out))
    (and (map? value) (not (record? value)))
    (let [items (mapv (fn [[k v]]
                        [(encode-value k (conj path :map-key) (inc depth) budget tokens)
                         (encode-value v (conj path k) (inc depth) budget tokens)])
                      value)
          out (StringBuilder.)]
      (.append out "M")
      (.append out (int (count items)))
      (.append out "[")
      (loop [remaining (seq (sort-by first items)), previous nil]
        (when remaining
          (let [[^String k ^String v] (first remaining)]
            (when (.equals k previous)
              (subject-error! :normalized-collision {:at path :collection :map}))
            (.append out k)
            (.append out v)
            (recur (next remaining) k))))
      (.append out "]")
      (.toString out))
    :else
    (subject-error! :unsupported-interface-value
                    {:at path :value-type (some-> value class str)})))

(defn- canonical-string
  [subject]
  (let [budget (volatile! 0)
        tokens (HashMap.)
        result (str "GESSO-ASSURANCE-SUBJECT-IDENTITY-V1:"
                    (encode-value {:format canonical-format :subject subject}
                                  [] 0 budget tokens))]
    (when (> (count result) max-canonical-chars)
      (subject-error! :canonical-size-limit
                      {:size (count result) :maximum max-canonical-chars}))
    result))

(defn- sha256-hex
  [^String canonical]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes canonical StandardCharsets/US_ASCII))]
    (.formatHex (HexFormat/of) digest)))

(defn describe-subject
  "Build an UNADMITTED semantic-subject identity.

   Required input is EXACTLY {:kind <known scope kind>, :id <qualified keyword>,
                              :interface <nonempty pure data map>}.
   Canonicalization ignores map/set order, metadata, and EDN formatting, but
   never drops interface keys, trims strings, reorders vectors, or executes code.
   Any semantic-interface modification that changes the encoded structure
   changes the digest except for the cryptographic possibility of SHA-256
   collisions; the digest is not itself a certificate or admission capability.

   The interface's nested expressions are DATA, not yet type-checked formulas;
   formula typing and semantic admission belong to later R4 stages."
  [subject]
  (when-not (and (map? subject) (not (record? subject)))
    (subject-error! :expected-subject-map {:at :subject}))
  (let [actual (set (keys subject))]
    (when-not (= required-keys actual)
      (subject-error! :wrong-keys
                      {:at :subject
                       :missing (set/difference required-keys actual)
                       :unexpected (set/difference actual required-keys)})))
  (when-not (contains? claim/scope-kinds (:kind subject))
    (subject-error! :unknown-subject-kind {:kind (:kind subject)}))
  (when-not (qualified-keyword? (:id subject))
    (subject-error! :invalid-subject-id {:id (:id subject)}))
  (when-not (and (map? (:interface subject))
                 (not (record? (:interface subject)))
                 (seq (:interface subject)))
    (subject-error! :invalid-interface {:at :interface}))
  ;; Don't accept a cached :fingerprint or supplied :valid? as input, even if it
  ;; matches an independently computed digest. It is *always* recomputed here.
  (let [canonical (canonical-string subject)
        fingerprint (str "sha256:" (sha256-hex canonical))]
    {:type identity-type
     :version identity-version
     :subject {:kind (:kind subject) :id (:id subject)}
     :fingerprint fingerprint
     :checking :not-performed
     :admission :not-admitted}))

(defn same-interface?
  "Compare fully validated declarative subjects by their versioned identities.
   Equality is structural, not a proof of behavioral equivalence or execution."
  [left right]
  (= (:fingerprint (describe-subject left))
     (:fingerprint (describe-subject right))))
