(ns gesso.assurance.operational-portable-rules
  "Selected cross-host rule observation contract, not a portable proof."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(def job-id :operational-job/portable-rules)
(def corpus-prefix "GESSO_PORTABLE_SEMANTICS_CORPUS ")
(def summary-prefix "GESSO_PORTABLE_JOB_SUMMARY ")
(def minimum-cases 1027)
(def required-typed-ids
  (set (map #(str "v3102/typed/" %)
            ["guarded/absent" "guarded/nil" "guarded/below" "guarded/above"
             "guarded/safe-max" "guarded/safe-min"
             "presence/absent" "presence/nil" "presence/false" "presence/true"
             "or/absent" "or/nil" "or/below" "or/above"
             "implies/absent" "implies/nil" "implies/below" "implies/above"
             "enum-member" "enum-order" "enum-outside" "enum-domain" "enum-distinct-nominal"
             "absent-unguarded" "present-unguarded" "guard-order" "nullable-order"
             "hidden-unguarded" "hidden-wrong-type" "hidden-nonboolean"
             "mixed-equality" "mixed-membership" "unused-reader" "undeclared-reader"
             "unsupported-operator" "unsafe-hidden" "unsafe-binding" "wrong-binding"
             "nonportable-value" "sorted-map" "sorted-set"])))

(def required-operation-ids
  (set (map #(str "v3230/operation/" %)
            ["claim/eligible" "claim/false-membership" "claim/missing-membership"
             "claim/nil-membership" "claim/assigned" "claim/missing-assignment" "claim/unsupported"
             "reserve/eligible" "reserve/ineligible" "reserve/missing-status" "reserve/nil-status"
             "release/eligible" "release/ineligible" "release/false-status" "release/unsupported"])))

;; Independent finite corpus floor for packet 05. Do not infer this set
;; from the observed rows: two hosts could agree after the same omission.
(def ^:private required-case-ids
  (let [bools [false true]
        ints [-9007199254740991 -9007199254740990 -101 -8 -1
              0 1 7 8 101 9007199254740990 9007199254740991]]
    (into (into required-typed-ids required-operation-ids)
          (concat
           (for [a bools] (str "not/" a))
           (for [op ["and" "or" "implies" "=" "not="], a bools, b bools]
             (str "boolean/" op "/" a "/" b))
           (for [a bools, b bools] (str "short-circuit/" a "/" b))
           (for [op ["<" "<=" ">" ">=" "=" "not="], a ints, b ints]
             (str "integer/" op "/" a "/" b))
           (for [state ["absent" "nil" "false" "true"]
                 expr ["present" "absent" "guarded-read" "nullable-equality" "direct-read"]]
             (str "optional/" state "/" expr))
           ["enum/member/open" "enum/member/done" "enum/equality/open" "enum/equality/done"
            "enum/out-of-domain" "enum/nullable" "string/equality" "keyword/equality"
            "set/membership-positive" "set/membership-negative"
            "unsafe-positive" "unsafe-negative" "unsafe-binding" "float"
            "empty-membership-domain" "mixed-set" "missing-required" "nonnullable-nil"
            "wrong-binding-kind" "absent-read" "bad-boolean" "bad-comparison"
            "invalid-presence" "unknown-op" "bad-arity" "extra-source-key" "metadata"
            "incorrect-enum-name" "unexpected-reader" "overdepth" "overbudget"]
           (for [v [-9007199254740991 -9007199254740990 -7 0 7 9007199254740990 9007199254740991]]
             (str "v1349/safe-integer/" v))
           (map #(str "v1349/" %)
                ["safe-literal/minimum" "safe-literal/maximum" "safe-literal/membership"
                 "nonportable-binding/positive" "nonportable-binding/negative"
                 "nonportable-unreachable" "nonportable-set-member" "enum/open" "enum/done"
                 "unsafe-optional-read" "missing-required" "unsupported-precision-from-literal"])
           (for [v ["absent" "nil" "false" "below" "equal" "above"]]
             (str "v1349/optional-nullable/" v))
           (for [v [-1 0 7 8 9]] (str "v1349/membership/" v))))))

(def required-report
  {:scope :selected-portable-rule-correspondence
   :hosts #{:jvm :node} :minimum-cases minimum-cases
   :required-typed-ids required-typed-ids :required-operation-ids required-operation-ids
   :corpus :reviewed-portable-cases-v1 :case-count minimum-cases
   :correspondence :byte-identical
   :jvm-tests :passed :node-tests :passed :compilation :fresh-none
   :observer-premise :trusted-local-processes
   :authority :none :certificate :not-issued :qualification :not-performed})

(defn- reject! [reason]
  (throw (ex-info "Selected portable rule observation incomplete or mismatched."
                  {:error/type ::invalid-observation :reason reason})))

(defn- one-line! [output prefix]
  (let [lines (filter #(str/starts-with? % prefix) (str/split-lines output))]
    (when-not (= 1 (count lines)) (reject! :missing-or-duplicate-marker))
    (subs (first lines) (count prefix))))

(defn- read-one! [serialized]
  (try
    (with-open [reader (java.io.PushbackReader. (java.io.StringReader. serialized))]
      (let [end (Object.) opts {:eof end} row (edn/read opts reader)]
        (when (or (identical? end row) (not (identical? end (edn/read opts reader))))
          (reject! :malformed-marker))
        row))
    (catch Exception _ (reject! :malformed-marker))))

(defn- passed? [summary]
  (and (map? summary) (pos-int? (:test summary)) (pos-int? (:pass summary))
       (= 0 (:fail summary) (:error summary))))

(defn complete-report?
  "Require the complete reviewed corpus contract and successful host tests.
   Only the production issuer may interpret a current collected report as
   qualification; this predicate does not authenticate the observer."
  [report]
  (and (= required-report (select-keys report (keys required-report)))
       (passed? (:jvm-summary report)) (passed? (:node-summary report))))

(defn compare!
  "Require independently collected host results and a successful fresh build.
   The process observer is trusted; this is not authenticated evidence."
  [jvm-corpus jvm-summary compile-result node-result]
  (when-not (and (passed? jvm-summary) (= 0 (:exit compile-result) (:exit node-result)))
    (reject! :unsuccessful-execution))
  (let [serialized (one-line! (:out node-result) corpus-prefix)
        node-summary (read-one! (one-line! (:out node-result) summary-prefix))
        cases (read-one! serialized)]
    (when-not (and (= :node (:host node-summary)) (passed? node-summary))
      (reject! :missing-node-test-success))
    (when-not (and (vector? cases) (= minimum-cases (count cases))
                   (every? (fn [row]
                             (and (vector? row) (= 2 (count row)) (string? (first row))
                                  (vector? (second row))
                                  (contains? #{:ok :failure} (first (second row))))) cases)
                   (= (count cases) (count (set (map first cases))))
                   (= required-case-ids (set (map first cases))))
      (reject! :incomplete-corpus))
    (when-not (= jvm-corpus serialized) (reject! :host-disagreement))
    (assoc required-report :case-count (count cases)
           :jvm-summary (select-keys jvm-summary [:test :pass :fail :error])
           :node-summary (select-keys node-summary [:test :pass :fail :error]))))
