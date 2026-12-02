(ns gesso.assurance.operational-operation-rules
  "Source-derived guard observations at selected abstract operation boundaries."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.single-node-proving :as reservation]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]
            [gesso.assurance.proof.transition :as transition]
            [gesso.assurance.transition :as construction]))

(defn- original [catalog id]
  (or (:construction (first (filter #(= id (:id %)) (:operations catalog))))
      (throw (ex-info "Missing original operation" {:operation id}))))

(defn- hidden-unsupported [source]
  (update-in source [:guard :expression]
             (fn [guard] [:or [:literal true] guard [:unsupported [:literal false]]])))

(defn cases []
  (let [claim (original (claim/catalog) (claim/alternative-id "helper-1" :accept))
        catalog (reservation/reservation-catalog)
        reserve (original catalog :slot/reserve)
        release (original catalog :slot/release)
        open (assoc claim/open-state :membership/one true :membership/two true)
        available {:slot/status :available :slot/active-claims 0 :slot/audit-tag nil}
        reserved (assoc available :slot/status :reserved :slot/active-claims 1)]
    (mapv (fn [[id source before expected]] [(str "v3230/operation/" id) source before expected])
          [["claim/eligible" claim open [:ok true]]
           ["claim/false-membership" claim (assoc open :membership/one false) [:ok false]]
           ["claim/missing-membership" claim (dissoc open :membership/one) [:failure]]
           ["claim/nil-membership" claim (assoc open :membership/one nil) [:failure]]
           ["claim/assigned" claim (assoc open :assignment/helper "helper-2") [:ok false]]
           ["claim/missing-assignment" claim (dissoc open :assignment/helper) [:failure]]
           ["claim/unsupported" (hidden-unsupported claim) open [:failure]]
           ["reserve/eligible" reserve available [:ok true]]
           ["reserve/ineligible" reserve reserved [:ok false]]
           ["reserve/missing-status" reserve (dissoc available :slot/status) [:failure]]
           ["reserve/nil-status" reserve (assoc available :slot/status nil) [:failure]]
           ["release/eligible" release reserved [:ok true]]
           ["release/ineligible" release available [:ok false]]
           ["release/false-status" release (assoc reserved :slot/status false) [:failure]]
           ["release/unsupported" (hidden-unsupported release) reserved [:failure]]])))

(defn- portable-source [source before]
  (let [guard (:guard source) readers (:readers guard)]
    {:rule guard :reader-types (select-keys (:state-types source) readers)
     :bindings (select-keys before readers)}))

(defn portable-cases []
  (mapv (fn [[id source before _]] [id (portable-source source before)]) (cases)))

(defn results [rows]
  (mapv (fn [[id source]] [id (corpus/typed-captured source)]) rows))

(defn- operation-result [source before]
  (try
    (let [declaration (:transition (construction/build-guarded-replacement! source))
          after (reduce-kv (fn [state field [op value]]
                             (when-not (= :literal op)
                               (throw (IllegalStateException. "Expected selected literal replacement")))
                             (assoc state field value)) before (:replacements source))
          observed (transition/observe-transition! declaration before {} after)]
      (is (= true (:assignments-hold? observed) (:frame-holds? observed)))
      (is (= (:guard-holds? observed) (:matches? observed)))
      [:ok (:guard-holds? observed)])
    (catch clojure.lang.ExceptionInfo e [:failure (:reason (ex-data e))])))

(deftest selected-operation-guards-correspond-to-original-transition
  (doseq [[id source before expected] (cases)]
    (let [result (corpus/typed-captured (portable-source source before))]
      (is (= expected (subvec result 0 (count expected))) id)
      (let [observed (operation-result source before)]
        (if (= [:failure] expected)
          (is (= [:failure (cond
                            (clojure.string/includes? id "/missing-") :missing-required-bindings
                            (clojure.string/includes? id "/nil-") :nil-for-nonnullable-binding
                            (clojure.string/ends-with? id "/unsupported") :unknown-operator
                            :else :wrong-binding-type)] observed) id)
          (is (= expected observed) id))))))
