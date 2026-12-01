(ns gesso.assurance.proof.portable-rule-types
  "Independent static checks for the selected portable probe. Invoke only
   after its closed syntax, descriptors and binding checks. These judgments
   do not issue admission authority or establish checker soundness."
  (:require [clojure.set :as set]))

(defn- reject! [reason at]
  (throw (ex-info "Portable rule is not statically well typed."
                  {:jvm-cljs-semantics/failure true :status :invalid-source
                   :reason reason :at at})))

(defn- scalar-type [v]
  (cond (nil? v) :nil (boolean? v) :boolean (integer? v) :integer
        (string? v) :string (keyword? v) :keyword))

(defn- base-type [t] (if (= :enum (:type t)) :keyword (:type t)))
(defn- nonnull-type? [t kind] (and (= kind (:type t)) (not (:nullable? t))))

(defn- boolean! [t at]
  (when-not (nonnull-type? t :boolean) (reject! :expected-nonnullable-boolean at))
  {:type :boolean})

(defn- equality! [left right at]
  (let [a (base-type left) b (base-type right)]
    (when-not (or (and (= a b) (some? a) (not= :set a)
                       (cond
                         (and (= :enum (:type left)) (= :enum (:type right)))
                         (= (select-keys left [:name :values]) (select-keys right [:name :values]))
                         (= :enum (:type left)) (contains? right :literal)
                         (= :enum (:type right)) (contains? left :literal)
                         :else true))
                  (and (= :nil a) (:nullable? right))
                  (and (= :nil b) (:nullable? left)))
      (reject! :incompatible-equality-types at))
    (doseq [[e v] [[left right] [right left]]]
      (when (and (= :enum (:type e)) (contains? v :literal)
                 (= :keyword (:type v)) (not (contains? (:values e) (:literal v))))
        (reject! :enum-literal-outside-domain at)))))

(defn- facts [env [op a b :as expression] truth?]
  (case op
    :not (facts env a (not truth?))
    :present (if truth? (update env :present conj (second a)) env)
    :and (if truth? (reduce #(facts %1 %2 true) env (rest expression)) env)
    :or (if truth? env (reduce #(facts %1 %2 false) env (rest expression)))
    :implies (if truth? env (facts (facts env a true) b false))
    (:= :not=) (if (= truth? (= op :not=))
                 (cond (and (= :read (first a)) (= b [:literal nil])) (update env :nonnull conj (second a))
                       (and (= :read (first b)) (= a [:literal nil])) (update env :nonnull conj (second b))
                       :else env)
                 env)
    env))

(declare type!)

(defn- type! [expression types env used at]
  (let [[op a] expression
        child (fn [i current] (type! (nth expression i) types current used (conj at i)))
        boolean-child (fn [i current] (boolean! (child i current) (conj at i)))]
    (case op
      :literal (if (set? a) {:type :set :element-type (scalar-type (first a)) :values a}
                   {:type (scalar-type a) :literal a})
      :read (let [d (get types a)]
              (swap! used conj a)
              (when (and (:optional? d) (not (contains? (:present env) a)))
                (reject! :unguarded-optional-reader at))
              (assoc d :nullable? (and (:nullable? d) (not (contains? (:nonnull env) a)))))
      :present (do (swap! used conj (second a)) {:type :boolean})
      :not (boolean-child 1 env)
      (:and :or) (do (reduce (fn [current i]
                              (boolean-child i current)
                              (facts current (nth expression i) (= op :and)))
                            env (range 1 (count expression)))
                     {:type :boolean})
      :implies (do (boolean-child 1 env) (boolean-child 2 (facts env a true)))
      (:= :not=) (do (equality! (child 1 env) (child 2 env) at) {:type :boolean})
      (:< :<= :> :>=) (let [left (child 1 env) right (child 2 env)]
                        (when-not (and (nonnull-type? left :integer) (nonnull-type? right :integer))
                          (reject! :expected-nonnullable-integers at))
                        {:type :boolean})
      :in (let [item (child 1 env) domain (child 2 env)]
            (when-not (and (= :set (:type domain)) (= (base-type item) (:element-type domain))
                           (not (:nullable? item)))
              (reject! :incompatible-membership-types at))
            (when (and (= :enum (:type item)) (not (set/subset? (:values domain) (:values item))))
              (reject! :enum-domain-not-subset at))
            {:type :boolean})
      (reject! :unsupported-expression-operator at))))

(defn check-validated-rule!
  "Check every branch of a shape-validated portable rule, with conservative
   presence/non-null facts from preceding short-circuit operands. Not a public
   untrusted-data boundary: the portable probe owns that validation."
  [{:keys [readers expression]} types]
  (let [at [:rule :expression] used (atom #{})]
    (boolean! (type! expression types {:present #{} :nonnull #{}} used at) at)
    (when-not (= readers @used) (reject! :unused-reader-declaration [:rule :readers]))
    true))
