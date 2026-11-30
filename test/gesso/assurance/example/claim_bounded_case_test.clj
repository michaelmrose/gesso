(ns gesso.assurance.example.claim-bounded-case-test
  "Bounded source case shared with the opt-in Recife lane. Diagnostic only."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.proof.finite-model-oracle :as oracle]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.proof.transition :as transition]
            [gesso.assurance.rule-eval :as rule]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.transition :as construction]))

(def depth-bound 2)
(def state-domains
  {:request/status [:open :claimed] :request/revision [0 1]
   :assignment/helper [nil "helper-1" "helper-2"]
   :journal/one [nil :accepted :rejected] :journal/two [nil :accepted :rejected]
   :membership/one [false true] :membership/two [false true]})
(def initial (assoc claim/open-state :membership/one true :membership/two true))
(def mutant-id (claim/alternative-id "helper-2" :accept))

(defn source [mode]
  (let [catalog (claim/catalog)
        catalog (case mode
                  :original catalog
                  :mutant (update catalog :operations
                                  (fn [ops]
                                    (mapv (fn [op]
                                            (if (= mutant-id (:id op))
                                              (let [retained #{:journal/two :membership/two}]
                                                (-> op
                                                    (assoc-in [:construction :reads] retained)
                                                    (assoc-in [:construction :guard :readers] retained)
                                                    (update-in [:construction :guard :expression]
                                                               (fn [expr]
                                                                 (into [:and] (filter #(retained (second (second %)))) (rest expr))))))
                                              op)) ops))))]
    {:catalog catalog :state-domains state-domains
     :input-domains (zipmap (:declared-operation-ids catalog) (repeat {}))
     :max-cases 3888}))

(defn- holds? [declaration state]
  (:value (rule/evaluate-rule! declaration
                              (select-keys claim/state-types (:readers declaration))
                              (select-keys state (:readers declaration)))))

(defn violated [case-data state]
  (into #{} (keep (fn [[id inv]] (when-not (holds? inv state) id)))
        (get-in case-data [:catalog :invariants])))

(defn operation-ids [case-data]
  (mapv :id (get-in case-data [:catalog :operations])))

(defn step [case-data before index]
  (let [{:keys [id construction]} (nth (get-in case-data [:catalog :operations]) index)
        guard (:guard construction)]
    (when (holds? guard before)
      (let [built (construction/build-guarded-replacement! construction)
            declaration (:transition built)
            after (reduce-kv (fn [s field [kind value]]
                               (assoc s field (case kind :literal value :read (get before value))))
                             before (:replacements construction))
            observed (transition/observe-transition! declaration before {} after)
            separate (independent/observe-transition! declaration before {} after)]
        (when-not (and (:matches? observed) (:matches? separate))
          (throw (ex-info "Derived step does not match its original transition" {:operation id})))
        {:operation id :source-coordinate [:operations index :construction :guard]
         :catalog-fingerprint (:fingerprint (subject/describe-subject
                                             {:kind :application :id (get-in case-data [:catalog :id])
                                              :interface (:catalog case-data)}))
         :transition-fingerprint (:transition-fingerprint built)
         :before before :after after :violated (violated case-data after)}))))

(defn replay! [case-data path]
  (when-not (and (vector? path) (<= (count path) depth-bound)
                 (every? #(and (integer? %) (<= 0 % (dec (count (operation-ids case-data))))) path)
                 (holds? (get-in case-data [:catalog :initial-condition]) initial)
                 (empty? (violated case-data initial)))
    (throw (ex-info "Invalid bounded trace" {:path path})))
  (reduce (fn [steps index]
            (if-let [s (step case-data (or (:after (peek steps)) initial) index)]
              (conj steps s)
              (throw (ex-info "Disabled source step" {:index index :path path}))))
          [] path))

(defn advance-path [case-data path index]
  (if (and (< (count path) depth-bound)
           (step case-data (or (:after (peek (replay! case-data path))) initial) index))
    (conj path index)
    path))

(deftest source-derived-guard-counterexample
  (let [original (source :original) mutant (source :mutant)
        good (oracle/check-finite-model! original)
        bad (oracle/check-finite-model! mutant)
        ids (operation-ids original)
        index (zipmap ids (range))
        path (mapv index [(claim/alternative-id "helper-1" :accept) mutant-id])
        steps (replay! mutant path)
        last-step (peek steps)
        c (:counterexample bad)]
    (is (= :bounded-no-counterexample (:status good)) (pr-str good))
    (is (= 432 (get-in good [:universe :states])))
    (is (= 3888 (get-in good [:universe :potential-cases])))
    (is (false? (get-in good [:universe :all-type-domains-complete?])))
    (is (= :counterexample (:status bad)) (pr-str bad))
    (is (= :step (:kind c)))
    (is (= mutant-id (:operation-id c) (:operation last-step)))
    (is (= :claim/ownership-and-journal (:invariant-id c)))
    (is (= #{:claim/ownership-and-journal} (:violated last-step)))
    (is (= [:operations (index mutant-id) :construction :guard] (:source-coordinate last-step)))
    (is (= (:after (first steps)) (:before last-step)))
    (is (= :accepted (get-in last-step [:after :journal/one]) (get-in last-step [:after :journal/two])))
    (is (nil? (step original (:before last-step) (index mutant-id))))
    (is (thrown? clojure.lang.ExceptionInfo (replay! original path)))
    (is (= [(first path)] (advance-path original [(first path)] (second path))))
    (is (= path (advance-path mutant [(first path)] (second path))))
    (is (= path (advance-path mutant path (first path))))
    (is (not= (:catalog-fingerprint (first (replay! original [(first path)])))
              (:catalog-fingerprint last-step)))
    (is (not= (:transition-fingerprint last-step)
              (:transition-fingerprint (step original initial (index mutant-id)))))
    (is (= (:poststate c) (:after (step mutant (:prestate c) (index mutant-id)))))
    (is (= :not-established (:universal-induction good) (:universal-induction bad)))))

(defn replay-paths!
  "Replay the observed path projections of a bounded model-checker trace.
   Internal process-control stutters are allowed, but missing steps are not."
  [case-data paths]
  (when-not (and (seq paths) (= [] (first paths))
                 (every? vector? paths)
                 (every? (fn [[a b]] (or (= a b) (= a (when (seq b) (pop b)))))
                         (partition 2 1 paths)))
    (throw (ex-info "Noncontiguous bounded trace" {:paths paths})))
  (let [steps (replay! case-data (last paths))]
    (when-not (seq (:violated (peek steps)))
      (throw (ex-info "Trace does not violate a source invariant" {:paths paths})))
    steps))

(deftest bounded-path-exploration-and-trace-replay
  (let [original (source :original) mutant (source :mutant)
        paths (fn [case-data]
                (let [indices (range (count (operation-ids case-data)))
                      next-paths (fn [p] (map #(advance-path case-data p %) indices))]
                  (into #{[]} (mapcat #(cons % (next-paths %))) (next-paths []))))
        good (paths original) bad (paths mutant)
        violations (fn [case-data ps]
                     (filter #(seq (:violated (peek (replay! case-data %)))) ps))
        failing (vec (violations mutant bad))]
    (is (= 7 (count good)))
    (is (empty? (violations original good)))
    (is (= 8 (count bad)))
    (is (= 1 (count failing)))
    (let [p (first failing) observed [[] [] [(first p)] p p]]
      (is (= (replay! mutant p) (replay-paths! mutant observed)))
      (is (thrown? clojure.lang.ExceptionInfo (replay-paths! original observed)))
      (is (thrown? clojure.lang.ExceptionInfo (replay-paths! mutant [[] p])))
      (is (thrown? clojure.lang.ExceptionInfo (replay-paths! mutant [[] [(first p)]])))
      (is (thrown? clojure.lang.ExceptionInfo (replay-paths! mutant [[(first p)] p]))))))
