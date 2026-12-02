(ns gesso.assurance.example.claim-bounded-case
  "Bounded Claim semantics shared by the observer and collector. Diagnostic only."
  (:require [gesso.assurance.example.claim-model :as claim]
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
  (let [types (select-keys claim/state-types (:readers declaration))
        bindings (select-keys state (:readers declaration))]
    (:value (rule/require-original-result!
             declaration types bindings (rule/evaluate-rule! declaration types bindings)))))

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
            observed (transition/require-original-observation!
                      (:subject-fingerprint built) (:transition-fingerprint built)
                      before {} after
                      (transition/observe-transition! declaration before {} after))
            separate (independent/require-original-observation!
                      declaration before {} after
                      (independent/observe-transition! declaration before {} after))]
        (when-not (and (true? (:matches? observed)) (true? (:matches? separate)))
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

(defn case-description [case-data]
  {:depth depth-bound :initial initial
   :state-domains (:state-domains case-data) :input-domains (:input-domains case-data)
   :operation-ids (operation-ids case-data)
   :catalog-fingerprint (:fingerprint (subject/describe-subject
                                       {:kind :application :id (get-in case-data [:catalog :id])
                                        :interface (:catalog case-data)}))})
