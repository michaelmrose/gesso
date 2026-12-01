(ns gesso.assurance.example.claim-bounded-case-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-bounded-case :as bounded]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.proof.transition :as abstract]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.proof.finite-model-oracle :as oracle]))

(deftest source-derived-guard-counterexample
  (let [original (bounded/source :original) mutant (bounded/source :mutant)
        good (oracle/check-finite-model! original)
        bad (oracle/check-finite-model! mutant)
        ids (bounded/operation-ids original)
        index (zipmap ids (range))
        path (mapv index [(claim/alternative-id "helper-1" :accept) bounded/mutant-id])
        steps (bounded/replay! mutant path)
        last-step (peek steps)
        c (:counterexample bad)]
    (is (= :bounded-no-counterexample (:status good)) (pr-str good))
    (is (= 432 (get-in good [:universe :states])))
    (is (= 3888 (get-in good [:universe :potential-cases])))
    (is (false? (get-in good [:universe :all-type-domains-complete?])))
    (is (= :counterexample (:status bad)) (pr-str bad))
    (is (= :step (:kind c)))
    (is (= bounded/mutant-id (:operation-id c) (:operation last-step)))
    (is (= :claim/ownership-and-journal (:invariant-id c)))
    (is (= #{:claim/ownership-and-journal} (:violated last-step)))
    (is (= [:operations (index bounded/mutant-id) :construction :guard] (:source-coordinate last-step)))
    (is (= (:after (first steps)) (:before last-step)))
    (is (= :accepted (get-in last-step [:after :journal/one]) (get-in last-step [:after :journal/two])))
    (is (nil? (bounded/step original (:before last-step) (index bounded/mutant-id))))
    (is (thrown? clojure.lang.ExceptionInfo (bounded/replay! original path)))
    (is (= [(first path)] (bounded/advance-path original [(first path)] (second path))))
    (is (= path (bounded/advance-path mutant [(first path)] (second path))))
    (is (= path (bounded/advance-path mutant path (first path))))
    (is (not= (:catalog-fingerprint (first (bounded/replay! original [(first path)])))
              (:catalog-fingerprint last-step)))
    (is (not= (:transition-fingerprint last-step)
              (:transition-fingerprint (bounded/step original bounded/initial (index bounded/mutant-id)))))
    (is (= (:poststate c) (:after (bounded/step mutant (:prestate c) (index bounded/mutant-id)))))
    (is (= :not-established (:universal-induction good) (:universal-induction bad)))))

(deftest bounded-path-exploration-and-trace-replay
  (let [original (bounded/source :original) mutant (bounded/source :mutant)
        paths (fn [case-data]
                (let [indices (range (count (bounded/operation-ids case-data)))
                      next-paths (fn [p] (map #(bounded/advance-path case-data p %) indices))]
                  (into #{[]} (mapcat #(cons % (next-paths %))) (next-paths []))))
        good (paths original) bad (paths mutant)
        violations (fn [case-data ps]
                     (filter #(seq (:violated (peek (bounded/replay! case-data %)))) ps))
        failing (vec (violations mutant bad))]
    (is (= 7 (count good)))
    (is (empty? (violations original good)))
    (is (= 8 (count bad)))
    (is (= 1 (count failing)))
    (let [p (first failing) observed [[] [] [(first p)] p p]]
      (is (= (bounded/replay! mutant p) (bounded/replay-paths! mutant observed)))
      (is (thrown? clojure.lang.ExceptionInfo (bounded/replay-paths! original observed)))
      (is (thrown? clojure.lang.ExceptionInfo (bounded/replay-paths! mutant [[] p])))
      (is (thrown? clojure.lang.ExceptionInfo (bounded/replay-paths! mutant [[] [(first p)]])))
      (is (thrown? clojure.lang.ExceptionInfo (bounded/replay-paths! mutant [[(first p)] p]))))))

(deftest bounded-replay-requires-both-original-observations
  (let [source (bounded/source :original)
        index ((zipmap (bounded/operation-ids source) (range))
               (claim/alternative-id "helper-1" :accept))
        check #(bounded/replay! source [index])
        expected (check)
        primary abstract/observe-transition!
        secondary independent/observe-transition!
        cases [[#'abstract/observe-transition!
                (fn [d b i a] (assoc (primary d b i a) :authority :transaction))]
               [#'abstract/observe-transition!
                (fn [d b i a] (dissoc (primary d b i a) :bindings-fingerprints))]
               [#'independent/observe-transition!
                (fn [d b i a] (assoc (secondary d b i a) :proof-status :proved))]
               [#'independent/observe-transition!
                (fn [d b i a] (assoc (secondary d b i a) :before (assoc b :request/revision 9)))]]]
    (doseq [[target substitute] cases]
      (let [error (with-redefs-fn {target substitute}
                    #(try (check) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))]
        (is (= :observation-source-mismatch (:reason error)))))
    (is (= expected (check)))))
