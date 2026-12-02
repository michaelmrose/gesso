(ns gesso.assurance.proof.claim-proof-binding-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.original-rule-requirements :as original]
            [gesso.assurance.proof.claim-proof-binding :as binding]
            [gesso.assurance.proof.unified-preservation :as preservation]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- error-data [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest real-claim-preservation-result-is-bound-to-exact-source-and-generation
  (let [model (claim/model-source)
        generation (Object.)
        {:keys [observation require-current!]} (binding/bind! model generation)
        ;; The selected Operational rules permit reordering this total
        ;; conjunction, but the exact original proof subject must change.
        changed (update-in model [:catalog :initial-condition :expression]
                           #(into [(first %)] (reverse (rest %))))
        weakened (assoc-in model [:catalog :invariants :claim/nonnegative-revision :expression 2]
                           [:literal -1])
        fresh-binding (binding/bind! changed generation)
        fresh (:observation fresh-binding)]
    (is (not= model changed))
    (is (= fresh ((:require-current! fresh-binding) changed generation)))
    (is (= :obligation-source-changed (reason #((:require-current! fresh-binding) model generation))))
    ;; A new diagnostic may not be bound to a weakened fixed O invariant,
    ;; even if the underlying abstract preservation checker could check it.
    (let [error (error-data #(binding/bind! weakened generation))]
      (is (= ::original/predicate-structure-mismatch (:error/type error)))
      (is (contains? (:mismatched-predicates error) [:invariants :claim/nonnegative-revision])))
    (is (= :obligation-source-changed (reason #(require-current! weakened generation))))
    (is (= :example/two-helper-claim (:application-id observation)))
    (is (= binding/operation (:operation observation) (:operation fresh)))
    (is (= binding/obligation-id (:obligation-id observation) (:obligation-id fresh)))
    (is (= :conditional-result-bound (:status observation) (:status fresh)))
    (is (= :none (:authority observation) (:authority fresh)))
    (is (contains? (:open-meta-obligations observation) :independent-proof-kernel-soundness))
    (is (= observation (require-current! model generation)))
    (is (= :stale-generation (reason #(require-current! model (Object.)))))
    (is (= :obligation-source-changed (reason #(require-current! changed generation))))
    (doseq [k [:application-fingerprint :obligation-fingerprint :result-fingerprint]]
      (is (not= (get observation k) (get fresh k)) k))
    (let [other (assoc-in model [:target-map :request/status 2] "r2")]
      (is (= :application-source-changed (reason #(require-current! other generation)))))
    (let [original preservation/check-unified-preservation!]
      (with-redefs [preservation/check-unified-preservation! (fn [s] (original s))]
        (is (= :checker-changed (reason #(require-current! model generation))))
        (is (= :checker-changed (reason #(binding/bind! model generation))))))
    (with-redefs [preservation/unified-preservation-version 999]
      (is (= :checker-changed (reason #(require-current! model generation))))
      (is (= :checker-changed (reason #(binding/bind! model generation)))))
    (is (= :invalid-generation (reason #(binding/bind! model :generation/one))))))
