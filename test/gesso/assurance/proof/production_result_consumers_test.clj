(ns gesso.assurance.proof.production-result-consumers-test
  (:require [clojure.test :refer [deftest is testing]]
            [gesso.assurance.proof.literal-partition-reduction :as reduction]
            [gesso.assurance.proof.literal-partition-substitution :as substitution]
            [gesso.assurance.proof.literal-partition :as partition]
            [gesso.assurance.proof.literal-partition-congruence :as congruence]
            [gesso.assurance.example.bounded-abstract-histories :as histories]
            [gesso.assurance.example.claim-bounded-case :as claim-case]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.rule-eval :as production]))

(def mutations [#(dissoc % :type-version)
                #(assoc % :authority :transaction)
                #(with-meta % {:forged true})
                #(update % :expression with-meta {:forged true})])
(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest partition-production-reports-must-retain-original-results
  (let [types {:fixture/x {:type :integer}}
        rule {:readers #{:fixture/x} :expression [:> [:read :fixture/x] [:literal 0]]}
        evaluate production/evaluate-rule!]
    (doseq [[captured gate public-gate run evidence]
            [[#'reduction/original-production #'reduction/original-congruence #'congruence/derive!
              #(reduction/derive! rule types) :truth-table]
             [#'substitution/original-production #'substitution/original-audit #'partition/audit-rule!
              #(substitution/check-substitution! rule types {:fixture/x 8}) :value]]]
      (let [expected (run)]
        (doseq [mutate [(first mutations) #(assoc % :snapshot-provenance :established)
                        (nth mutations 2) (nth mutations 3)]]
          (let [ready? (atom false)
                original-gate @gate
                gate-fn (fn [& args] (let [result (apply original-gate args)]
                                        (reset! ready? true) result))
                fault (fn [& args] (cond-> (apply evaluate args) @ready? mutate))
                result (with-redefs-fn {captured fault #'production/evaluate-rule! fault
                                        gate gate-fn public-gate gate-fn} run)]
            (is (= :not-established (:status result)))
            (is (= :rule-result-mismatch (:reason result)))
            (is (not (contains? result evidence)))))
        (is (= expected (run)))))))

(deftest reservation-history-requires-original-production-results
  (let [catalog (pilot/reservation-catalog)
        source {:initial-state {:slot/status :available :slot/active-claims 0 :slot/audit-tag :preserved}
                :max-depth 2}
        run #(histories/generate-histories! source)
        expected (run)
        evaluate production/evaluate-rule!
        guard (get-in catalog [:operations 0 :construction :guard])
        targets [(fn [d] (= (set (keys (:initial-state source))) (:readers d)))
                 #(= (:initial-condition catalog) %)
                 #(= (get-in catalog [:invariants :slot/at-most-one-claim]) %)
                 #(= guard %)]]
    (doseq [[index target] (map-indexed vector targets) mutate mutations]
      (testing (str "boundary " index)
        (let [calls (atom 0)]
          (is (= :rule-result-mismatch
                 (with-redefs [production/evaluate-rule!
                               (fn [d t b] (cond-> (evaluate d t b)
                                             (and (target d) (= 1 (swap! calls inc))) mutate))]
                   (reason run)))))))
    ;; A false report for an enabled guard silently truncates the old history.
    (is (= :rule-result-mismatch
           (with-redefs [production/evaluate-rule!
                         (fn [d t b] (cond-> (evaluate d t b) (= guard d) (assoc :value false)))]
             (reason run))))
    (is (= expected (run)))
    (is (= 3 (:history-count expected)))))

(deftest claim-replay-requires-original-production-results
  (let [case-data (claim-case/source :original)
        index ((zipmap (claim-case/operation-ids case-data) (range))
               (claim/alternative-id "helper-1" :accept))
        run #(claim-case/replay! case-data [index])
        expected (run)
        evaluate production/evaluate-rule!
        targets [(get-in case-data [:catalog :initial-condition])
                 (get-in case-data [:catalog :invariants :claim/ownership-and-journal])
                 (get-in case-data [:catalog :operations index :construction :guard])]]
    (doseq [target targets mutate mutations]
      (is (= :rule-result-mismatch
             (with-redefs [production/evaluate-rule!
                           (fn [d t b] (cond-> (evaluate d t b) (= d target) mutate))]
               (reason run)))))
    (is (= expected (run)))))
