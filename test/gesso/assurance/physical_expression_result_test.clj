(ns gesso.assurance.physical-expression-result-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.physical-single-node-outcome-correspondence :as outcome]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.xtdb-guard-state-correspondence :as conditional]
            [gesso.assurance.operational-reservation-writer-inventory :as writers]
            [gesso.assurance.proof.typed-presence-semantics :as typed]))

(defn- reason [f]
  (try (f) :unexpected-success
       (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(def mutations [#(assoc % :authority :transaction)
                #(dissoc % :evaluated-paths)
                #(with-meta % {:forged true})])

(deftest physical-guard-and-inventory-require-original-result
  (let [catalog (pilot/reservation-catalog)
        construction (get-in catalog [:operations 0 :construction])
        guard (:guard construction)
        types (:state-types construction)
        state (physical/physical->abstract (physical/initial-document "s1"))
        evaluate typed/evaluate-expression!
        conditional-check #(#'conditional/typed-true! guard types state)
        writer-check #(#'writers/rule-holds? types state guard)]
    (is (true? (writer-check)))
    (conditional-check)
    (doseq [mutate mutations]
      (let [fault (fn [& args] (mutate (apply evaluate args)))]
        (is (= :unsupported-typed-expression
               (with-redefs-fn {#'conditional/original-evaluate fault
                                #'typed/evaluate-expression! fault}
                 #(reason conditional-check))))
        (is (= :expression-result-mismatch
               (with-redefs [typed/evaluate-expression! fault] (reason writer-check))))))
    (is (true? (writer-check)))
    (conditional-check)))

(deftest captured-physical-guard-and-outcome-refuse-before-execution
  (physical/with-proving-application!
    (fn [app]
      (let [before ((:read! app))
            evaluate typed/evaluate-expression!
            calls (atom 0)
            run #(outcome/observe-operation!
                  (assoc app :execute! (fn [_] (swap! calls inc) {:commit/status :unknown}))
                  :slot/reserve)
            check #((:guard-preflight! app) :slot/reserve)
            expected (check)]
        (doseq [mutate mutations]
          (let [fault (fn [& args] (mutate (apply evaluate args)))]
            (is (= :invalid-typed-guard-evaluation
                   (with-redefs-fn {#'physical/original-typed-evaluate fault
                                    #'typed/evaluate-expression! fault}
                     #(reason check))))
            (is (= :invalid-typed-rule-evaluation
                   (with-redefs-fn {#'outcome/original-evaluate fault
                                    #'typed/evaluate-expression! fault}
                     #(reason run))))))
        (is (zero? @calls))
        (is (= expected (check)))
        (is (= before ((:read! app))))
        (is (= :bounded-reported-commit-and-external-poststate-agreement
               (:status (outcome/observe-operation! app :slot/reserve))))))))

(deftest malformed-postexecution-expression-does-not-undo-commit
  (physical/with-proving-application!
    (fn [app]
      (let [evaluate typed/evaluate-expression!
            calls (atom 0)
            execute! (:execute! app)
            fault (fn [& args]
                    (cond-> (apply evaluate args)
                      (pos? @calls) (assoc :authority :transaction)))]
        ;; Retain the physical guard's identity seam while exercising a real
        ;; commit. Only the outcome evaluator is faulty after the callback.
        (is (= :invalid-typed-rule-evaluation
               (with-redefs-fn {#'outcome/original-evaluate fault
                                #'typed/evaluate-expression! fault
                                #'physical/original-typed-evaluate fault}
                 #(reason (fn [] (outcome/observe-operation!
                                   (assoc app :execute! (fn [op]
                                                          (let [r (execute! op)]
                                                            (swap! calls inc) r)))
                                   :slot/reserve))))))
        (is (= 1 @calls))
        (is (= :reserved (:slot/status ((:abstract! app)))))
        (is (= 1 (:revision ((:read! app)))))))))
