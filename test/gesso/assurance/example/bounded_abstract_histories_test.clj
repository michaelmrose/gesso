(ns gesso.assurance.example.bounded-abstract-histories-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.bounded-abstract-histories :as histories]
            [gesso.assurance.proof.transition :as abstract]))

(def source {:initial-state {:slot/status :available :slot/active-claims 0
                             :slot/audit-tag :preserved}
             :max-depth 2})

(deftest generated-histories-require-original-observations
  (let [observe abstract/observe-transition!
        generate #(histories/generate-histories! source)
        expected (generate)
        cases [(fn [d b i a] (observe d (assoc b :slot/audit-tag :other) i
                                        (assoc a :slot/audit-tag :other)))
               (fn [& args] (assoc (apply observe args) :authority :transaction))
               (fn [& args] (assoc (apply observe args) :guard-holds? :truthy))
               (fn [& args] (assoc (apply observe args) :subject-fingerprint "other"))
               (fn [& args] (dissoc (apply observe args) :bindings-fingerprints))
               (fn [& args] (assoc (apply observe args) :certificate :invented))]]
    (doseq [substitute cases]
      (let [error (with-redefs [abstract/observe-transition! substitute]
                    (try (generate) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))]
        (is (= :observation-source-mismatch (:reason error)))))
    (is (= expected (generate)))
    (is (= 3 (:history-count expected)))
    (is (= :none (:authority expected)))
    (is (= expected (histories/require-current-histories! expected)))))
