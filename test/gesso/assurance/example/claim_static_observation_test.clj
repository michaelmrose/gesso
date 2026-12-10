(ns gesso.assurance.example.claim-static-observation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-settlement :as settlement]
            [gesso.assurance.example.claim-static-observation :as static]))

(deftest shared-literal-declarations-remain-source-bound
  (let [cases (static/cases!)
        [operation roles] cases
        source (second (:positive operation))
        [definition dependencies] (:source-forms operation)]
    (is (= [:operation :roles :alternatives :alternative-id] (mapv :id cases)))
    (is (= requirements/surface-declaration source))
    (is (= settlement/operation (:operation source)))
    (is (= settlement/helpers (get-in source [:access :helpers])))
    (is (= settlement/arguments (get-in source [:control :arguments])))
    (is (= 'settlement/operation (:operation (last definition))))
    (is (= #{'settlement/operation 'settlement/helpers 'settlement/arguments}
           (set (map :reference dependencies))))
    (is (= (:source-forms operation) (:source-forms roles)))
    (is (not= (:positive operation) (:negative operation)))
    (is (not= (:positive roles) (:negative roles)))
    (with-redefs [settlement/operation :request/wrong]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"constant differs" (static/cases!))))
    (with-redefs [requirements/surface-declaration (assoc source :operation :request/wrong)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"declarations differ" (static/cases!))))
    ;; The reader is varied to simulate source drift without editing the
    ;; loaded checkout or evaluating an unexpected source expression.
    (let [reader-var (ns-resolve 'gesso.assurance.example.claim-static-observation 'definition!)
          read-definition @reader-var
          vary! (fn [name f check]
                  (with-redefs-fn {reader-var (fn [ns-sym n kind]
                                               (let [d (read-definition ns-sym n kind)]
                                                 (if (= name n) (f d) d)))}
                    check))
          change-surface (fn [f] #(list 'def 'surface-declaration (f (last %))))]
      (doseq [bad ['unknown/operation '(do :request/claim)]]
        (vary! 'surface-declaration (change-surface #(assoc % :operation bad))
               #(is (thrown-with-msg? clojure.lang.ExceptionInfo #"declarations differ" (static/cases!)))))
      (doseq [bad [:request/wrong '(keyword "request" "claim")]]
        (vary! 'operation (constantly (list 'def 'operation bad))
               #(is (thrown-with-msg? clojure.lang.ExceptionInfo #"constant differs" (static/cases!)))))
      ;; Even equivalent expanded values with different source forms must
      ;; invalidate a retained observation fingerprint.
      (vary! 'surface-declaration (change-surface #(assoc % :operation settlement/operation))
             #(let [changed (static/cases!)]
                (is (= (:positive operation) (:positive (first changed))))
                (is (not= (static/descriptor cases) (static/descriptor changed))))))))
