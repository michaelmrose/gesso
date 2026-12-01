(ns gesso.assurance.example.original-rule-requirements-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.original-rule-requirements :as original]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.operation-acquisition-preflight :as backbone]))

(deftest original-predicates-cannot-disappear-before-preparation
  (let [claim-source (model/model-source)
        reservation-source (pilot/reservation-catalog)
        calls (atom [])
        effect (fn [& args] (swap! calls conj args))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor effect :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve effect :slot/release effect}
                                    :authorized? (constantly true) :query effect :render effect})]
    (doseq [[app catalog prepare source-var wrap]
            [[:example/two-helper-claim (:catalog claim-source)
              #(claim/prepare-backbone! claim-input) #'model/model-source
              #(assoc claim-source :catalog %)]
             [:example/reservation reservation-source
              #(reservation/prepare-backbone! reserve-input) #'pilot/reservation-catalog identity]]]
      (let [required (set (keys (:invariants catalog)))
            original-prepare authoring/prepare-backbone!]
        (doseq [id required]
          (let [smaller (update catalog :invariants dissoc id)
                renamed (-> smaller (assoc-in [:invariants :test/substitute] (get-in catalog [:invariants id])))]
            ;; Both are valid closed catalogs relative to their own declarations.
            (is (= (:declared-operation-ids catalog)
                   (:declared-operation-ids (operation-set/check-operation-set! smaller))
                   (:declared-operation-ids (operation-set/check-operation-set! renamed))))
            (doseq [[bad unexpected] [[smaller #{}] [renamed #{:test/substitute}]]]
              (with-redefs-fn {source-var (constantly (wrap bad))
                               #'authoring/prepare-backbone! effect}
                (fn []
                  (let [err (fixture/error-data prepare)]
                    (is (= ::original/rule-inventory-mismatch (:error/type err)))
                    (is (= app (:application err)))
                    (is (= #{id} (:missing-invariants err)))
                    (is (= unexpected (:unexpected-invariants err)))))))))
        (with-redefs-fn {source-var (constantly (wrap (dissoc catalog :initial-condition)))
                         #'authoring/prepare-backbone! effect}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= ::original/rule-inventory-mismatch (:error/type err)))
              (is (false? (:initial-condition-present? err))))))
        (doseq [[path declaration expected] [[[:initial-condition]
                                              (assoc (:initial-condition catalog) :expression [:unknown])
                                              :gesso.assurance.rule/invalid-rule]
                                             [[:invariants (first required)]
                                              {:readers #{} :expression [:literal 42]}
                                              :gesso.assurance.rule-type/invalid-rule-type]]]
          (let [bad (assoc-in catalog path declaration)]
            (with-redefs-fn {source-var (constantly (wrap bad))
                             #'authoring/prepare-backbone! effect}
              (fn []
                (let [err (fixture/error-data prepare)]
                  (is (= expected (:error/type err)))
                  (is (= path (:rule-path err))))))))
        (is (identical? original-prepare authoring/prepare-backbone!))
        ;; Restore the original rules and execute the real preparation path.
        (is (backbone/operation-acquisition-assembly? (:backbone (prepare))))))
    (is (empty? @calls))))
