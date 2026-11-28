(ns gesso.assurance.example.claim-model-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.transition :as construction]
            [gesso.assurance.proof.transition :as abstract]
            [gesso.assurance.proof.independent-transition-semantics :as independent]))

;; Expected states and outcomes are independent of the guard/replacement
;; declarations. Do not derive these expectations from the model.
(def ^:private initial
  {:request/status :open :request/revision 0 :assignment/helper nil
   :journal/one nil :journal/two nil :membership/one true :membership/two true})

(deftest public-model-realizes-each-declared-alternative
  (let [catalog (model/catalog)
        operations (into {} (map (juxt :id :construction)) (:operations catalog))
        observed (fn [id before after expected?]
                   (let [transition (:transition (construction/build-guarded-replacement! (get operations id)))]
                     (is (= expected? (:matches? (abstract/observe-transition! transition before {} after))) (str id))
                     (is (= expected? (:matches? (independent/observe-transition! transition before {} after))) (str id))))]
    (is (= #{:fixture.claim.helper-1/accept :fixture.claim.helper-1/refuse
             :fixture.claim.helper-1/replay-accepted :fixture.claim.helper-1/replay-rejected
             :fixture.claim.helper-2/accept :fixture.claim.helper-2/refuse
             :fixture.claim.helper-2/replay-accepted :fixture.claim.helper-2/replay-rejected}
           (set (keys operations)) (:declared-operation-ids catalog)))
    (doseq [[helper own other membership accept refuse replay-accepted replay-rejected]
            [["helper-1" :journal/one :journal/two :membership/one
              :fixture.claim.helper-1/accept :fixture.claim.helper-2/refuse
              :fixture.claim.helper-1/replay-accepted :fixture.claim.helper-2/replay-rejected]
             ["helper-2" :journal/two :journal/one :membership/two
              :fixture.claim.helper-2/accept :fixture.claim.helper-1/refuse
              :fixture.claim.helper-2/replay-accepted :fixture.claim.helper-1/replay-rejected]]]
      (let [won (assoc initial :request/status :claimed :request/revision 1 :assignment/helper helper own :accepted)
            settled (assoc won other :rejected)
            ineligible (assoc initial membership false)]
        (observed accept initial won true)
        (observed refuse won settled true)
        (observed replay-accepted settled settled true)
        (observed replay-rejected settled settled true)
        (observed accept ineligible (assoc won membership false) false)
        (observed accept won won false)
        (observed refuse initial (assoc initial other :rejected) false)
        (observed replay-accepted initial initial false)
        (observed replay-rejected won won false)
        (observed replay-rejected settled (assoc settled :assignment/helper nil) false)))))

(deftest public-outcomes-and-mapping-are-the-original-business-contract
  (let [{:keys [catalog target-map outcome-declarations publication-derivations]} (model/model-source)
        claimed (fn [helper] {:arguments {:request-id "r1"} :outcome {:outcome :request/claimed :helper helper}})
        refused {:arguments {:request-id "r1"} :outcome {:outcome :request/not-claimable :reason :already-claimed}}]
    (is (= {:fixture.claim.helper-1/accept (claimed "helper-1")
            :fixture.claim.helper-2/accept (claimed "helper-2")
            :fixture.claim.helper-1/refuse refused
            :fixture.claim.helper-2/refuse refused} outcome-declarations))
    (is (= [:nullable-document :request_assignments "primary-r1" :helper] (:assignment/helper target-map)))
    (is (= [:document :memberships "helper-1" :active] (:membership/one target-map)))
    (is (= [:document :memberships "helper-2" :active] (:membership/two target-map)))
    (is (= (:declared-operation-ids catalog) (set (keys publication-derivations))))
    (is (= #{:fixture.claim.helper-1/accept :fixture.claim.helper-2/accept}
           (into #{} (keep (fn [[id d]] (when d id))) publication-derivations)))
    (doseq [id [:fixture.claim.helper-1/accept :fixture.claim.helper-2/accept]]
      (is (= #{:request :request-assignment} (set (map :topic (get-in publication-derivations [id :contributions]))))))))
