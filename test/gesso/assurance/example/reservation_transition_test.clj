(ns gesso.assurance.example.reservation-transition-test
  (:require [clojure.test :refer [deftest is testing]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.reservation-transition :as reservation]
            [gesso.assurance.proof.transition :as abstract]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.assurance.proof.claim-proof-binding :as claim-binding]
            [gesso.live.application-preflight.fixture :as fixture]))

(defn- checked-source [catalog]
  (let [graph (dependency/build-application-dependency-graph! catalog)]
    [graph (dependency/check-application-dependencies! catalog graph)]))

(def ^:private available
  {:slot/status :available :slot/active-claims 0 :slot/audit-tag :audit/original})
(def ^:private reserved
  {:slot/status :reserved :slot/active-claims 1 :slot/audit-tag :audit/original})

(deftest original-reserve-then-release-typed-witnesses
  (let [[graph closure] (checked-source (pilot/reservation-catalog))
        check! #(reservation/require-transition! graph closure %1 %2 {} %3)
        reserve (check! :slot/reserve available reserved)
        release (check! :slot/release reserved available)]
    (doseq [r [reserve release]]
      (is (= :matched-abstract-transition (:status r)))
      (is (= :example/reservation (:application-id r)))
      (is (= :slot/reservation-lifecycle (get-in r [:contract :catalog-id])))
      (is (= #{:slot/audit-tag} (get-in r [:contract :frame])))
      (is (= #{:slot/status :slot/active-claims} (get-in r [:contract :writes])))
      (is (= :none (:authority r)))
      (is (= :not-issued (:certificate r)))
      (is (= :not-admitted (:admission r))))
    (is (= :slot/release (:operation release)))
    (is (= [:= [:read :slot/status] [:literal :reserved]]
           (get-in release [:contract :guard :expression])))
    (is (= {:slot/status [:literal :available] :slot/active-claims [:literal 0]}
           (get-in release [:contract :assignments])))
    (is (not= (get-in reserve [:contract :transition-fingerprint])
              (get-in release [:contract :transition-fingerprint])))
    (doseq [[label before after component]
            [[:wrong-prestate available available :guard-holds?]
             [:wrong-replacement reserved (assoc available :slot/active-claims 1) :assignments-hold?]
             [:audit-changed reserved (assoc available :slot/audit-tag :audit/changed) :frame-holds?]]]
      (testing (str label)
        (let [e (fixture/error-data #(check! :slot/release before after))]
          (is (= ::reservation/transition-mismatch (:error/type e)))
          (is (false? (get-in e [:observed component])))
          (is (= (:observed e) (:independent e))))))
    (doseq [[before after] [[(dissoc reserved :slot/audit-tag) available]
                            [(assoc reserved :slot/status :claimed) available]
                            [reserved (assoc available :slot/active-claims "0")]
                            [reserved (assoc available :request/status :open)]]]
      (is (some? (fixture/error-data #(check! :slot/release before after)))))
    (is (= ::reservation/unknown-operation
           (:error/type (fixture/error-data #(check! :request/claim reserved available)))))))

(deftest foreign-claim-binding-cannot-qualify-release
  (let [[graph closure] (checked-source (pilot/reservation-catalog))
        [claim-graph claim-closure] (checked-source (claim/catalog))
        binding (claim-binding/bind! (claim/model-source) (Object.))
        check! #(reservation/require-transition! %1 %2 :slot/release reserved {} available)]
    (is (dependency/checked-application-dependencies? claim-closure))
    (is (= :conditional-result-bound (get-in binding [:observation :status])))
    (is (= :stale-application-source (:reason (fixture/error-data #(check! claim-graph claim-closure)))))
    (is (= :stale-application-source (:reason (fixture/error-data #(check! graph claim-closure)))))
    (is (= :unrecognized-closure-handle (:reason (fixture/error-data #(check! graph binding)))))
    (is (= :unrecognized-closure-handle (:reason (fixture/error-data #(check! graph (:observation binding))))))
    (is (= :matched-abstract-transition (:status (check! graph closure))))))

(deftest selected-reservation-requires-both-original-observations
  (let [[graph closure] (checked-source (pilot/reservation-catalog))
        check #(reservation/require-transition! graph closure :slot/reserve available {} reserved)
        primary abstract/observe-transition!
        secondary independent/observe-transition!
        cases [[#'abstract/observe-transition!
                (fn [d b i a] (primary d (assoc b :slot/active-claims 9) i a))]
               [#'abstract/observe-transition!
                (fn [d b i a] (assoc (primary d b i a) :authority :transaction))]
               [#'independent/observe-transition!
                (fn [d b i a] (secondary d (assoc b :slot/active-claims 9) i a))]
               [#'independent/observe-transition!
                (fn [d b i a] (assoc (secondary d b i a) :proof-status :proved))]]]
    (doseq [[target substitute] cases]
      (is (= :observation-source-mismatch
             (:reason (with-redefs-fn {target substitute} #(fixture/error-data check))))))
    (is (= :matched-abstract-transition (:status (check))))))
