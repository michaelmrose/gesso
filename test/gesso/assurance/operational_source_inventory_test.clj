(ns gesso.assurance.operational-source-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-source-inventory :as inventory]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.live.application-preflight.fixture :as fixture]))

(def claim-id :example/two-helper-claim)
(def reservation-id :example/reservation)

(deftest original-source-and-independent-omissions
  (let [{:keys [entries fingerprint]} (inventory/describe!)
        claim-ops (set (for [helper ["helper-1" "helper-2"]
                             branch ["accept" "refuse" "replay-accepted" "replay-rejected"]]
                         (keyword (str "fixture.claim." helper) branch)))
        expected (into #{[claim-id :catalog :fixture/claim-epoch]
                         [claim-id :initial-rule :fixture/claim-epoch]
                         [claim-id :invariant :claim/ownership-and-journal]
                         [claim-id :invariant :claim/nonnegative-revision]
                         [claim-id :command-route :request/claim]
                         [claim-id :fragment-route :request-list]
                         [claim-id :stream-route :request-list]
                         [reservation-id :catalog :slot/reservation-lifecycle]
                         [reservation-id :initial-rule :slot/reservation-lifecycle]
                         [reservation-id :invariant :slot/status-domain]
                         [reservation-id :invariant :slot/nonnegative-claims]
                         [reservation-id :invariant :slot/at-most-one-claim]
                         [reservation-id :abstract-operation :slot/reserve]
                         [reservation-id :abstract-operation :slot/release]
                         [reservation-id :command-route :slot/reserve]
                         [reservation-id :command-route :slot/release]
                         [reservation-id :fragment-route :reservation-slot]
                         [reservation-id :stream-route :reservation-slot]}
                       (map #(vector claim-id :abstract-operation %) claim-ops))
        missing #{[claim-id :abstract-operation :fixture.claim.helper-1/replay-rejected]
                  [reservation-id :invariant :slot/at-most-one-claim]
                  [reservation-id :command-route :slot/release]
                  [claim-id :stream-route :request-list]}
        changed [reservation-id :abstract-operation :slot/reserve]
        unexpected [claim-id :command-route :request/cancel]
        proposal (-> (apply dissoc entries missing)
                     (assoc-in [changed :writes] #{})
                     (assoc unexpected []))
        report (inventory/compare-source! proposal)]
    (is (= expected (set (keys entries))))
    (is (= :description-matched (:status (inventory/compare-source! entries))))
    (is (= missing (:missing report)))
    (is (= #{changed} (:mismatched report)))
    (is (= #{unexpected} (:unexpected report)))
    (is (= :incomplete-or-mismatched (:status report)))
    (is (= fingerprint (:fingerprint report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))
    (is (= :not-established (:physical-coverage report)))
    (is (= expected (:missing (inventory/compare-source! {}))))))

(defn- reservation-inputs [ids calls]
  {:executors (zipmap ids (repeat (fn [_] (swap! calls inc))))
   :principal-fn (constantly fixture/trusted-principal)
   :authorized? (constantly false) :query (fn [_ id] {:id id})
   :render (fn [{:keys [id]}] [:section {:id (str "reservation-slot-" id)}])})

(deftest selected-prepared-routes-and-smaller-valid-backbone
  (let [calls (atom 0)
        claim-backbone (:backbone (claim/prepare-backbone!
                                   {:executor (fn [_] (swap! calls inc))
                                    :principal-fn (constantly fixture/trusted-principal)
                                    :may-read? (constantly true) :may-claim? (constantly true)
                                    :csrf-for (constantly "token")}))
        catalog (pilot/reservation-catalog)
        full (:backbone (reservation/prepare-backbone! (reservation-inputs #{:slot/reserve :slot/release} calls)))
        reduced (-> catalog (update :declared-operation-ids disj :slot/release)
                    (update :operations #(filterv (fn [entry] (= :slot/reserve (:id entry))) %)))
        source-error (with-redefs [pilot/reservation-catalog (constantly reduced)]
                       (fixture/error-data #(reservation/prepare-backbone! (reservation-inputs #{:slot/reserve} calls))))
        ;; Deliberate source-gate fault injection, only for the independent
        ;; route comparison control. The real selected preparation refuses.
        smaller (with-redefs [pilot/reservation-catalog (constantly reduced)
                              original-rules/require-original-rules! (fn [_ catalog] (operation-set/check-operation-set! catalog))]
                  (:backbone (reservation/prepare-backbone! (reservation-inputs #{:slot/reserve} calls))))
        wrong (with-redefs [reservation/surface (assoc reservation/surface :fragment-route "/wrong-fragment")]
                (:backbone (reservation/prepare-backbone! (reservation-inputs #{:slot/reserve :slot/release} calls))))
        claim-report (inventory/compare-prepared-routes! claim-id claim-backbone)
        reservation-report (inventory/compare-prepared-routes! reservation-id full)
        missing (inventory/compare-prepared-routes! reservation-id smaller)]
    (doseq [r [claim-report reservation-report]]
      (is (= :current (:prepared-assembly r)))
      (is (= :description-matched (:status r)))
      (is (= (:required-routes r) (:observed-routes r)))
      (is (= :not-established (:physical-coverage r))))
    (is (= 3 (count (:required-routes claim-report))))
    (is (= 4 (count (:required-routes reservation-report))))
    (is (= ::original-rules/rule-use-site-mismatch (:error/type source-error)))
    (is (= #{[:guards :slot/release]} (:missing-use-sites source-error)))
    (is (= :current (:prepared-assembly missing)))
    (is (= #{[reservation-id :command-route :slot/release]} (:missing missing)))
    (is (= :incomplete-or-mismatched (:status missing)))
    (is (= (:fingerprint reservation-report) (:fingerprint missing)))
    (is (= :invalid-or-unavailable (:prepared-assembly (inventory/compare-prepared-routes! claim-id {}))))
    (is (thrown? clojure.lang.ExceptionInfo (inventory/compare-prepared-routes! :example/unknown full)))
    (let [report (inventory/compare-prepared-routes! reservation-id wrong)]
      (is (= :current (:prepared-assembly report)))
      (is (= #{[reservation-id :fragment-route :reservation-slot]} (:mismatched report)))
      (is (= :incomplete-or-mismatched (:status report))))
    (let [report (inventory/compare-prepared-routes! claim-id full)]
      (is (= :current (:prepared-assembly report)))
      (is (= (set (keys (:required-routes claim-report))) (:missing report)))
      (is (= 4 (count (:unexpected report)))))
    (is (zero? @calls))))
