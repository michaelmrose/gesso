(ns gesso.assurance.example.reservation-assembly-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.claim-requirements :as claim-requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.optimistic.execution-preflight :as execution]))

(defn- inputs [calls]
  {:executors (into {} (map (fn [op] [op (fn [_] (swap! calls conj op)
                                         {:resolution :rejected :reason :test-only})]))
                   (:declared-operation-ids (pilot/reservation-catalog)))
   :principal-fn (constantly fixture/trusted-principal)
   :authorized? (fn [_ _] false)
   :query (fn [_ id] {:id id})
   :render (fn [{:keys [id]}] [:section {:id (str "reservation-slot-" id)}])})

(deftest original-reservation-through-public-application-assembly
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom []) input (inputs calls)
           {:keys [backbone original]} (reservation/prepare-backbone! input)
           artifact (fixture/child-path dir "reservation.js")
           ;; Test-only recorded bytes, NOT a compiled browser artifact.
           _ (fixture/record-artifact! backbone artifact)
           prepared (reservation/prepare! (assoc input :artifact-path artifact))
           assembly (:assembly prepared)
           report (:original prepared)
           exec (:execution-assembly backbone)
           ids #{:slot/reserve :slot/release}]
       (is (application/application-assembly? assembly))
       (is (= reservation/application-id (:name assembly) (:application-id report)))
       (is (= ids (:operation-ids report) (set (keys (get-in prepared [:browser :plan-registry :plans])))
              (set (keys (get-in exec [:server :operations])))))
       (is (= (pilot/reservation-catalog) (:catalog report)))
       (is (= (:source-fingerprint original) (:source-fingerprint report)))
       (is (not= (:application-id report) claim-requirements/application-id))
       (is (not= (:source-fingerprint report)
                 (:source-fingerprint (claim-requirements/describe! (claim/model-source)))))
       (is (= {:slot/reserve :matched-prepared :slot/release :matched-prepared} (:dispositions report)))
       (is (= #{} (:missing report) (:unexpected report)))
       (doseq [op ids]
         (is (= (str "/__gesso_proving/slot/" (name op)) (get-in report [:routes op :path])))
         (is (= #{:gesso-proving-reservation} (get-in exec [:server :operations op :published-change-topics]))))
       (is (= :none (:authority report)))
       (is (= :not-issued (:certificate report)))
       (is (empty? @calls))))))

(deftest omission-does-not-redefine-original-inventory
  (let [input (inputs (atom []))
        incomplete (update input :executors dissoc :slot/release)
        original (reservation/describe!)
        error (fixture/error-data #(reservation/prepare-backbone! incomplete))
        ;; A fully consistent smaller product must now be refused at the
        ;; selected source boundary. Fault-inject the older catalog-only
        ;; check to construct the adversarial product for the downstream
        ;; coverage control; restore the real checks before comparing.
        reduced (-> (:catalog original)
                    (update :declared-operation-ids disj :slot/release)
                    (update :operations #(filterv (fn [entry] (= :slot/reserve (:id entry))) %)))
        source-error (with-redefs [pilot/reservation-catalog (constantly reduced)]
                       (fixture/error-data #(reservation/prepare-backbone! incomplete)))
        smaller (with-redefs [pilot/reservation-catalog (constantly reduced)
                              original-rules/require-original-rules! (fn [_ catalog] (operation-set/check-operation-set! catalog))]
                  (get-in (reservation/prepare-backbone! incomplete)
                          [:backbone :execution-assembly]))
        report (reservation/compare-prepared! smaller)]
    (is (= ::reservation/invalid-preparation (:error/type error)))
    (is (= #{:slot/release} (:missing error)))
    (is (= ::original-rules/rule-use-site-mismatch (:error/type source-error)))
    (is (= #{[:guards :slot/release]} (:missing-use-sites source-error)))
    (is (execution/execution-assembly? smaller))
    (is (= #{:slot/reserve :slot/release} (:operation-ids report)))
    (is (= (:source-fingerprint original) (:source-fingerprint report)))
    (is (= #{:slot/release} (:missing report)))
    (is (= {:slot/reserve :matched-prepared :slot/release :missing} (:dispositions report)))
    (is (= #{} (:unexpected report)))
    (is (= ::reservation/incomplete-assembly
           (:error/type (fixture/error-data #(reservation/require-coverage! smaller)))))
    (is (= :invalid-or-unavailable (:prepared-assembly (reservation/compare-prepared! {}))))
    (is (= #{:request/claim}
           (:unexpected (fixture/error-data
                         #(reservation/prepare-backbone!
                           (assoc-in input [:executors :request/claim] identity))))))))

(deftest malformed-source-and-invalid-products-fail-closed
  (let [original (pilot/reservation-catalog)
        malformed (update original :operations pop)
        foreign (fixture/execution-assembly
                 {:request/claim (fixture/trusted-operation :request/claim {})})
        report (reservation/compare-prepared! foreign)]
    (is (execution/execution-assembly? foreign))
    (is (= #{:request/claim} (:unexpected report)))
    (is (= #{:slot/reserve :slot/release} (:missing report)))
    (is (= ::reservation/incomplete-assembly
           (:error/type (fixture/error-data #(reservation/require-coverage! foreign)))))
    (is (= ::reservation/incomplete-assembly
           (:error/type (fixture/error-data #(reservation/require-coverage! {})))))
    (with-redefs [pilot/reservation-catalog (constantly malformed)]
      (is (= :gesso.assurance.proof.operation-set/invalid-operation-set
             (:error/type (fixture/error-data reservation/describe!)))))))
