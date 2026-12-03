(ns gesso.assurance.example.shared-authoring-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-model :as claim-model]
            [gesso.assurance.example.claim-view :as claim-view]
            [gesso.assurance.example.reservation-view :as reservation-view]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.model :as model]
            [gesso.live.outbox.claim-semantic-fixture :as mapped]
            [gesso.live.outbox.host :as host]
            [gesso.live.ui :as ui]
            [gesso.model.inductive-plan :as induction]))

(deftest both-original-applications-use-the-same-authoring-entry
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           execute (fn [_] (swap! calls conj :executed))
           c-input {:executor execute :principal-fn (constantly fixture/trusted-principal)
                    :may-read? #(= :claim (:policy %)) :may-claim? (constantly false)
                    :csrf-for (constantly "claim-token")}
           r-input {:executors {:slot/reserve execute :slot/release execute}
                    :principal-fn (constantly fixture/trusted-principal)
                    :authorized? (fn [ctx id] (and (= :reservation (:policy ctx)) (= "s1" id)))
                    :query (fn [_ id] {:id id}) :render (fn [{:keys [id]}] [:section {:id id}])}
           c (claim/prepare-backbone! c-input)
           r (reservation/prepare-backbone! r-input)
           c-path (fixture/child-path dir "claim.js")
           r-path (fixture/child-path dir "reservation.js")]
       (fixture/record-artifact! (:backbone c) c-path)
       (fixture/record-artifact! (:backbone r) r-path)
       (let [c (claim/prepare! (assoc c-input :artifact-path c-path))
             r (reservation/prepare! (assoc r-input :artifact-path r-path))]
         (doseq [[app id ops] [[c requirements/application-id #{:request/claim}]
                               [r reservation/application-id #{:slot/reserve :slot/release}]]]
           (is (application/application-assembly? (:assembly app)))
           (is (= id (get-in app [:assembly :name]) (get-in app [:original :application-id])))
           (is (= ops (set (keys (get-in app [:prepared-server :operations])))))
           (is (= :none (get-in app [:original :authority])))
           (is (= :not-issued (get-in app [:original :certificate]))))
         (is (not= (get-in c [:original :source-fingerprint]) (get-in r [:original :source-fingerprint])))
         (is (= "request-list-l1" (model/fragment-dom-id (:compiled c) :request-list "l1")))
         (is (= "reservation-slot-s1" (model/fragment-dom-id (:compiled r) :reservation-slot "s1")))
         (is (true? (model/authorized-for-scope? (:compiled c) {:policy :claim} :request-list "l1")))
         (is (false? (model/authorized-for-scope? (:compiled c) {:policy :reservation} :request-list "l1")))
         (is (true? (model/authorized-for-scope? (:compiled r) {:policy :reservation} :reservation-slot "s1")))
         (is (false? (model/authorized-for-scope? (:compiled r) {:policy :claim} :reservation-slot "s1")))
         (is (thrown? clojure.lang.ExceptionInfo (claim/prepare! (assoc c-input :artifact-path r-path))))
         (is (thrown? clojure.lang.ExceptionInfo (reservation/prepare! (assoc r-input :artifact-path c-path))))
         (is (empty? @calls)))))))

(deftest shared-entry-rejects-incomplete-inventory-before-callbacks
  (let [calls (atom 0)
        bad {:name :example/omission :operation-ids #{:slot/reserve :slot/release}
             :browser-declaration {:required-plan-keys #{:slot/reserve} :plans {:slot/reserve {}}}
             :operation-options {:slot/reserve {:operation :slot/reserve}}
             :routes {:slot/reserve {}} :principal-fn identity
             :live-declaration (fn [_] (swap! calls inc))}]
    (is (= ::authoring/invalid-inventory (:error/type (fixture/error-data #(authoring/prepare-backbone! bad)))))
    (is (zero? @calls))))

(defn- claim-surfaces [caps]
  {:board [:section {:id "request-list-l1"}
           (claim-view/claim-control (claim-model/model-source)
             (ui/with-optimistic-operation-capabilities {} caps)
             {:may-claim? true :open? true :csrf "sample-csrf"
              :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}})]})

(defn- reservation-surfaces [caps]
  (let [ctx (ui/with-optimistic-operation-capabilities {} caps)
        observed {:slot-id "s1" :permitted-operations #{:slot/reserve :slot/release}
                  :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
                  :csrf "sample-csrf"}]
    (into {} (for [[surface op status] [[:available :slot/reserve :available]
                                        [:reserved :slot/release :reserved]]]
               [surface [:section {:id "reservation-slot-s1"}
                         (reservation-view/operation-control ctx op
                           (assoc observed :state {:slot/status status}))]]))))

(deftest public-authoring-derives-and-enforces-sampled-affordances
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           execute (fn [& args] (swap! calls conj args))
           c-input {:executor execute :principal-fn (constantly fixture/trusted-principal)
                    :may-read? (constantly true) :may-claim? (constantly true)
                    :csrf-for (constantly "token") :render-surfaces claim-surfaces}
           r-input {:executors {:slot/reserve execute :slot/release execute}
                    :principal-fn (constantly fixture/trusted-principal)
                    :authorized? (constantly true) :query (fn [_ id] {:id id})
                    :render (fn [{:keys [id]}] [:section {:id id}])
                    :render-surfaces reservation-surfaces}
           c-path (fixture/child-path dir "claim.js")
           r-path (fixture/child-path dir "reservation.js")
           c-input (assoc c-input :artifact-path c-path)
           r-input (assoc r-input :artifact-path r-path)]
       (fixture/record-artifact! (:backbone (claim/prepare-backbone! c-input)) c-path)
       (fixture/record-artifact! (:backbone (reservation/prepare-backbone! r-input)) r-path)
       (doseq [[app ops names] [[(claim/prepare! c-input) #{:request/claim} #{:board}]
                                [(reservation/prepare! r-input) #{:slot/reserve :slot/release} #{:available :reserved}]]]
         (let [explain (application/explain (:assembly app))
               audit (:semantic-audit explain)]
           (is (= ops (set (keys (:operations explain)))
                  (set (keys (:operation-cards audit))) (set (map :operation (:affordances explain)))))
           (is (= names (:rendered-surface-names explain)))
           (is (= :closed-relative-to-supplied-rendered-surfaces (get-in explain [:affordance-closure :status])))
           (is (= (count ops) (get-in explain [:affordance-closure :affordance-count])))
           (is (= #{:rendered-surface-enumeration-completeness-not-yet-modeled}
                  (set (map :kind (:open-obligations explain)))))
           (is (= :not-carried-by-application-assembly (get-in explain [:canonical-html-enforcement :installation-proof])))
           (is (false? (get-in audit [:inspection-scope :complete-business-policy-inventory?])))
           (is (= ops (set (map :operation (:opaque-model-boundaries audit)))))
           (is (every? (comp false? :discharged?) (:opaque-model-boundaries audit)))
           (is (= :none (get-in app [:original :authority])))))
       (let [bad-c (assoc c-input :render-surfaces (fn [_] {:board [:button {:hx-post "/operations/request/claim"} "Claim"]}))
             bad-r (assoc r-input :render-surfaces (fn [_] {:reserved [:form {:method "post" :action "/__gesso_proving/slot/release"} [:button "Release"]]}))
             mapped-source (mapped/physical-mapped-admission-source (mapped/bound-inductive-source!))
             admission (induction/build-inductive-mapped-admission! mapped-source)
             host-calls (atom 0)
             check! (fn [err surface operation]
                      (is (= :application-backbone-preflight-failed (:error/kind err)))
                      (is (some #(and (= :rendered-semantic-route-without-choreo-operation (:kind %))
                                      (= surface (:surface %)) (= #{operation} (:candidate-operations %)))
                                (get-in err [:preflight :errors]))))]
         (with-redefs [host/start! (fn [& _] (swap! host-calls inc) (throw (ex-info "Unexpected host startup" {})))]
           ;; An ordinary business-rule edit must stop the public startup
           ;; path before acquiring the provider, not merely fail a model test.
           (let [catalog (claim-model/catalog)
                 broken (assoc-in catalog [:invariants :claim/nonnegative-revision :expression 2 1] "0")
                 options (assoc c-input :mapped-source mapped-source :admission admission
                                :initializer [] :authorize-request? (constantly true) :observe! identity)
                 err (with-redefs [claim-model/catalog (constantly broken)]
                       (fixture/error-data #(claim/start! options)))]
             (is (not= catalog broken))
             (is (= :candidate/original-source (:candidate-requirement err)))
             (is (= :gesso.assurance.rule-type/invalid-rule-type (:error/type err)))
             (is (= :expected-nonnullable-integers (:reason err)))
             (is (= [:invariants :claim/nonnegative-revision :expression] (:source-path err)))
             (is (= [:invariants :claim/nonnegative-revision] (:rule-path err)))
             (is (= :integer (:left-type err)))
             (is (= :string (:right-type err)))
             (is (some-> (:repair err) (.contains "integer operands")))
             (is (= :blocked (get-in err [:candidate-report :status])))
             (is (= :not-examined (get-in err [:candidate-report :requirements :candidate/browser-artifact])))
             (is (zero? @host-calls)))
           (let [err (fixture/error-data #(claim/start! (assoc bad-c :mapped-source mapped-source :admission admission
                                                      :initializer [] :authorize-request? (constantly true) :observe! identity)))]
             (check! err :board :request/claim)
             (is (= :candidate/application-assembly (:candidate-requirement err))))
           (check! (fixture/error-data #(host/start! (:assembly (reservation/prepare! bad-r)) identity {})) :reserved :slot/release)
           (is (zero? @host-calls)))
         (is (= ::authoring/invalid-render-surfaces
                (:error/type (fixture/error-data #(reservation/prepare! (assoc r-input :render-surfaces nil))))))
         (is (= :invalid-rendered-surfaces
                (:error/kind (fixture/error-data #(claim/prepare! (assoc c-input :render-surfaces (constantly {}))))))))
       ;; Repair the authored view, not the assurance inventory.
       (is (application/application-assembly? (:assembly (claim/prepare! c-input))))
       (is (application/application-assembly? (:assembly (reservation/prepare! r-input))))
       (is (empty? @calls))))))

(deftest sampled-authoring-refuses-missing-original-affordances
  (fixture/with-temp-dir
   (fn [dir]
     (let [executions (atom 0)
           renders (atom 0)
           execute (fn [& _] (swap! executions inc))
           inputs {:executors {:slot/reserve execute :slot/release execute}
                   :principal-fn (constantly fixture/trusted-principal)
                   :authorized? (constantly true) :query (fn [_ id] {:id id})
                   :render (fn [{:keys [id]}] [:section {:id id}])
                   :artifact-path (fixture/child-path dir "reservation.js")}
           prepare (fn [f]
                     (reservation/prepare!
                      (assoc inputs :render-surfaces
                             (fn [caps] (swap! renders inc) (f (reservation-surfaces caps))))))]
       (fixture/record-artifact! (:backbone (reservation/prepare-backbone! inputs))
                                 (:artifact-path inputs))
       (doseq [[mutate missing] [[#(dissoc % :reserved) #{[:reserved :slot/release]}]
                                [#(assoc % :reserved [:section "No control"])
                                 #{[:reserved :slot/release]}]
                                [#(assoc % :reserved (:available %))
                                 #{[:reserved :slot/release]}]]]
         (let [error (fixture/error-data #(prepare mutate))]
           (is (= ::authoring/incomplete-sampled-affordances (:error/type error)))
           (is (= missing (:missing error)))))
       (is (application/application-assembly? (:assembly (prepare identity))))
       (is (application/application-assembly? (:assembly (reservation/prepare! inputs))))
       (is (= 4 @renders))
       (is (zero? @executions))))))

(deftest claim-sampled-authoring-refuses-missing-original-control
  (fixture/with-temp-dir
   (fn [dir]
     (let [executions (atom 0)
           inputs {:executor (fn [& _] (swap! executions inc))
                   :principal-fn (constantly fixture/trusted-principal)
                   :may-read? (constantly true) :may-claim? (constantly true)
                   :csrf-for (constantly "token")
                   :artifact-path (fixture/child-path dir "claim.js")}
           prepare (fn [f] (claim/prepare! (assoc inputs :render-surfaces
                                                  (comp f claim-surfaces))))]
       (fixture/record-artifact! (:backbone (claim/prepare-backbone! inputs)) (:artifact-path inputs))
       (doseq [mutate [(constantly {:board [:section "No control"]})
                       #(hash-map :other (:board %))]]
         (let [error (fixture/error-data #(prepare mutate))]
           (is (= ::authoring/incomplete-sampled-affordances (:error/type error)))
           (is (= #{[:board :request/claim]} (:missing error)))))
       (is (application/application-assembly? (:assembly (prepare identity))))
       (is (application/application-assembly? (:assembly (claim/prepare! inputs))))
       (is (zero? @executions))))))
