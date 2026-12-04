(ns gesso.assurance.example.shared-authoring-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-model :as claim-model]
            [gesso.assurance.example.claim-choreo :as claim-choreo]
            [gesso.choreo.verify :as verify]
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
            [gesso.live.optimistic.choreo :as optimistic]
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

(deftest public-construction-omissions-do-not-redefine-reservation
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           execute (fn [& _] (swap! calls inc))
           inputs {:executors {:slot/reserve execute :slot/release execute}
                   :principal-fn (constantly fixture/trusted-principal)
                   :authorized? (constantly true) :query (fn [_ id] {:id id})
                   :render (fn [{:keys [id]}] [:section {:id id}])}
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           full (with-redefs [authoring/prepare-backbone!
                              (fn [opts] (reset! supplied opts) (prepare opts))]
                  (reservation/prepare-backbone! inputs))
           original (reservation/describe!)
           full-path (fixture/child-path dir "full.js")]
       (fixture/record-artifact! (:backbone full) full-path)
       (doseq [[omitted kept surface] [[:slot/release :slot/reserve :available]
                                       [:slot/reserve :slot/release :reserved]]]
         (let [reduce-input (fn [opts]
                              (-> opts
                                  (update :operation-ids disj omitted)
                                  (update :operation-options dissoc omitted)
                                  (update :routes dissoc omitted)
                                  (update-in [:browser-declaration :required-plan-keys] disj omitted)
                                  (update-in [:browser-declaration :plans] dissoc omitted)))
               smaller (prepare (reduce-input @supplied))
               path (fixture/child-path dir (str (name kept) ".js"))
               render (fn [caps]
                        {surface [:section {:id "reservation-slot-s1"}
                                  (reservation-view/operation-control
                                   (ui/with-optimistic-operation-capabilities {} caps) kept
                                   {:slot-id "s1" :permitted-operations #{kept}
                                    :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
                                    :csrf "sample-csrf" :state {:slot/status surface}})]})
               _ (fixture/record-artifact! (:backbone smaller) path)
               options {:artifact-path path :render-surfaces render}
               generic (authoring/require-authored-application! reservation/application-id smaller options)
               error (fixture/error-data
                      #(with-redefs [authoring/prepare-backbone! (comp prepare reduce-input)]
                         (reservation/prepare! (merge inputs options))))
               sample-error (fixture/error-data
                             #(authoring/require-authored-application! reservation/application-id
                                (assoc smaller :required-sampled-affordances (:required-sampled-affordances original)) options))]
           ;; Inject a valid intermediate product after selected preparation.
           ;; The final source-owned admission must not trust its inventory.
           (let [error (with-redefs [reservation/prepare-backbone! (constantly smaller)]
                         (fixture/error-data #(reservation/prepare! (merge inputs options))))]
             (is (= ::authoring/original-route-mismatch (:error/type error)))
             (is (= #{[reservation/application-id :command-route omitted]} (:missing error))))
           (is (application/application-assembly? generic))
           (is (= #{kept} (set (keys (:operations (application/explain generic))))))
           (is (= #{[surface kept]} (set (map (juxt :surface :operation) (:affordances (application/explain generic))))))
           (is (= ::reservation/incomplete-assembly (:error/type error)))
           (is (= #{omitted} (get-in error [:report :missing])))
           (is (= (:source-fingerprint original) (get-in error [:report :source-fingerprint])))
           (is (= ::authoring/incomplete-sampled-affordances (:error/type sample-error)))
           (is (= (set (filter #(= omitted (second %)) (:required-sampled-affordances original))) (:missing sample-error)))
           (is (= ::authoring/invalid-inventory
                  (:error/type (fixture/error-data #(prepare (update @supplied :routes dissoc omitted))))))))
       (let [wrong-route #(assoc-in % [:routes :slot/release :path] "/foreign/release")
             wrong (prepare (wrong-route @supplied))
             path (fixture/child-path dir "wrong-route.js")
             _ (fixture/record-artifact! (:backbone wrong) path)
             generic (authoring/require-authored-application! reservation/application-id wrong {:artifact-path path})
             error (fixture/error-data
                    #(with-redefs [authoring/prepare-backbone! (comp prepare wrong-route)]
                       (reservation/prepare! (assoc inputs :artifact-path path))))]
         (let [error (with-redefs [reservation/prepare-backbone! (constantly wrong)]
                       (fixture/error-data #(reservation/prepare! (assoc inputs :artifact-path path))))]
           (is (= ::authoring/original-route-mismatch (:error/type error)))
           (is (= #{[reservation/application-id :command-route :slot/release]} (:mismatched error))))
         (is (application/application-assembly? generic))
         (is (= ::reservation/incomplete-assembly (:error/type error)))
         (is (= {:slot/reserve :matched-prepared :slot/release :mismatch}
                (get-in error [:report :dispositions]))))
       (let [valid (reservation/prepare! (assoc inputs :artifact-path full-path :render-surfaces reservation-surfaces))]
         (is (application/application-assembly? (:assembly valid)))
         (is (= (:required-sampled-affordances original)
                (set (map (juxt :surface :operation) (:affordances (application/explain (:assembly valid))))))))
       (is (= original (reservation/describe!)))
       (is (zero? @calls))))))

(deftest final-claim-admission-retains-original-acquisition-routes
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           inputs {:executor (fn [_] (swap! calls inc))
                   :principal-fn (constantly fixture/trusted-principal)
                   :may-read? (constantly true) :may-claim? (constantly true)
                   :csrf-for (constantly "token")}
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           full (with-redefs [authoring/prepare-backbone!
                              (fn [opts] (reset! supplied opts) (prepare opts))]
                  (claim/prepare-backbone! inputs))
           full-path (fixture/child-path dir "full.js")
           wrong-path (fixture/child-path dir "wrong.js")
           wrong (prepare (assoc @supplied :stream-route "/foreign/events"))]
       (fixture/record-artifact! (:backbone full) full-path)
       (fixture/record-artifact! (:backbone wrong) wrong-path)
       (is (application/application-assembly?
            (authoring/require-authored-application! requirements/application-id wrong {:artifact-path wrong-path})))
       (let [error (with-redefs [claim/prepare-backbone! (constantly wrong)]
                     (fixture/error-data #(claim/prepare! (assoc inputs :artifact-path wrong-path))))]
         (is (= ::authoring/original-route-mismatch (:error/type error)))
         (is (= #{[requirements/application-id :stream-route :request-list]} (:mismatched error))))
       (is (application/application-assembly? (:assembly (claim/prepare! (assoc inputs :artifact-path full-path)))))
       (is (zero? @calls))))))

(deftest final-admission-retains-original-operation-roles
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           execute (fn [& _] (swap! calls inc))
           common {:principal-fn (constantly fixture/trusted-principal)}
           claim-input (merge common {:executor execute :may-read? (constantly true)
                                      :may-claim? (constantly true) :csrf-for (constantly "token")})
           reserve-input (merge common {:executors {:slot/reserve execute :slot/release execute}
                                        :authorized? (constantly true) :query (fn [_ id] {:id id})
                                        :render (fn [{:keys [id]}] [:section {:id id}])})
           prepare authoring/prepare-backbone!]
       (doseq [[app prepare-var finish inputs] [[requirements/application-id #'claim/prepare-backbone! claim/prepare! claim-input]
                                               [reservation/application-id #'reservation/prepare-backbone! reservation/prepare! reserve-input]]]
         (let [supplied (atom nil)
               full (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! supplied opts) (prepare opts))]
                      (@prepare-var inputs))
               full-path (fixture/child-path dir (str (name app) "-full.js"))]
           (fixture/record-artifact! (:backbone full) full-path)
           (doseq [roles [{:browser-role :browser :authority-role :foreign-authority}
                          {:browser-role :foreign-browser :authority-role :authority}]]
             (let [options (into {} (map (fn [[op opts]] [op (merge opts roles)])) (:operation-options @supplied))
                   plans (into {} (map (fn [[op opts]]
                                        [op (optimistic/command-plan (select-keys opts [:name :operation :browser-role :authority-role])
                                                                      (:browser-role roles))])) options)
                   altered (prepare (-> @supplied
                                        (assoc :operation-options options)
                                        (update :browser-declaration merge {:plans plans :browser-role (:browser-role roles)})))
                   path (fixture/child-path dir (str (name app) "-" (name (:browser-role roles)) ".js"))]
               (fixture/record-artifact! (:backbone altered) path)
               (is (application/application-assembly?
                    (authoring/require-authored-application! app altered {:artifact-path path})))
               (let [error (with-redefs-fn {prepare-var (constantly altered)}
                             #(fixture/error-data (fn [] (finish (assoc inputs :artifact-path path)))))]
                 (is (= ::authoring/original-role-mismatch (:error/type error)))
                 (is (= (set (keys options)) (:mismatched error))))))
           (is (application/application-assembly? (:assembly (finish (assoc inputs :artifact-path full-path)))))))
       (is (zero? @calls))))))

(deftest original-command-and-recovery-role-knowledge
  (let [claim-source (claim-choreo/derive! (claim-model/model-source))
        required #{:command-id :execution-id :operation :arguments :observed-basis}
        commands (cons (:command claim-source)
                       (map (comp :command reservation/derive-command!) [:slot/reserve :slot/release]))
        error-at? (fn [error kind state role key]
                    (and (= :gesso.choreo/verification-failed (:error/type error))
                         (some #(and (= kind (:kind %))
                                     (= [state role key] (mapv (:data %) [:state :role :value-key])))
                               (:errors error))))]
    (doseq [command commands]
      (let [entry :gesso.live.optimistic/derive-provisional
            valid (verify/verify! command {:entry-knowledge {:browser required}})]
        (is (verify/verified? valid))
        (is (= required (get-in valid [:verification :analysis :entry-knowledge :browser])))
        (is (= #{} (get-in valid [:verification :analysis :entry-knowledge :authority])))
        (doseq [key required]
          (is (error-at? (fixture/error-data #(verify/verify! command {:entry-knowledge {:browser (disj required key)}}))
                         :value-not-definitely-established entry :browser key))
          (is (error-at? (fixture/error-data #(verify/verify! command {:entry-knowledge {:browser (disj required key) :authority #{key}}}))
                         :knowledge-not-definitely-established entry :browser key)))))
    (let [graph (:supersession claim-source)
          provisional :gesso.live.optimistic/provisional
          observation :gesso.live.optimistic/authoritative
          basis :gesso.live.optimistic/authoritative-basis
          state :gesso.live.optimistic/resolve-supersession
          event :gesso.live.optimistic/authoritative-observed
          valid (verify/verify! graph {:entry-knowledge {:browser #{provisional}}})]
      (is (verify/verified? valid))
      (is (= #{provisional} (get-in valid [:verification :analysis :entry-knowledge :browser])))
      (is (= #{observation basis} (get-in valid [:verification :analysis :definitely-authoritatively-known-before-state state :browser])))
      (is (error-at? (fixture/error-data #(verify/verify! graph {:entry-knowledge {}}))
                     :value-not-definitely-established state :browser provisional))
      (is (error-at? (fixture/error-data #(verify/verify! graph {:entry-knowledge {:authority #{provisional}}}))
                     :knowledge-not-definitely-established state :browser provisional))
      (is (error-at? (fixture/error-data #(verify/verify!
                                          (update-in graph [:states :gesso.live.optimistic/await-authoritative-reread
                                                            :event-contracts event :required] disj observation)
                                          {:entry-knowledge {:browser #{provisional}}}))
                     :value-not-definitely-established state :browser observation)))))

(deftest final-admission-retains-original-command-inventory
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           execute (fn [& _] (swap! calls inc))
           common {:principal-fn (constantly fixture/trusted-principal)}
           claim-input (merge common {:executor execute :may-read? (constantly true)
                                      :may-claim? (constantly true) :csrf-for (constantly "token")})
           reserve-input (merge common {:executors {:slot/reserve execute :slot/release execute}
                                        :authorized? (constantly true) :query (fn [_ id] {:id id})
                                        :render (fn [{:keys [id]}] [:section {:id id}])})
           prepare authoring/prepare-backbone!]
       (doseq [[app prepare-var finish inputs op] [[requirements/application-id #'claim/prepare-backbone! claim/prepare! claim-input :request/claim]
                                                  [reservation/application-id #'reservation/prepare-backbone! reservation/prepare! reserve-input :slot/release]]]
         (let [supplied (atom nil)
               full (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! supplied opts) (prepare opts))]
                      (@prepare-var inputs))
               full-path (fixture/child-path dir (str (name app) "-original.js"))
               renamed (assoc-in @supplied [:operation-options op :name] :foreign/command)
               foreign-plan (optimistic/command-plan
                             (select-keys (get-in renamed [:operation-options op])
                                          [:name :operation :browser-role :authority-role])
                             (get-in renamed [:operation-options op :browser-role]))
               variants {:renamed (prepare (assoc-in renamed [:browser-declaration :plans op] foreign-plan))
                         :missing-publication (prepare (assoc-in @supplied [:operation-options op :published-change-topics] #{}))}
               original-routes (:observed-routes (authoring/compare-route-inventory! app {} (:backbone full)))]
           (fixture/record-artifact! (:backbone full) full-path)
           (doseq [[variant altered] variants]
             (let [path (fixture/child-path dir (str (name app) "-" (name variant) ".js"))
                   _ (fixture/record-artifact! (:backbone altered) path)
                   generic (authoring/require-authored-application! app altered {:artifact-path path})
                   renders (atom 0)]
               (is (application/application-assembly? generic))
               (is (= :description-matched
                      (:status (authoring/compare-route-inventory! app original-routes (:backbone altered)))))
               (let [error (with-redefs-fn {prepare-var (constantly altered)}
                             #(fixture/error-data
                               (fn [] (finish (assoc inputs :artifact-path path
                                                         :render-surfaces (fn [_] (swap! renders inc) {}))))))]
                 (is (= ::authoring/original-command-mismatch (:error/type error)))
                 (is (= #{op} (:mismatched error)))
                 (is (zero? @renders)))))
           (is (application/application-assembly? (:assembly (finish (assoc inputs :artifact-path full-path)))))))
       (is (zero? @calls))))))

(deftest final-source-admission-retains-original-sampled-affordances
  (fixture/with-temp-dir
   (fn [dir]
     (let [executions (atom 0)
           execute (fn [& _] (swap! executions inc))
           common {:principal-fn (constantly fixture/trusted-principal)}
           claim-input (merge common {:executor execute :may-read? (constantly true)
                                      :may-claim? (constantly true) :csrf-for (constantly "token")})
           reserve-input (merge common {:executors {:slot/reserve execute :slot/release execute}
                                        :authorized? (constantly true) :query (fn [_ id] {:id id})
                                        :render (fn [{:keys [id]}] [:section {:id id}])})]
       (doseq [[app inputs prepare-var finish render missing]
               [[requirements/application-id claim-input #'claim/prepare-backbone! claim/prepare!
                 claim-surfaces #{[:board :request/claim]}]
                [reservation/application-id reserve-input #'reservation/prepare-backbone! reservation/prepare!
                 reservation-surfaces #{[:reserved :slot/release]}]]]
         (let [full (prepare-var inputs)
               required (:required-sampled-affordances full)
               path (fixture/child-path dir (str (name app) ".js"))
               incomplete (fn [caps]
                            (reduce (fn [surfaces [surface _]]
                                      (assoc surfaces surface [:section "No control"]))
                                    (render caps) missing))
               options (assoc inputs :artifact-path path :render-surfaces incomplete)
               repaired (assoc options :render-surfaces render)]
           (fixture/record-artifact! (:backbone full) path)
           (is (seq required))
           (doseq [alter [(fn [p] (dissoc p :required-sampled-affordances))
                          #(assoc % :required-sampled-affordances #{})
                          #(assoc % :required-sampled-affordances (apply disj required missing))]]
             (let [candidate (alter full)
                   generic (authoring/require-authored-application! app candidate options)
                   error (with-redefs-fn {prepare-var (constantly candidate)}
                           #(fixture/error-data (fn [] (finish options))))]
               ;; The intermediate backbone is still valid for the generic
               ;; construction. Only the original source knows the floor.
               (is (application/application-assembly? generic))
               (is (= ::authoring/incomplete-sampled-affordances (:error/type error)))
               (is (= missing (:missing error)))
               (is (= required (:required error)))
               (is (application/application-assembly?
                    (:assembly (with-redefs-fn {prepare-var (constantly candidate)}
                                 #(finish repaired)))))))
           (is (application/application-assembly? (:assembly (finish repaired))))))
       (is (zero? @executions))))))

(deftest final-source-admission-retains-original-reader-semantics
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           execute (fn [& _] (swap! calls inc))
           common {:principal-fn (constantly fixture/trusted-principal)}
           c-input (merge common {:executor execute :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
           r-input (merge common {:executors {:slot/reserve execute :slot/release execute}
                                  :authorized? (constantly true) :query (fn [_ id] {:id id})
                                  :render (fn [{:keys [id]}] [:section {:id id}])})
           prepare authoring/prepare-backbone!]
       (doseq [[app inputs prepare-var finish fragment error-type render]
               [[requirements/application-id c-input #'claim/prepare-backbone! claim/prepare!
                 :request-list ::claim/invalid-boot claim-surfaces]
                [reservation/application-id r-input #'reservation/prepare-backbone! reservation/prepare!
                 :reservation-slot ::reservation/reader-requirement-mismatch reservation-surfaces]]]
         (let [supplied (atom nil)
               full (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! supplied opts) (prepare opts))]
                      (@prepare-var inputs))
               full-path (fixture/child-path dir (str (name app) "-original.js"))
               original-routes (:observed-routes (authoring/compare-route-inventory! app {} (:backbone full)))]
           (fixture/record-artifact! (:backbone full) full-path)
           (doseq [[requirement alter]
                   [[:reader-target #(assoc-in % [:fragments fragment :id-fn] (constantly "foreign-target"))]
                    [:reader-publications #(assoc-in % [:graph :foreign/change]
                                                     [{:scope fragment :id-key :id}])]]]
             (let [wrong (prepare (update @supplied :live-declaration
                                          (fn [declare-live] (comp alter declare-live))))
                   path (fixture/child-path dir (str (name app) "-" (name requirement) ".js"))
                   renders (atom 0)]
               (fixture/record-artifact! (:backbone wrong) path)
               (is (application/application-assembly?
                    (authoring/require-authored-application! app wrong {:artifact-path path})))
               (is (= :description-matched
                      (:status (authoring/compare-route-inventory! app original-routes (:backbone wrong)))))
               (let [error (with-redefs-fn {prepare-var (constantly wrong)}
                             #(fixture/error-data
                               (fn [] (finish (assoc inputs :artifact-path path
                                                         :render-surfaces (fn [caps] (swap! renders inc) (render caps)))))))]
                 (is (= error-type (:error/type error)))
                 (is (= requirement (:requirement error)))
                 (is (zero? @renders)))))
           (is (application/application-assembly?
                (:assembly (finish (assoc inputs :artifact-path full-path)))))))
       (is (zero? @calls))))))
