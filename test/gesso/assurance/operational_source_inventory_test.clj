(ns gesso.assurance.operational-source-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-source-inventory :as inventory]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.operation-acquisition-preflight :as joined]
            [gesso.live.core :as live]
            [gesso.choreo.identity :as identity]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.optimistic.server :as server]
            [gesso.live.outbox.http-operation :as transport]))

(def claim-id :example/two-helper-claim)
(def reservation-id :example/reservation)

(deftest original-source-and-independent-omissions
  (let [{:keys [entries fingerprint]} (inventory/describe!)
        claim-ops (set (for [helper ["helper-1" "helper-2"]
                             branch ["accept" "refuse" "replay-accepted" "replay-rejected"]]
                         (keyword (str "fixture.claim." helper) branch)))
        old-keys (into #{[claim-id :catalog :fixture/claim-epoch]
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
        expected (into old-keys
                       (concat [[claim-id :application-source claim-id]
                                [reservation-id :application-source reservation-id]
                                [claim-id :roles :request/claim]
                                [claim-id :access :request/claim]
                                [claim-id :reader :request-list]
                                [claim-id :browser-control :request/claim]
                                [reservation-id :surface reservation-id]
                                [claim-id :sampled-affordances claim-id]
                                [reservation-id :sampled-affordances reservation-id]
                                [reservation-id :publication-selection reservation-id]
                                [reservation-id :publication-descriptor reservation-id]]
                               (for [field [:request/status :request/revision :assignment/helper
                                            :membership/one :membership/two :journal/one :journal/two]]
                                 [claim-id :mapped-target field])
                               (for [helper ["helper-1" "helper-2"] branch ["accept" "refuse"]]
                                 [claim-id :outcome (keyword (str "fixture.claim." helper) branch)])
                               (map #(vector claim-id :publication %) claim-ops)))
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

(deftest source-inventory-retains-selected-mapped-and-authoring-duties
  (let [model (model/model-source)
        claim-report (requirements/describe! model)
        reserve (reservation/describe!)
        {:keys [entries fingerprint]} (inventory/describe!)
        accept :fixture.claim.helper-1/accept
        replay :fixture.claim.helper-1/replay-accepted
        target [claim-id :mapped-target :membership/one]
        outcome [claim-id :outcome accept]
        publication [claim-id :publication accept]
        absent-publication [claim-id :publication replay]
        reader [claim-id :reader :request-list]
        surface [reservation-id :surface reservation-id]
        selection [reservation-id :publication-selection reservation-id]
        descriptor [reservation-id :publication-descriptor reservation-id]
        older (into {} (filter (fn [[[_ kind _] _]]
                                 (#{:catalog :initial-rule :invariant :abstract-operation
                                    :command-route :fragment-route :stream-route} kind))) entries)]
    (is (= (:source-fingerprint claim-report) (get entries [claim-id :application-source claim-id])))
    (is (= (:source-fingerprint reserve) (get entries [reservation-id :application-source reservation-id])))
    (is (= (get-in model [:target-map :membership/one]) (get entries target)))
    (is (= (get-in model [:outcome-declarations accept]) (get entries outcome)))
    (is (= (get-in model [:publication-derivations accept]) (get entries publication)))
    (is (contains? entries absent-publication))
    (is (nil? (get entries absent-publication)))
    (is (= (get-in claim-report [:requirements :claim/reader]) (get entries reader)))
    (is (= (:surface reserve) (get entries surface)))
    (is (= (reservation/publication-selection) (get entries selection)))
    (is (= (reservation/publication-descriptor) (get entries descriptor)))
    (let [report (inventory/compare-source! older)]
      (is (= :incomplete-or-mismatched (:status report)))
      (is (= 30 (count (:missing report))))
      (is (= fingerprint (:fingerprint report))))
    (doseq [key [target outcome publication absent-publication reader surface selection descriptor]]
      (let [report (inventory/compare-source! (dissoc entries key))]
        (is (= :incomplete-or-mismatched (:status report)))
        (is (= #{key} (:missing report)))))
    (doseq [[key value] [[target [:document :memberships "helper-2" :active]]
                         [outcome {:outcome :request/claimed}]
                         [publication nil]
                         [absent-publication (get entries publication)]
                         [reader {}] [surface {}] [selection {}] [descriptor "foreign"]]]
      (let [report (inventory/compare-source! (assoc entries key value))]
        (is (= :incomplete-or-mismatched (:status report)))
        (is (= #{key} (:mismatched report)))
        (is (= :none (:authority report)))))
    (is (= :description-matched (:status (inventory/compare-source! entries))))))

(deftest selected-requirements-retain-original-owners-and-open-source-duties
  (let [{:keys [entries source-owners unresolved-source-duties fingerprint]} (inventory/describe!)]
    (is (= (set (keys entries)) (set (keys source-owners))))
    (is (= 56 (count source-owners)))
    (is (= "gesso.assurance.example.claim-model/catalog"
           (get source-owners [claim-id :initial-rule :fixture/claim-epoch])))
    (is (= "gesso.assurance.example.claim-requirements/surface-declaration"
           (get source-owners [claim-id :reader :request-list])))
    (is (= "gesso.assurance.example.single-node-proving/reservation-catalog"
           (get source-owners [reservation-id :abstract-operation :slot/release])))
    (is (= "gesso.assurance.example.reservation-assembly/describe!"
           (get source-owners [reservation-id :command-route :slot/release])))
    (is (= #{:supported-public-constructors :role-knowledge :rendered-surfaces
             :claim-deployment :claim-writers :reservation-deployment
             :reservation-writers :reservation-initializer}
           (set (keys unresolved-source-duties))))
    (doseq [source (distinct (concat (vals source-owners) (map :source (vals unresolved-source-duties))))]
      (is (var? (requiring-resolve (symbol source))) source))
    (is (every? keyword? (map :missing (vals unresolved-source-duties))))
    (let [reduced (inventory/compare-source! (dissoc entries [reservation-id :command-route :slot/release]))]
      (is (= source-owners (:source-owners reduced)))
      (is (= unresolved-source-duties (:unresolved-source-duties reduced)))
      (is (= fingerprint (:fingerprint reduced)))
      (is (= :incomplete-or-mismatched (:status reduced))))))

(deftest original-sample-floor-is-bound-to-source-inventory
  (let [{:keys [entries source-owners]} (inventory/describe!)
        c [claim-id :sampled-affordances claim-id]
        r [reservation-id :sampled-affordances reservation-id]
        claim-floor #{[:board :request/claim]}
        reservation-floor #{[:available :slot/reserve] [:reserved :slot/release]}]
    (is (= claim-floor (get entries c)
           (:required-sampled-affordances (requirements/describe! (model/model-source)))))
    (is (= reservation-floor (get entries r)
           (:required-sampled-affordances (reservation/describe!))))
    (is (= "gesso.assurance.example.claim-requirements/describe!" (get source-owners c)))
    (is (= "gesso.assurance.example.reservation-assembly/describe!" (get source-owners r)))
    (doseq [id [c r]]
      (let [absent (inventory/compare-source! (dissoc entries id))
            reduced (inventory/compare-source! (assoc entries id #{}))]
        (is (= #{id} (:missing absent)))
        (is (= #{id} (:mismatched reduced)))
        (is (= :incomplete-or-mismatched (:status absent) (:status reduced)))
        (is (= :none (:authority absent) (:authority reduced)))))))

(deftest selected-reader-inventory-excludes-undeclared-public-fragments
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           prepare authoring/prepare-backbone!]
       (doseq [{:keys [app prepare-var finish input error-type]}
               [{:app claim-id :prepare-var #'claim/prepare-backbone!
                 :finish claim/prepare!
                 :input {:executor (fn [_] (swap! calls inc))
                         :principal-fn (constantly fixture/trusted-principal)
                         :may-read? (constantly false) :may-claim? (constantly false)
                         :csrf-for (constantly "token")}
                 :error-type ::claim/invalid-boot}
                {:app reservation-id :prepare-var #'reservation/prepare-backbone!
                 :finish reservation/prepare!
                 :input (reservation-inputs #{:slot/reserve :slot/release} calls)
                 :error-type ::reservation/reader-requirement-mismatch}]]
         (let [supplied (atom nil)
               original (with-redefs [authoring/prepare-backbone!
                                      (fn [opts] (reset! supplied opts) (prepare opts))]
                          (prepare-var input))
               artifact (fixture/child-path dir (str (name app) ".js"))
               options (assoc input :artifact-path artifact)
               add-scope #(assoc-in % [:scopes :extra-reader]
                                    {:topic :fixture/extra-reader :id-key :id :public? true})
               add-fragment #(assoc-in (add-scope %) [:fragments :extra-reader]
                                       {:scope :extra-reader :query (fn [_ id] {:id id})
                                        :render (fn [_] [:section "extra public projection"])})]
           (fixture/record-artifact! (:backbone original) artifact)
           (doseq [[alter public-fragment?] [[add-scope false] [add-fragment true]]]
             (let [mutate #(update % :live-declaration (fn [declare] (comp alter declare)))
                   generic (prepare (mutate @supplied))
                   candidate (merge original generic)
                   samples (atom 0)]
               ;; Valid generic initial-only reader, outside the graph-derived
               ;; route coverage, rather than a malformed product.
               (is (joined/operation-acquisition-assembly? (:backbone generic)))
               (is (= :description-matched
                      (:status (inventory/compare-prepared-routes! app (:backbone generic)))))
               (is (application/application-assembly?
                    (authoring/require-authored-application! app generic options)))
               (when public-fragment?
                 (let [response (live/render-fragment-response (:compiled generic) {} :extra-reader "s1")]
                   (is (= 200 (:status response)))
                   (is (.contains (:body response) "extra public projection"))))
               (doseq [error [(with-redefs [authoring/prepare-backbone! (comp prepare mutate)]
                                (fixture/error-data #(prepare-var input)))
                              (with-redefs-fn {prepare-var (constantly candidate)}
                                #(fixture/error-data
                                  (fn [] (finish (assoc options :render-surfaces
                                                       (fn [_] (swap! samples inc) {}))))))]]
                 (is (= error-type (:error/type error)))
                 (is (= :reader-inventory (:requirement error))))
               (is (zero? @samples))
               (when (= app reservation-id)
                 (is (= :reader-inventory
                        (:requirement (fixture/error-data
                                       #(reservation/require-reader-requirements!
                                         (get-in generic [:backbone :acquisition-assembly])))))))))
           (is (application/application-assembly? (:assembly (finish options))))))
       (is (zero? @calls))))))

(deftest selected-command-retains-original-settlement-policy
  (fixture/with-temp-dir
   (fn [dir]
     (let [prepare authoring/prepare-backbone!]
       (doseq [[app prepare-var finish op error-type]
               [[claim-id #'claim/prepare-backbone! claim/prepare! :request/claim ::claim/invalid-boot]
                [reservation-id #'reservation/prepare-backbone! reservation/prepare! :slot/reserve
                 ::reservation/deployment-callback-mismatch]]]
         (let [calls (atom 0)
               samples (atom 0)
               execute (fn [_] (swap! calls inc) {:resolution :rejected :reason :not-authorized})
               input (if (= app claim-id)
                       {:executor execute :principal-fn (constantly fixture/trusted-principal)
                        :may-read? (constantly false) :may-claim? (constantly false)
                        :csrf-for (constantly "token")}
                       (assoc (reservation-inputs #{:slot/reserve :slot/release} calls)
                              :executors {:slot/reserve execute :slot/release execute}))
               supplied (atom nil)
               original (with-redefs [authoring/prepare-backbone!
                                      (fn [opts] (reset! supplied opts) (prepare opts))]
                          (prepare-var input))
               mutate #(assoc-in % [:operation-options op :settlement-contract] {:confirmed {}})
               generic (prepare (mutate @supplied))
               candidate (merge original generic)
               artifact (fixture/child-path dir (str (name app) "-settlement.js"))
               options (assoc input :artifact-path artifact)
               command (protocol/command {:command-id (identity/command-id "settlement-policy")
                                          :execution-id (identity/execution-id "settlement-execution")
                                          :operation op :arguments {}
                                          :observed-basis {:tx-id 1 :system-time "2026-12-05T00:00:00Z"}})]
           (fixture/record-artifact! (:backbone original) artifact)
           (is (joined/operation-acquisition-assembly? (:backbone generic)))
           (is (application/application-assembly?
                (authoring/require-authored-application! app generic options)))
           (doseq [error [(with-redefs [authoring/prepare-backbone! (comp prepare mutate)]
                            (fixture/error-data #(prepare-var input)))
                          (with-redefs-fn {prepare-var (constantly candidate)}
                            #(fixture/error-data
                              (fn [] (finish (assoc options :render-surfaces
                                                   (fn [_] (swap! samples inc) {}))))))]]
             (is (= error-type (:error/type error)))
             (is (= :settlement-contract (:requirement error))))
           (is (zero? @samples))
           (is (application/application-assembly? (:assembly (finish options))))
           (is (zero? @calls))
           ;; Actual server execution: the added policy rejects an original
           ;; legal result only after the trusted executor has run.
           (is (= :rejected (get-in (server/run-command (:prepared-server original) {} command)
                                    [:settlement :resolution])))
           (is (= 1 @calls))
           (is (= :settlement-resolution-not-allowed
                  (:error/kind (fixture/error-data
                                #(server/run-command (:prepared-server generic) {} command)))))
           (is (= 2 @calls))))))))

(deftest selected-command-retains-original-http-status-policy
  (fixture/with-temp-dir
   (fn [dir]
     (let [prepare authoring/prepare-backbone!]
       (doseq [[app prepare-var finish operations error-type]
               [[claim-id #'claim/prepare-backbone! claim/prepare! #{:request/claim} ::claim/invalid-boot]
                [reservation-id #'reservation/prepare-backbone! reservation/prepare! #{:slot/reserve :slot/release}
                 ::reservation/deployment-callback-mismatch]]]
         (let [calls (atom 0)
               samples (atom 0)
               input (if (= app claim-id)
                       {:executor (fn [_] (swap! calls inc))
                        :principal-fn (constantly fixture/trusted-principal)
                        :may-read? (constantly false) :may-claim? (constantly false)
                        :csrf-for (constantly "token")}
                       (reservation-inputs operations calls))
               supplied (atom nil)
               original (with-redefs [authoring/prepare-backbone!
                                      (fn [opts] (reset! supplied opts) (prepare opts))]
                          (prepare-var input))
               artifact (fixture/child-path dir (str (name app) "-http-status.js"))
               options (assoc input :artifact-path artifact)
               wrap #(transport/wrap-handler % (constantly {:status 404})
                                             {:authorize-request? (constantly false)})]
           (fixture/record-artifact! (:backbone original) artifact)
           (doseq [op operations status [200 204]]
             (let [mutate #(assoc-in % [:operation-options op :response-status-contract] {:status status})
                   generic (prepare (mutate @supplied))
                   candidate (merge original generic)
                   assembled (authoring/require-authored-application! app generic options)]
               ;; Generic operation declarations remain supported; the
               ;; selected HTMX transport only realizes a 200 success.
               (is (application/application-assembly? assembled))
               (if (= 200 status)
                 (is (fn? (wrap assembled)))
                 (is (= :unsupported-command-route
                        (:reason (fixture/error-data #(wrap assembled))))))
               (doseq [error [(with-redefs [authoring/prepare-backbone! (comp prepare mutate)]
                                (fixture/error-data #(prepare-var input)))
                              (with-redefs-fn {prepare-var (constantly candidate)}
                                #(fixture/error-data
                                  (fn [] (finish (assoc options :render-surfaces
                                                       (fn [_] (swap! samples inc) {}))))))]]
                 (is (= error-type (:error/type error)))
                 (is (= :response-status-contract (:requirement error))))))
           (is (zero? @samples))
           (is (fn? (wrap (:assembly (finish options)))))
           (is (zero? @calls))))))))
