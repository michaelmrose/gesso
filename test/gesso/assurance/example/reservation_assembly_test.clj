(ns gesso.assurance.example.reservation-assembly-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.claim-requirements :as claim-requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.http :as http]
            [gesso.live.core :as live]
            [gesso.live.application-preflight :as application]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.operation-acquisition-preflight :as joined]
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

(deftest original-deployment-callbacks-must-survive-preparation
  (let [calls (atom [])
        input (inputs calls)
        prepare authoring/prepare-backbone!
        foreign (fn [& _] (swap! calls conj :foreign) true)
        cases [[#(assoc % :principal-fn foreign) :principal]
               [#(assoc-in % [:operation-options :slot/reserve :execute!] foreign) :executor]
               [#(assoc-in % [:operation-options :slot/release :execute!] foreign) :executor]
               [#(update % :live-declaration (fn [f] (fn [caps] (assoc-in (f caps) [:scopes :reservation-slot :authorized?] foreign)))) :reader-authorization]
               [#(update % :live-declaration (fn [f] (fn [caps] (assoc-in (f caps) [:scopes :reservation-slot :public?] true)))) :reader-authorization]
               [#(update % :live-declaration (fn [f] (fn [caps] (assoc-in (f caps) [:fragments :reservation-slot :query] foreign)))) :reader-query]
               [#(update % :live-declaration (fn [f] (fn [caps] (assoc-in (f caps) [:fragments :reservation-slot :render] foreign)))) :reader-render]]]
    (doseq [[mutate requirement] cases]
      (let [candidate (atom nil)
            error (with-redefs [authoring/prepare-backbone!
                                (fn [opts] (let [prepared (prepare (mutate opts))]
                                             (reset! candidate prepared)
                                             prepared))]
                    (fixture/error-data #(reservation/prepare-backbone! input)))]
        (is (joined/operation-acquisition-assembly? (:backbone @candidate)) requirement)
        (is (= ::reservation/deployment-callback-mismatch (:error/type error)) requirement)
        (is (= requirement (:requirement error)))))
    (doseq [[mutate requirement] [[#(assoc % :prepared-server nil) :server-product]
                                 [#(assoc % :compiled nil) :reader-product]]]
      (let [error (with-redefs [authoring/prepare-backbone! (comp mutate prepare)]
                    (fixture/error-data #(reservation/prepare-backbone! input)))]
        (is (= ::reservation/deployment-callback-mismatch (:error/type error)))
        (is (= requirement (:requirement error)))))
    (let [{:keys [backbone]} (reservation/prepare-backbone! input)
          server (get-in backbone [:execution-assembly :server])
          compiled (get-in backbone [:acquisition-assembly :live-app])]
      (is (identical? (:principal-fn input) (:principal-fn server)))
      (doseq [[op execute] (:executors input)]
        (is (identical? execute (get-in server [:operations op :execute!]))))
      (is (identical? (:authorized? input) (get-in compiled [:scopes :reservation-slot :authorized?])))
      (is (identical? (:query input) (get-in compiled [:fragments :reservation-slot :query])))
      (is (identical? (:render input) (get-in compiled [:fragments :reservation-slot :render]))))
    (is (empty? @calls))))

(deftest original-reader-publication-and-routes-must-survive-preparation
  (let [calls (atom []) input (inputs calls)
        prepare authoring/prepare-backbone!
        live-change (fn [f] #(update % :live-declaration (fn [declare] (comp f declare))))
        cases [[#(assoc % :fragment-route "/foreign/fragment") :fragment-route]
               [#(assoc % :stream-route "/foreign/events") :stream-route]
               [(live-change #(assoc-in % [:scopes :reservation-slot :topic] :foreign/topic)) :reader-scope]
               [(live-change #(assoc-in % [:scopes :reservation-slot :id-key] :foreign/id)) :reader-scope]
               [(live-change #(assoc-in % [:scopes :reservation-slot :label] "Foreign")) :reader-scope]
               [(live-change #(assoc-in % [:graph :gesso-proving-reservation 0 :id-key] :foreign/id)) :reader-publications]
               [(live-change #(assoc-in % [:graph :gesso-proving-reservation 0 :when] (constantly false))) :reader-publications]
               [(live-change #(assoc-in % [:fragments :reservation-slot :id-fn] (constantly "foreign"))) :reader-target]
               [(live-change #(assoc-in % [:fragments :reservation-slot :swap] :innerHTML)) :reader-target]]]
    (doseq [[mutate requirement] cases]
      (let [candidate (atom nil)
            error (with-redefs [authoring/prepare-backbone!
                                (fn [opts] (let [prepared (prepare (mutate opts))]
                                             (reset! candidate prepared)
                                             prepared))]
                    (fixture/error-data #(reservation/prepare-backbone! input)))]
        (is (joined/operation-acquisition-assembly? (:backbone @candidate)) requirement)
        (is (= ::reservation/reader-requirement-mismatch (:error/type error)) requirement)
        (is (= requirement (:requirement error)))))
    (let [{:keys [backbone compiled]} (reservation/prepare-backbone! input)
          reads (:acquisition-assembly backbone)
          realization (get-in reads [:realizations :reservation-slot])]
      (is (= (acquisition/fragment-route {:fragment :reservation-slot :path (:fragment-route reservation/surface)})
             (:fragment-route realization)))
      (is (= (acquisition/stream-route {:fragment :reservation-slot :path (:stream-route reservation/surface)})
             (:stream-route realization)))
      (is (= {:gesso-proving-reservation [{:scope :reservation-slot :id-key :id}]} (:graph compiled)))
      (is (identical? reservation/target-id (get-in compiled [:fragments :reservation-slot :id-fn]))))
    (is (empty? @calls))))

(deftest final-preparation-retains-original-deployment-callbacks
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom []) renders (atom 0)
           input (inputs calls)
           original-prepare authoring/prepare-backbone!
           supplied (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                   (fn [opts] (reset! supplied opts) (original-prepare opts))]
                      (reservation/prepare-backbone! input))
           artifact (fixture/child-path dir "reservation.js")
           foreign (fn [& _] (swap! calls conj :foreign) true)
           live-change (fn [f] #(update % :live-declaration (fn [declare] (comp f declare))))
           cases [[#(assoc % :principal-fn foreign) :principal]
                  [#(assoc-in % [:operation-options :slot/reserve :execute!] foreign) :executor]
                  [#(assoc-in % [:operation-options :slot/release :execute!] foreign) :executor]
                  [(live-change #(assoc-in % [:scopes :reservation-slot :authorized?] foreign)) :reader-authorization]
                  [(live-change #(assoc-in % [:scopes :reservation-slot :public?] true)) :reader-authorization]
                  [(live-change #(assoc-in % [:fragments :reservation-slot :query] foreign)) :reader-query]
                  [(live-change #(assoc-in % [:fragments :reservation-slot :render] foreign)) :reader-render]]
           options (assoc input :artifact-path artifact)]
       (fixture/record-artifact! (:backbone original) artifact)
       (doseq [[alter requirement] cases]
         (let [candidate (original-prepare (alter @supplied))]
           (is (joined/operation-acquisition-assembly? (:backbone candidate)) requirement)
           (is (application/application-assembly?
                (authoring/require-authored-application! reservation/application-id candidate options)) requirement)
           (let [error (with-redefs [reservation/prepare-backbone! (constantly candidate)]
                         (fixture/error-data #(reservation/prepare! options)))]
             (is (= ::reservation/deployment-callback-mismatch (:error/type error)) requirement)
             (is (= requirement (:requirement error))))
           ;; Reject before calling the application's render-surfaces function.
           (let [error (with-redefs [reservation/prepare-backbone! (constantly candidate)]
                         (fixture/error-data #(reservation/prepare!
                                               (assoc options :render-surfaces
                                                      (fn [_] (swap! renders inc) {})))))]
             (is (= ::reservation/deployment-callback-mismatch (:error/type error)) requirement)
             (is (= requirement (:requirement error))))))
       (doseq [alter [(fn [opts] (dissoc opts :executors))
                      #(update % :executors dissoc :slot/release)]]
         (let [error (with-redefs [reservation/prepare-backbone! (constantly original)]
                       (fixture/error-data #(reservation/prepare! (alter options))))]
           (is (= ::reservation/deployment-callback-mismatch (:error/type error)))
           (is (= :executor (:requirement error)))))
       (is (zero? @renders))
       (is (application/application-assembly? (:assembly (reservation/prepare! options))))
       (is (empty? @calls))))))

(deftest selected-reader-requires-original-response-serializer
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           input (assoc (inputs calls) :authorized? (constantly true))
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! supplied opts) (prepare opts))]
                      (reservation/prepare-backbone! input))
           path (fixture/child-path dir "reservation.js")
           options (assoc input :artifact-path path)
           foreign (fn [_] (swap! calls conj :foreign-response)
                     {:status 200 :body "foreign"})
           render! (fn [candidate]
                     (live/render-fragment-response (:compiled candidate) {} :reservation-slot "s1"))
           seen (atom [])]
       (fixture/record-artifact! (:backbone original) path)
       (is (= 200 (:status (http/with-html-response-preflight
                            (fn [node] (swap! seen conj node) true)
                            #(render! original)))))
       (is (= [[:section {:id "reservation-slot-s1"}]] @seen))
       (doseq [[label alter] [[:foreign #(assoc % :response foreign)]
                             [:missing #(dissoc % :response)]]]
         (let [mutate #(update % :live-declaration (fn [declare] (comp alter declare)))
               candidate (prepare (mutate @supplied))
               reads (get-in candidate [:backbone :acquisition-assembly])
               renders (atom 0)]
           (is (joined/operation-acquisition-assembly? (:backbone candidate)) label)
           (is (application/application-assembly?
                (authoring/require-authored-application! reservation/application-id candidate options)) label)
           ;; A generic renderer is allowed, but the selected declaration
           ;; must not silently replace or omit its canonical HTML boundary.
           (if (= :foreign label)
             (is (= "foreign" (:body (http/with-html-response-preflight
                                      (constantly false) #(render! candidate)))))
             (is (= :gesso.live.model/missing-response-renderer
                    (:error/type (fixture/error-data #(render! candidate))))))
           (doseq [error [(with-redefs [authoring/prepare-backbone! (comp prepare mutate)]
                            (fixture/error-data #(reservation/prepare-backbone! input)))
                          (with-redefs [reservation/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(reservation/prepare!
                                                  (assoc options :render-surfaces
                                                         (fn [_] (swap! renders inc) {})))))
                          (fixture/error-data #(reservation/require-reader-requirements! reads))]]
             (is (= ::reservation/reader-requirement-mismatch (:error/type error)) label)
             (is (= :reader-response (:requirement error)) label))
           (is (zero? @renders))))
       (is (application/application-assembly? (:assembly (reservation/prepare! options))))
       (is (= [:foreign-response] @calls))))))
