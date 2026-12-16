(ns gesso.assurance.example.claim-deployment
  "Construction inputs for the selected two-helper Claim deployment.
   No host acquisition, transaction submission or release decision."
  (:require [gesso.assurance.dependency :as dependency]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.proof.certificate :as certificate]
            [gesso.assurance.proof.induction :as proof]
            [gesso.assurance.proof.induction-dependency :as closure]
            [gesso.assurance.reference-mapped-decoder :as decoder]
            [gesso.choreo.identity :as identity]
            [gesso.model.inductive-plan :as induction]))

(defn- bound-source! [catalog]
  (let [graph (closure/build-induction-dependency-graph! catalog)
        checked (proof/check-induction! catalog)
        dependencies (closure/check-induction-dependencies! catalog graph)
        handle (certificate/admit-certificate!
                {:proof-kind :conditional-induction :proof-source catalog
                 :graph-handle (dependency/check-graph! graph) :current-graph graph
                 :expected-open-premises #{::proof/matching-declared-abstract-machine}
                 :expected-open-obligations
                 (into #{:production-transition-correspondence :current-runtime-authorization
                         :atomic-transaction-enforcement :checker-meta-soundness}
                       (disj (:open-meta-obligations checked) :certificate-admission))})]
    {:catalog catalog :current-graph graph
     :certificate-handle handle :dependency-handle dependencies}))

(defn- footprint! [decode! ops]
  ;; The mapped issuer checks the ASSERT/put-docs envelope before calling
  ;; this classifier. Its framed publication path checks the actual puts,
  ;; outbox intents and residual assertions against the captured prestate.
  (let [puts (drop-while #(string? (first %)) ops)
        rows (reduce (fn [m [_ table & docs]] (update m table into docs)) {} puts)
        [record] (:gesso_commands rows)
        disposition (decode! record)
        helper (identity/raw-value (get-in record [:gesso.command/binding :principal]))
        branch (case disposition :accepted :accept :rejected :refuse)
        expected (cond-> {:gesso_commands 1}
                   (= branch :accept) (assoc :requests 1 :request_assignments 1 :gesso_live_outbox 2))]
    (when-not (= expected (update-vals rows count))
      (throw (ex-info "Unexpected Claim write footprint" {:reason :claim-write-footprint-mismatch})))
    {:alternative (model/alternative-id helper branch) :command-id (:xt/id record)}))

(defn- initializer []
  (let [member (fn [id] {:xt/id id :active true :revision 0 :created-at "t0" :updated-at "t0"})]
    [[:put-docs :requests {:xt/id "r1" :status :open :revision 0 :request/location-id "l1"
                           :created-at "t0" :updated-at "t0"}]
     [:put-docs :memberships (member "helper-1") (member "helper-2")]]))

(defn mapped-inputs!
  "Build one live admission and the source and initializer to retain with
   it. Use this same admission in the executor and startup options. The
   conditional proof's open obligations remain with the deployment."
  []
  (let [{:keys [catalog target-map outcome-declarations publication-derivations]} (model/model-source)
        source {:inductive-source (bound-source! catalog) :target-map target-map
                :document-effects model/document-effects
                :publication-derivations publication-derivations
                :residual-assertion-derivations (model/residual-assertion-derivations)
                :auxiliary-tables #{:gesso_live_outbox}}
        decode! (decoder/build-closed! source outcome-declarations)
        mapped (assoc source :decode-outcome! decode! :transaction-footprint! #(footprint! decode! %))
        admission (induction/build-inductive-mapped-admission! mapped)
        seed (initializer)]
    (induction/check-mapped-initialization! admission seed)
    {:mapped-source mapped :admission admission :initializer seed}))
