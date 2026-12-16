(ns gesso.assurance.example.claim-deployment
  "Construction inputs for the selected two-helper Claim deployment.
   No host acquisition, transaction submission or release decision."
  (:require [gesso.assurance.dependency :as dependency]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.proof.certificate :as certificate]
            [gesso.assurance.proof.induction :as proof]
            [gesso.assurance.proof.induction-dependency :as closure]
            [gesso.assurance.reference-mapped-decoder :as decoder]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.model.command :as command]
            [gesso.model.mapped-projection :as projection]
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

(defn- snapshot! [ctx source]
  (let [node (xtdb/connectable-from ctx)
        {:keys [basis]} (frontier/q-with-basis! node ["SELECT 1 AS ready"])
        opts {:snapshot-token (xtdb/basis-snapshot-token basis) :current-time (java.time.Instant/now)}
        read! #(xtdb/q-from node [%] opts)
        docs {:requests (read! "SELECT * FROM requests")
              :memberships (read! "SELECT * FROM memberships")
              :request_assignments (read! "SELECT * FROM request_assignments")}
        journal (read! "SELECT * FROM gesso_commands")]
    (when-not (every? #(and (= "r1" (:request-id %)) (contains? model/helpers (:helper %)))
                      (:request_assignments docs))
      (throw (ex-info "Invalid Claim assignment" {:reason :invalid-claim-assignment})))
    {:basis basis :document-rows docs :records (into {} (map (juxt :xt/id identity)) journal)
     :state (projection/project-state! (model/source "helper-1" :accept) (:target-map source)
                                       docs journal (:decode-outcome! source))}))

(def ^:private version {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at})
(def ^:private request-version (assoc version :compare-keys [:revision :updated-at :status]))
(def ^:private before (get-in (initializer) [0 2]))
(def ^:private after (assoc before :status :claimed :revision 1 :updated-at "t1"))

(defn- helper! [binding]
  (let [helper (identity/raw-value (:principal binding))]
    (when-not (and (contains? model/helpers helper) (= :request/claim (:operation binding))
                   (= {:request-id "r1"} (:arguments binding)))
      (throw (ex-info "Outside selected Claim model" {:reason :invalid-claim-binding})))
    helper))

(defn- assignment [helper]
  {:xt/id "primary-r1" :request-id "r1" :helper helper :revision 0 :created-at "t1"
   :updated-at "t1" :request/location-id "l1"})

(defn- outcome [binding branch]
  (:outcome (get (model/outcome-declarations) (model/alternative-id (helper! binding) branch))))

(defn- construct! [{:keys [admission mapped-source initializer]} invocation branch]
  (let [binding (select-keys invocation [:command-id :principal :operation :arguments])
        helper (helper! binding)
        member (first (filter #(= helper (:xt/id %)) (subvec (second initializer) 2)))]
    (admission :prepare! (model/alternative-id helper branch) binding
               (snapshot! (:ctx invocation) mapped-source) {})
    (assoc (case branch
             :accept
             {:spec {:purpose :gesso.live/refresh} :now "t1"
              :model-plan
              {:guards [(command/guard :memberships member (assoc version :compare-keys [:revision :updated-at :active]))]
               :commands [(command/update-command :requests :claim before after request-version)
                          (command/create :request_assignments (assignment helper) version)]}}
             :refuse
             {:spec nil :now "t2"
              :model-plan {:guards [(command/guard :requests after request-version)]}})
           :outcome (outcome binding branch))))

(defn- contract [branch]
  (let [accept? (= :accept branch)
        guards (if accept? #{:memberships} #{:requests})
        writes (if accept? #{:requests :request_assignments :gesso_commands} #{:gesso_commands})
        targets (if accept? #{[:requests "r1"] [:request_assignments "primary-r1"]} #{})
        operations (if accept? #{[:requests "r1" :claim] [:request_assignments "primary-r1" :create]} #{})
        checks (fn [table row fields] (set (map (fn [k] [table (:xt/id row) k (get row k)]) fields)))
        updates (if accept? (checks :requests before (:compare-keys request-version)) #{})]
    {:construction-contract {:required-guard-tables guards :allowed-guard-tables guards
                             :required-write-tables writes :allowed-write-tables writes}
     :target-contract!
     (fn [_ b]
       (let [g (if accept? #{[:memberships (helper! b)]} #{[:requests "r1"]})]
         {:required-guard-targets g :allowed-guard-targets g
          :required-write-targets targets :allowed-write-targets targets}))
     :predicate-contract!
     (fn [_ b]
       (let [h (helper! b)
             g (if accept? #{[:memberships h :active true] [:memberships h :revision 0] [:memberships h :updated-at "t0"]}
                   (checks :requests after (:compare-keys request-version)))]
         {:required-guard-checks g :allowed-guard-checks g
          :required-update-checks updates :allowed-update-checks updates}))
     :command-operation-contract!
     (fn [_ _] {:required-command-operations operations :allowed-command-operations operations})
     :post-state-contract!
     (fn [_ b]
       (let [a (assignment (helper! b))
             values (if accept? (into (checks :requests after (keys after))
                                      (checks :request_assignments a (keys a))) #{})]
         {:required-post-state-values values :allowed-post-state-values values}))
     :outcome-contract! (fn [_ b] {:expected-outcome (outcome b branch)})}))

(defn executor-inputs!
  "Build the selected startup inputs together. The launcher supplies trusted
   submission mode and current disclosure authorization callbacks."
  [{:keys [submission-mode! may-disclose?] :as policy}]
  (when-not (and (= #{:submission-mode! :may-disclose?} (set (keys policy)))
                 (fn? submission-mode!) (fn? may-disclose?))
    (throw (ex-info "Expected Claim execution policies" {:reason :invalid-claim-policy})))
  (let [mapped (mapped-inputs!)
        config (assoc (contract :accept)
                      :operation :request/claim :mapped-admission (:admission mapped)
                      :single-command-per-principal? true
                      :submission-mode! submission-mode! :may-disclose? may-disclose?
                      :project! (boot/build-settlement-projector!)
                      :construct! #(construct! mapped % :accept)
                      :construct-after-abort! #(construct! mapped % :refuse)
                      :abort-contract (contract :refuse))]
    (assoc mapped :executor (publication/build-executor config))))
