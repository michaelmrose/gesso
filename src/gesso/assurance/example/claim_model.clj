(ns gesso.assurance.example.claim-model
  "Business declarations for the selected two-helper Claim application.
   One request, one initial epoch, one logical command per helper. The
   catalog is a closed abstract subject, not a claim of physical writer closure.
   Run the model with clojure -M -m gesso.assurance.example.claim-model."
  (:require [clojure.set :as set]
            [gesso.assurance.proof.induction :as induction]))

(def helpers {"helper-1" [:journal/one :membership/one]
              "helper-2" [:journal/two :membership/two]})

(def state-types
  {:request/status {:type :keyword}
   :request/revision {:type :integer}
   :assignment/helper {:type :string :nullable? true}
   :journal/one {:type :keyword :nullable? true}
   :journal/two {:type :keyword :nullable? true}
   :membership/one {:type :boolean}
   :membership/two {:type :boolean}})

(def target-map
  {:request/status [:document :requests "r1" :status]
   :request/revision [:document :requests "r1" :revision]
   :assignment/helper [:nullable-document :request_assignments "primary-r1" :helper]
   :membership/one [:document :memberships "helper-1" :active]
   :membership/two [:document :memberships "helper-2" :active]
   :journal/one [:journal-slot "helper-1" :request/claim]
   :journal/two [:journal-slot "helper-2" :request/claim]})

(defn alternative-id [helper alternative]
  (keyword (str "fixture.claim." helper) (name alternative)))

(defn source [helper alternative]
  (let [[slot membership] (or (helpers helper) (throw (ex-info "Unknown helper" {})))
        accept? (= :accept alternative)
        _ (when-not (#{:accept :refuse :replay-accepted :replay-rejected} alternative) (throw (ex-info "Unknown alternative" {})))
        conditions (case alternative
                     :accept
                     {:request/status :open :request/revision 0 :assignment/helper nil
                      slot nil membership true}
                     :refuse {:request/status :claimed :request/revision 1 slot nil}
                     :replay-accepted {slot :accepted}
                     :replay-rejected {slot :rejected})
        replacements (cond
                       accept?
                       {:request/status [:literal :claimed] :request/revision [:literal 1]
                        :assignment/helper [:literal helper] slot [:literal :accepted]}
                       (= :refuse alternative) {slot [:literal :rejected]}
                       :else {})
        reads (set (keys conditions))
        checks (mapv (fn [[k v]] [:= [:read k] [:literal v]]) (sort-by key conditions))
        writes (set (keys replacements))]
    {:subject {:kind :operation :id (alternative-id helper alternative)
               :interface {:operation (alternative-id helper alternative)}}
     :state-types state-types :input-types {}
     :guard {:readers reads
             :expression (if (= 1 (count checks)) (first checks) (into [:and] checks))}
     :reads reads :writes writes :replacements replacements
     :frame (set/difference (set (keys state-types)) writes)}))

(defn outcome-declarations []
  (into {} (for [helper (keys helpers) branch [:accept :refuse]]
             [(alternative-id helper branch)
              {:arguments {:request-id "r1"}
               :outcome (if (= :accept branch)
                          {:outcome :request/claimed :helper helper}
                          {:outcome :request/not-claimable :reason :already-claimed})}])))

(defn- eq [field value] [:= [:read field] [:literal value]])
(defn- conjunction [fields]
  (into [:and] (map (fn [[field value]] (eq field value))) fields))

(def open-state
  {:request/status :open :request/revision 0 :assignment/helper nil
   :journal/one nil :journal/two nil})

(defn- winner-case [helper own other]
  [:and (conjunction {:request/status :claimed :request/revision 1
                      :assignment/helper helper own :accepted})
   [:or (eq other nil) (eq other :rejected)]])

(def ^:private ownership
  {:readers (set (keys open-state))
   :expression [:or (conjunction open-state)
                (winner-case "helper-1" :journal/one :journal/two)
                (winner-case "helper-2" :journal/two :journal/one)]})

(def revision
  {:readers #{:request/revision}
   :expression [:>= [:read :request/revision] [:literal 0]]})

(def alternatives [:accept :refuse :replay-accepted :replay-rejected])

(defn catalog []
  (let [operations (vec (for [helper (sort (keys helpers)) alternative alternatives]
                          {:id (alternative-id helper alternative)
                           :construction (source helper alternative)}))]
    {:id :fixture/claim-epoch
     :declared-operation-ids (set (map :id operations))
     :initial-condition {:readers (set (keys open-state))
                         :expression [:and (conjunction open-state) (:expression revision)]}
     :invariants {:claim/ownership-and-journal ownership :claim/nonnegative-revision revision}
     :operations operations}))

(def document-effects
  (into {} (for [helper (keys helpers) alternative alternatives]
             [(alternative-id helper alternative)
              (if (= :accept alternative)
                {[:document :requests "r1"] {:updated-at "t1"}
                 [:document :request_assignments "primary-r1"]
                 {:request-id "r1" :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}}
                {})])))

(defn publication-derivations []
  (into {} (for [helper (keys helpers) alternative alternatives]
             [(alternative-id helper alternative)
              (when (= :accept alternative)
                {:purpose :gesso.live/refresh
                 :contributions [{:target [:document :requests "r1"]
                                  :topic :request :field :request/location-id}
                                 {:target [:document :request_assignments "primary-r1"]
                                  :topic :request-assignment :field :request/location-id}]})])))

(defn residual-assertion-derivations []
  (into {} (for [[helper [_ membership]] helpers alternative alternatives]
             [(alternative-id helper alternative)
              (when (#{:accept :refuse} alternative)
                {:document-layout
                 (cond-> {[:requests "r1"] [[:state :request/revision]
                                              [:prestate :updated-at]
                                              [:state :request/status]]}
                   (= :accept alternative)
                   (assoc [:memberships helper] [[:prestate :revision]
                                                [:prestate :updated-at]
                                                [:state membership]]))
                 :subject-checks (if (= :accept alternative)
                                   [[:requests "r1" :request/location-id]] [])})])))

(defn model-source
  "Public declarative input to the original application requirement inventory.
   No installed operations, host, or test fixture is consulted."
  []
  {:catalog (catalog)
   :target-map target-map
   :outcome-declarations (outcome-declarations)
   :publication-derivations (publication-derivations)})

(defn check-model!
  "Run the existing conditional abstract induction checker on this catalog.
   This does not admit a running application or issue a proof certificate."
  []
  (induction/check-induction! (catalog)))

(defn -main [& _]
  (let [report (check-model!)]
    (prn (select-keys report [:catalog-id :conditionally-checked-inductive-invariant-ids
                              :unsupported-inductive-invariant-ids :open-meta-obligations
                              :physical-write-path-coverage :certificate :authority]))))
