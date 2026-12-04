(ns gesso.assurance.example.original-rule-requirements
  "Independent rule identity floor for the two selected O applications.
   Not a census of all supported rules or proof of their business meaning."
  (:require [clojure.set :as set]
            [gesso.assurance.rule-normalize :as normalize]
            [gesso.assurance.rule-use-sites :as use-sites]))

;; Reviewed against original application duties, not generated from the
;; proposed catalog, its obligations, or the prepared execution registry.
(def ^:private required-catalogs
  {:example/two-helper-claim
   {:catalog-id :fixture/claim-epoch
    :invariants #{:claim/ownership-and-journal :claim/nonnegative-revision}}
   :example/reservation
   {:catalog-id :slot/reservation-lifecycle
    :invariants #{:slot/status-domain :slot/nonnegative-claims :slot/at-most-one-claim}}})

;; Selected state domains are independently required, including fields that
;; occur only in frames. A smaller internally closed catalog is not the
;; original selected application. Explicit default-false flags are equivalent.
(def ^:private required-state-types
  {:example/two-helper-claim
   {:request/status {:type :keyword}
    :request/revision {:type :integer}
    :assignment/helper {:type :string :nullable? true}
    :journal/one {:type :keyword :nullable? true}
    :journal/two {:type :keyword :nullable? true}
    :membership/one {:type :boolean}
    :membership/two {:type :boolean}}
   :example/reservation
   {:slot/status {:type :enum :name :slot/status :values #{:available :reserved}}
    :slot/active-claims {:type :integer}
    :slot/audit-tag {:type :keyword :nullable? true}}})

(defn- require-state-domains! [application catalog]
  ;; The existing operation-set check has already validated descriptors and
  ;; exact write/frame partitions. Preserve the original nominal domains,
  ;; without requiring incidental representation of omitted false flags.
  (doseq [{:keys [id construction]} (:operations catalog)]
    (normalize/require-original-reader-types!
     (get required-state-types application)
     (into {} (map (fn [[field descriptor]]
                     [field (merge {:optional? false :nullable? false} descriptor)]))
           (:state-types construction))
     [:operations id :construction :state-types])))

;; Independent selected predicate and guard operand requirements. Counts retain
;; repeated use of a reader, even if its declared reader set is unchanged.
(defn- left-reads [operator counts]
  (into {} (map (fn [[field n]] [[operator 1 field] n])) counts))

(def ^:private claim-state-reads
  {:request/status 1 :request/revision 1 :assignment/helper 1
   :journal/one 1 :journal/two 1})

(defn- claim-guard-sites []
  (into {}
        (for [[helper slot member] [["helper-1" :journal/one :membership/one]
                                    ["helper-2" :journal/two :membership/two]]
              [alternative counts] [["accept" {:request/status 1 :request/revision 1
                                                :assignment/helper 1 slot 1 member 1}]
                                    ["refuse" {:request/status 1 :request/revision 1 slot 1}]
                                    ["replay-accepted" {slot 1}]
                                    ["replay-rejected" {slot 1}]]]
          [[:guards (keyword (str "fixture.claim." helper) alternative)]
           (left-reads := counts)])))

(def ^:private required-reader-uses
  {:example/two-helper-claim
   (merge {[:initial-condition] (merge (left-reads := claim-state-reads)
                                       (left-reads :>= {:request/revision 1}))
           [:invariants :claim/ownership-and-journal]
           (left-reads := {:request/status 3 :request/revision 3 :assignment/helper 3
                           :journal/one 4 :journal/two 4})
           [:invariants :claim/nonnegative-revision] (left-reads :>= {:request/revision 1})}
          (claim-guard-sites))
   :example/reservation
   {[:initial-condition] (merge (left-reads :in {:slot/status 1})
                               (left-reads :>= {:slot/active-claims 1})
                               (left-reads :<= {:slot/active-claims 1}))
    [:invariants :slot/status-domain] (left-reads :in {:slot/status 1})
    [:invariants :slot/nonnegative-claims] (left-reads :>= {:slot/active-claims 1})
    [:invariants :slot/at-most-one-claim] (left-reads :<= {:slot/active-claims 1})
    [:guards :slot/reserve] (left-reads := {:slot/status 1})
    [:guards :slot/release] (left-reads := {:slot/status 1})}})

(defn- require-reader-uses! [application sites]
  (let [required (get required-reader-uses application)
        actual (into {} (for [[site nodes] sites :when (not= :replacements (first site))]
                          [site (use-sites/operand-uses nodes :read)]))
        missing (set/difference (set (keys required)) (set (keys actual)))
        unexpected (set/difference (set (keys actual)) (set (keys required)))
        mismatched (into {} (keep (fn [[site expected]]
                                   (when (and (contains? actual site) (not= expected (get actual site)))
                                     [site {:expected expected :actual (get actual site)}]))) required)]
    (when (or (seq missing) (seq unexpected) (seq mismatched))
      (throw (ex-info "Original selected application reader use sites are incomplete or mismatched."
                      {:error/type ::rule-use-site-mismatch :application application
                       :missing-use-sites missing :unexpected-use-sites unexpected
                       :mismatched-use-sites mismatched})))))

;; Independently selected write duties, not derived from the candidate's
;; declared writes or frame. Exact RHS is intentional for these fixed models.
(defn- claim-replacements []
  (into {}
        (for [[helper journal] [["helper-1" :journal/one] ["helper-2" :journal/two]]
              [alternative writes] [["accept" {:request/status :claimed :request/revision 1
                                                :assignment/helper helper journal :accepted}]
                                    ["refuse" {journal :rejected}]]
              [target value] writes]
          [[:replacements (keyword (str "fixture.claim." helper) alternative) target]
           {[] {:operator :literal :operand value}}])))

(def ^:private required-replacements
  {:example/two-helper-claim (claim-replacements)
   :example/reservation
   (into {} (for [[id status claims] [[:slot/reserve :reserved 1] [:slot/release :available 0]]
                  [target value] {:slot/status status :slot/active-claims claims}]
              [[:replacements id target] {[] {:operator :literal :operand value}}]))})

;; Preserve the literal bounds and status domain in the selected Reservation
;; predicates. Reader counts alone cannot distinguish e.g. capacity 1 and 2.
;; Claim predicate literal completeness remains an independent open duty.
(def ^:private reservation-literal-uses
  {[:initial-condition] {[:in 2 #{:available :reserved}] 1 [:>= 2 0] 1 [:<= 2 1] 1}
   [:invariants :slot/status-domain] {[:in 2 #{:available :reserved}] 1}
   [:invariants :slot/nonnegative-claims] {[:>= 2 0] 1}
   [:invariants :slot/at-most-one-claim] {[:<= 2 1] 1}
   [:guards :slot/reserve] {[:= 2 :available] 1}
   [:guards :slot/release] {[:= 2 :reserved] 1}})

(defn- require-value-uses! [application sites]
  (let [required (get required-replacements application)
        actual (into {} (filter (fn [[site _]] (= :replacements (first site)))) sites)
        missing (set/difference (set (keys required)) (set (keys actual)))
        unexpected (set/difference (set (keys actual)) (set (keys required)))
        mismatched (into {} (for [[site expected] required
                                  :when (and (contains? actual site) (not= expected (get actual site)))]
                              [site {:expected expected :actual (get actual site)}]))
        literals (when (= :example/reservation application)
                   (into {} (for [[site expected] reservation-literal-uses
                                  :let [observed (use-sites/operand-uses (get sites site) :literal)]
                                  :when (not= expected observed)]
                              [site {:expected expected :actual observed}])))]
    (when (or (seq missing) (seq unexpected) (seq mismatched) (seq literals))
      (throw (ex-info "Original selected application value use sites are incomplete or mismatched."
                      {:error/type ::value-use-site-mismatch :application application
                       :missing-replacements missing :unexpected-replacements unexpected
                       :mismatched-replacements mismatched :mismatched-literals literals})))))

;; These fixed selected predicates have only total scalar comparisons over
;; required bindings. Compare the reviewed grouping and field/value pairing,
;; not incidental order within their AND/OR groups. This is NOT a generic
;; rewrite or equivalence rule: order matters for optional-reader guards.
(defn- group [operator children]
  [operator (frequencies children)])

(defn- comparison [operator field value]
  [operator [:read field] [:literal value]])

(defn- conjunction [field-values]
  (group :and (map (fn [[field value]] (comparison := field value)) field-values)))

(def ^:private selected-open-state
  {:request/status :open :request/revision 0 :assignment/helper nil
   :journal/one nil :journal/two nil})

(defn- winner-predicate [helper own other]
  (group :and [(conjunction {:request/status :claimed :request/revision 1
                            :assignment/helper helper own :accepted})
               (group :or [(comparison := other nil)
                           (comparison := other :rejected)])]))

(defn- claim-guard-predicates []
  (into {}
        (for [[helper slot member] [["helper-1" :journal/one :membership/one]
                                    ["helper-2" :journal/two :membership/two]]
              [alternative predicate]
              [["accept" (conjunction {:request/status :open :request/revision 0
                                        :assignment/helper nil slot nil member true})]
               ["refuse" (conjunction {:request/status :claimed :request/revision 1 slot nil})]
               ["replay-accepted" (comparison := slot :accepted)]
               ["replay-rejected" (comparison := slot :rejected)]]]
          [[:guards (keyword (str "fixture.claim." helper) alternative)] predicate])))

(def ^:private required-predicates
  (let [revision (comparison :>= :request/revision 0)
        status (comparison :in :slot/status #{:available :reserved})
        nonnegative (comparison :>= :slot/active-claims 0)
        capacity (comparison :<= :slot/active-claims 1)]
    {:example/two-helper-claim
     (merge {[:initial-condition] (group :and [(conjunction selected-open-state) revision])
             [:invariants :claim/ownership-and-journal]
             (group :or [(conjunction selected-open-state)
                         (winner-predicate "helper-1" :journal/one :journal/two)
                         (winner-predicate "helper-2" :journal/two :journal/one)])
             [:invariants :claim/nonnegative-revision] revision}
            (claim-guard-predicates))
     :example/reservation
     {[:initial-condition] (group :and [status nonnegative capacity])
      [:invariants :slot/status-domain] status
      [:invariants :slot/nonnegative-claims] nonnegative
      [:invariants :slot/at-most-one-claim] capacity
      [:guards :slot/reserve] (comparison := :slot/status :available)
      [:guards :slot/release] (comparison := :slot/status :reserved)}}))

(defn- predicate-shape [nodes path]
  (let [{:keys [operator operand arity]} (get nodes path)]
    (if (#{:read :literal} operator)
      [operator operand]
      (let [children (mapv #(predicate-shape nodes (conj path %)) (range 1 (inc arity)))]
        (if (#{:and :or} operator)
          (group operator children)
          (into [operator] children))))))

(defn- require-predicate-structure! [application sites]
  ;; Earlier identity/reader checks establish the exact site set. The generic
  ;; inventory retains every original path; only this selected comparison
  ;; projects the commutative group shape, retaining nesting and multiplicity.
  (let [mismatched (into {} (for [[site expected] (get required-predicates application)
                                  :let [actual (predicate-shape (get sites site) [])]
                                  :when (not= expected actual)]
                              [site {:expected expected :actual actual}]))]
    (when (seq mismatched)
      (throw (ex-info "Original selected predicate structure is mismatched."
                      {:error/type ::predicate-structure-mismatch :application application
                       :mismatched-predicates mismatched})))))

;; The selected operation interfaces are source duties too. A catalog can
;; be internally well typed while naming an unrelated operation in its
;; semantic subject interface. Derive the required identities from the
;; independent guard-site floor, not the proposed catalog's operation IDs.
(defn- require-operation-subjects! [application catalog]
  (let [required (into {} (for [[kind id] (keys (get required-reader-uses application))
                               :when (= :guards kind)]
                           [id {:kind :operation :id id :interface {:operation id}}]))
        observed (into {} (map (fn [{:keys [id construction]}]
                                 [id (:subject construction)]))
                       (:operations catalog))
        missing (set/difference (set (keys required)) (set (keys observed)))
        unexpected (set/difference (set (keys observed)) (set (keys required)))
        mismatched (into {} (for [[id expected] required
                                  :when (and (contains? observed id)
                                             (not= expected (get observed id)))]
                              [id {:expected expected :actual (get observed id)}]))]
    (when (or (seq missing) (seq unexpected) (seq mismatched))
      (throw (ex-info "Original selected operation subjects are incomplete or mismatched."
                      {:error/type ::operation-subject-mismatch :application application
                       :missing-subjects missing :unexpected-subjects unexpected
                       :mismatched-subjects mismatched})))))

(defn require-original-rules!
  "At source preparation, require the independently named initial predicate
   and invariant identities, then recheck the original catalog. The existing
   operation-set checker checks typed initial/invariant predicates, each
   operation's guard, assignments and frame, and derives their obligations.
   The independent floor also retains frame-only fields and exact selected
   operation subject interfaces.
   No evaluation, proof, physical enforcement or release authority follows."
  [application catalog]
  (let [{:keys [catalog-id invariants]} (get required-catalogs application)
        actual (when (map? (:invariants catalog)) (set (keys (:invariants catalog))))
        missing (set/difference invariants actual)
        unexpected (set/difference actual invariants)]
    (when-not (and catalog-id (= catalog-id (:id catalog))
                   (contains? catalog :initial-condition) (some? actual)
                   (empty? missing) (empty? unexpected))
      (throw (ex-info "Original selected application rule inventory is incomplete or mismatched."
                      {:error/type ::rule-inventory-mismatch
                       :application application :expected-catalog catalog-id
                       :actual-catalog (:id catalog)
                       :missing-invariants missing :unexpected-invariants unexpected
                       :initial-condition-present? (contains? catalog :initial-condition)})))
    (let [{:keys [catalog-report sites]} (use-sites/describe-operation-set! catalog)]
      (require-reader-uses! application sites)
      (require-value-uses! application sites)
      (require-predicate-structure! application sites)
      (require-state-domains! application catalog)
      (require-operation-subjects! application catalog)
      catalog-report)))
