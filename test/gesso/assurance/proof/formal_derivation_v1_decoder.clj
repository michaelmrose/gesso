(ns gesso.assurance.proof.formal-derivation-v1-decoder
  "Bounded S2 source decoder, independent of production normalization/checking.
   Decoding is not formal acceptance, atom interpretation or authority.")

(def version :gesso.formal/derivation-decoder-v1)
(def rules
  {:premise #{:premise} :truth-introduction #{} :implication-reflexivity #{}
   :conjunction-introduction #{:from} :conjunction-elimination #{:from :index}
   :implication-elimination #{:from} :disjunction-introduction #{:from :index}})

(defn- reject! [reason at]
  (throw (ex-info "Outside formal derivation decoder v1" {:reason reason :at at})))

(defn- plain-map? [x]
  (and (or (instance? clojure.lang.PersistentArrayMap x)
           (instance? clojure.lang.PersistentHashMap x)) (nil? (meta x))))

(defn- vector-data? [x] (and (vector? x) (nil? (meta x))))
(defn- named? [x] (qualified-keyword? x))
(defn- exact! [x ks at]
  (when-not (and (plain-map? x) (= ks (set (keys x))))
    (reject! :invalid-map at)))

(defn- names! [xs at]
  (when-not (every? named? xs) (reject! :invalid-id at)))

(defn- atom! [declaration variables at]
  ;; Deliberately restricted to canonical Long literals and a single integer
  ;; reader. Other typed expressions may be valid production propositions.
  (exact! declaration #{:readers :expression} at)
  (let [{:keys [readers expression]} declaration
        [op read literal] (when (vector-data? expression) expression)
        reader (when (vector-data? read) (second read))
        value (when (vector-data? literal) (second literal))]
    (when-not (and (vector-data? expression) (= 3 (count expression))
                   (= :> op) (named? reader) (= [:read reader] read)
                   (instance? Long value) (<= -1000000 value 1000000)
                   (= [:literal value] literal) (set? readers) (nil? (meta readers))
                   (= #{reader} readers))
      (reject! :unsupported-typed-atom at))
    (when-not (= {:type :integer} (get variables reader))
      (reject! :unsupported-reader-type at))
    declaration))

(defn decode!
  "Return a nominal formula/line representation and exact reverse tables.
   Invalid rule conclusions, wrong final goals and unused dependencies are
   not repaired or deemed accepted here; S2 acceptance is a separate test."
  [source]
  (exact! source #{:subject :variables :premises :steps :goal} [])
  (let [{:keys [subject variables premises steps goal]} source
        atoms (atom []) nodes (atom 0)]
    (exact! subject #{:kind :id :interface} [:subject])
    (exact! (:interface subject) #{:operation} [:subject :interface])
    (when-not (and (= :operation (:kind subject)) (named? (:id subject))
                   (= (:id subject) (get-in subject [:interface :operation])))
      (reject! :unsupported-subject [:subject]))
    (doseq [[m limit at] [[variables 256 [:variables]] [premises 128 [:premises]]]]
      (when-not (and (plain-map? m) (<= (count m) limit))
        (reject! :invalid-inventory at))
      (names! (keys m) at))
    (doseq [[id descriptor] variables]
      (when-not (and (plain-map? descriptor) (= {:type :integer} descriptor))
        (reject! :unsupported-reader-type [:variables id])))
    (when-not (and (vector-data? steps) (<= 1 (count steps) 256))
      (reject! :invalid-steps [:steps]))
    (letfn [(encode [f at depth]
              (when-not (and (vector-data? f) (<= 1 (count f) 128)
                             (<= depth 64) (<= (swap! nodes inc) 8192))
                (reject! :invalid-formula at))
              (let [op (first f) n (dec (count f))]
                (when-not (case op (:true :false) (= n 0) (:atom :not) (= n 1)
                                :implies (= n 2) (:and :or) (<= 2 n 127) false)
                  (reject! :invalid-connective-or-arity at))
                (if (= op :atom)
                  (let [decl (atom! (second f) variables at)
                        existing (.indexOf ^java.util.List @atoms decl)]
                    [:atom (if (neg? existing)
                             (let [id (count @atoms)] (swap! atoms conj decl) id)
                             existing)])
                  (into [op] (map-indexed (fn [i child] (encode child (conj at (inc i)) (inc depth)))
                                          (rest f))))))]
      (let [premise-names (vec (sort (keys premises)))
            premise-ids (zipmap premise-names (range))
            encoded-premises (mapv #(encode (get premises %) [:premises %] 0) premise-names)
            encoded-goal (encode goal [:goal] 0)
            step-names (mapv :id steps)]
        (names! step-names [:steps :id])
        (when-not (= (count step-names) (count (set step-names)))
          (reject! :duplicate-step-id [:steps]))
        (let [step-names (vec (sort step-names))
              step-ids (zipmap step-names (range))
              lines (reduce (fn [prior [i step]]
                              (let [at [:steps i] rule (:rule step) extra (get rules rule)]
                                (when-not extra (reject! :unsupported-rule at))
                                (exact! step (into #{:id :rule :conclusion} extra) at)
                                (let [refs (get step :from []) direct (:premise step)]
                                  (when-not (and (vector-data? refs) (<= (count refs) 128))
                                    (reject! :invalid-references at))
                                  (names! refs (conj at :from))
                                  (when-not (every? (set (map :id prior)) (map step-ids refs))
                                    (reject! :unknown-or-forward-step at))
                                  (when (and (= rule :premise) (not (contains? premise-ids direct)))
                                    (reject! :invalid-premise-reference at))
                                  (when (and (contains? extra :index)
                                             (not (and (integer? (:index step)) (<= 0 (:index step) 127))))
                                    (reject! :invalid-index at))
                                  (conj prior (cond-> {:id (step-ids (:id step)) :rule rule
                                                      :references (mapv step-ids refs)
                                                      :direct (premise-ids direct)
                                                      :conclusion (encode (:conclusion step) (conj at :conclusion) 0)}
                                                (contains? extra :index) (assoc :index (:index step)))))))
                            [] (map-indexed vector steps))]
          {:version version :status :decoded :authority :none
           :subject subject :variables variables :atom-table @atoms
           :premise-table premise-names :step-table step-names
           :premises encoded-premises :lines lines :goal encoded-goal})))))
