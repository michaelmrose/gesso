(ns gesso.assurance.example.original-rule-requirements-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.operational-source-inventory :as inventory]
            [gesso.assurance.example.original-rule-requirements :as original]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.operation-acquisition-preflight :as backbone]))

(deftest original-predicates-cannot-disappear-before-preparation
  (let [claim-source (model/model-source)
        reservation-source (pilot/reservation-catalog)
        calls (atom [])
        effect (fn [& args] (swap! calls conj args))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor effect :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve effect :slot/release effect}
                                    :authorized? (constantly true) :query effect :render effect})]
    (doseq [[app catalog prepare source-var wrap]
            [[:example/two-helper-claim (:catalog claim-source)
              #(claim/prepare-backbone! claim-input) #'model/model-source
              #(assoc claim-source :catalog %)]
             [:example/reservation reservation-source
              #(reservation/prepare-backbone! reserve-input) #'pilot/reservation-catalog identity]]]
      (let [required (set (keys (:invariants catalog)))
            original-prepare authoring/prepare-backbone!]
        (doseq [id required]
          (let [smaller (update catalog :invariants dissoc id)
                renamed (-> smaller (assoc-in [:invariants :test/substitute] (get-in catalog [:invariants id])))]
            ;; Both are valid closed catalogs relative to their own declarations.
            (is (= (:declared-operation-ids catalog)
                   (:declared-operation-ids (operation-set/check-operation-set! smaller))
                   (:declared-operation-ids (operation-set/check-operation-set! renamed))))
            (doseq [[bad unexpected] [[smaller #{}] [renamed #{:test/substitute}]]]
              (with-redefs-fn {source-var (constantly (wrap bad))
                               #'authoring/prepare-backbone! effect}
                (fn []
                  (let [err (fixture/error-data prepare)]
                    (is (= ::original/rule-inventory-mismatch (:error/type err)))
                    (is (= app (:application err)))
                    (is (= #{id} (:missing-invariants err)))
                    (is (= unexpected (:unexpected-invariants err)))))))))
        (with-redefs-fn {source-var (constantly (wrap (dissoc catalog :initial-condition)))
                         #'authoring/prepare-backbone! effect}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= ::original/rule-inventory-mismatch (:error/type err)))
              (is (false? (:initial-condition-present? err))))))
        (doseq [[path declaration expected] [[[:initial-condition]
                                              (assoc (:initial-condition catalog) :expression [:unknown])
                                              :gesso.assurance.rule/invalid-rule]
                                             [[:invariants (first required)]
                                              {:readers #{} :expression [:literal 42]}
                                              :gesso.assurance.rule-type/invalid-rule-type]]]
          (let [bad (assoc-in catalog path declaration)]
            (with-redefs-fn {source-var (constantly (wrap bad))
                             #'authoring/prepare-backbone! effect}
              (fn []
                (let [err (fixture/error-data prepare)]
                  (is (= expected (:error/type err)))
                  (is (= path (:rule-path err))))))))
        (is (identical? original-prepare authoring/prepare-backbone!))
        ;; Restore the original rules and execute the real preparation path.
        (is (backbone/operation-acquisition-assembly? (:backbone (prepare))))))
    (is (empty? @calls))))

(deftest original-reader-use-sites-cannot-disappear-before-preparation
  (let [claim-source (model/model-source)
        claim-catalog (:catalog claim-source)
        reserve-catalog (pilot/reservation-catalog)
        calls (atom [])
        sentinel (fn [& _] (swap! calls conj :authoring-reached)
                   (throw (ex-info "Reached shared authoring" {:error/type :test/reached-authoring})))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor sentinel :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve sentinel :slot/release sentinel}
                                    :authorized? (constantly true) :query sentinel :render sentinel})
        ownership [:invariants :claim/ownership-and-journal]
        capacity [:invariants :slot/at-most-one-claim]
        accept-id :fixture.claim.helper-1/accept
        accept-index (first (keep-indexed #(when (= accept-id (:id %2)) %1) (:operations claim-catalog)))
        guard-path [:operations accept-index :construction :guard]
        cases [[:claim (update-in claim-catalog (conj ownership :expression 2 2)
                                  #(nth % 1)) ownership]
               [:claim (-> claim-catalog
                           (update-in (conj guard-path :readers) disj :membership/one)
                           (update-in (conj guard-path :expression)
                                      #(into [:and] (remove (fn [expr] (= [:read :membership/one] (second expr))) (rest %))))
                           (update-in [:operations accept-index :construction :reads] disj :membership/one))
                [:guards accept-id]]
               [:reservation (update-in reserve-catalog [:initial-condition :expression] pop) [:initial-condition]]
               [:reservation (assoc-in reserve-catalog (conj capacity :expression) [:>= [:read :slot/active-claims] [:literal 1]]) capacity]
               [:reservation (assoc-in reserve-catalog (conj capacity :expression) [:>= [:literal 1] [:read :slot/active-claims]]) capacity]]]
    (doseq [[app bad path] cases]
      ;; The old identity and typed catalog checks accept these declarations.
      (is (= (:declared-operation-ids bad)
             (:declared-operation-ids (operation-set/check-operation-set! bad))))
      (let [[source-var source prepare] (case app
                                         :claim [#'model/model-source (assoc claim-source :catalog bad) #(claim/prepare-backbone! claim-input)]
                                         :reservation [#'pilot/reservation-catalog bad #(reservation/prepare-backbone! reserve-input)])]
        (with-redefs-fn {source-var (constantly source)
                         #'authoring/prepare-backbone! sentinel}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= ::original/rule-use-site-mismatch (:error/type err)))
              (is (contains? (:mismatched-use-sites err) path)))))))
    (is (empty? @calls))))

(deftest original-value-use-sites-cannot-disappear-before-preparation
  (let [claim-source (model/model-source)
        claim-catalog (:catalog claim-source)
        reserve-catalog (pilot/reservation-catalog)
        calls (atom [])
        sentinel (fn [& _] (swap! calls conj :unexpected)
                   (throw (ex-info "Reached shared authoring" {:error/type :test/reached-authoring})))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor sentinel :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve sentinel :slot/release sentinel}
                                    :authorized? (constantly true) :query sentinel :render sentinel})
        accept-id :fixture.claim.helper-1/accept
        accept-index (first (keep-indexed #(when (= accept-id (:id %2)) %1) (:operations claim-catalog)))
        replacement [:operations 0 :construction :replacements]
        capacity [:invariants :slot/at-most-one-claim]
        missing-target [:replacements :slot/reserve :slot/active-claims]
        cases [[:reservation (assoc-in reserve-catalog (conj capacity :expression 2) [:literal 2])
                :mismatched-literals capacity]
               [:reservation (assoc-in reserve-catalog [:operations 0 :construction :guard :expression 2] [:literal :reserved])
                :mismatched-literals [:guards :slot/reserve]]
               [:reservation (assoc-in reserve-catalog (conj replacement :slot/active-claims) [:literal 0])
                :mismatched-replacements missing-target]
               [:reservation (assoc-in reserve-catalog (conj replacement :slot/status) [:read :slot/status])
                :mismatched-replacements [:replacements :slot/reserve :slot/status]]
               [:reservation (-> reserve-catalog
                                 (update-in replacement dissoc :slot/active-claims)
                                 (update-in [:operations 0 :construction :writes] disj :slot/active-claims)
                                 (update-in [:operations 0 :construction :frame] conj :slot/active-claims))
                :missing-replacements missing-target]
               [:claim (assoc-in claim-catalog [:operations accept-index :construction :replacements :assignment/helper] [:literal "helper-2"])
                :mismatched-replacements [:replacements accept-id :assignment/helper]]]]
    (doseq [[app bad diagnostic site] cases]
      (is (= (:declared-operation-ids bad)
             (:declared-operation-ids (operation-set/check-operation-set! bad))))
      (let [[source-var source prepare] (case app
                                         :claim [#'model/model-source (assoc claim-source :catalog bad) #(claim/prepare-backbone! claim-input)]
                                         :reservation [#'pilot/reservation-catalog bad #(reservation/prepare-backbone! reserve-input)])]
        (with-redefs-fn {source-var (constantly source)
                         #'authoring/prepare-backbone! sentinel}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= ::original/value-use-site-mismatch (:error/type err)))
              (is (contains? (get err diagnostic) site)))))))
    (is (empty? @calls))))

(deftest selected-predicate-structure-retains-value-bindings-and-connectives
  (let [claim-source (model/model-source)
        catalog (:catalog claim-source)
        reserve-catalog (pilot/reservation-catalog)
        ownership [:invariants :claim/ownership-and-journal]
        revision [:invariants :claim/nonnegative-revision]
        accept-id :fixture.claim.helper-1/accept
        accept-index (first (keep-indexed #(when (= accept-id (:id %2)) %1) (:operations catalog)))
        guard [:operations accept-index :construction :guard :expression]
        ;; Swapping journal literals preserves both reader and literal counts.
        swap-journal-values (fn [expr]
                              (let [a (get-in expr [2 1 4 2])
                                    b (get-in expr [2 2 1 2])]
                                (-> expr (assoc-in [2 1 4 2] b)
                                    (assoc-in [2 2 1 2] a))))
        cases [[:claim (assoc-in catalog (conj revision :expression 2) [:literal -1]) revision]
               [:claim (assoc-in catalog (conj ownership :expression 0) :and) ownership]
               [:claim (assoc-in catalog (conj ownership :expression 2 2 0) :and) ownership]
               [:claim (update-in catalog (conj ownership :expression) swap-journal-values) ownership]
               [:claim (assoc-in catalog (conj guard 0) :or) [:guards accept-id]]
               [:reservation (assoc-in reserve-catalog [:initial-condition :expression 0] :or) [:initial-condition]]
               [:reservation (update-in reserve-catalog [:invariants :slot/at-most-one-claim :expression]
                                        #(vector :not %)) [:invariants :slot/at-most-one-claim]]]
        calls (atom [])
        sentinel (fn [& _] (swap! calls conj :unexpected)
                   (throw (ex-info "Reached shared authoring" {:error/type :test/reached-authoring})))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor sentinel :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve sentinel :slot/release sentinel}
                                    :authorized? (constantly true) :query sentinel :render sentinel})]
    (doseq [[app bad site] cases]
      (is (= (:declared-operation-ids bad)
             (:declared-operation-ids (operation-set/check-operation-set! bad))))
      (let [[source-var source prepare] (case app
                                         :claim [#'model/model-source (assoc claim-source :catalog bad) #(claim/prepare-backbone! claim-input)]
                                         :reservation [#'pilot/reservation-catalog bad #(reservation/prepare-backbone! reserve-input)])]
        (with-redefs-fn {source-var (constantly source)
                         #'authoring/prepare-backbone! sentinel}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= ::original/predicate-structure-mismatch (:error/type err)))
              (is (contains? (:mismatched-predicates err) site)))))))
    (is (empty? @calls))))

(deftest selected-total-conjunctions-do-not-require-incidental-source-order
  ;; Only the fixed reviewed total predicate groups allow this projection;
  ;; the generic rule-use-sites inventory still preserves original order.
  (doseq [[app catalog] [[:example/two-helper-claim (:catalog (model/model-source))]
                         [:example/reservation (pilot/reservation-catalog)]]]
    (let [reordered (update-in catalog [:initial-condition :expression]
                               #(into [(first %)] (reverse (rest %))))]
      (is (not= (:initial-condition catalog) (:initial-condition reordered)))
      (is (= (:declared-operation-ids reordered)
             (:declared-operation-ids (original/require-original-rules! app reordered)))))))

(deftest selected-type-domains-and-frame-fields-cannot-change-before-preparation
  (let [claim-source (model/model-source)
        catalog (:catalog claim-source)
        reserve-catalog (pilot/reservation-catalog)
        calls (atom [])
        sentinel (fn [& _] (swap! calls conj :authoring-reached)
                   (throw (ex-info "Reached shared authoring" {:error/type :test/reached-authoring})))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor sentinel :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve sentinel :slot/release sentinel}
                                    :authorized? (constantly true) :query sentinel :render sentinel})
        revise (fn [c f] (update c :operations #(mapv (fn [entry] (update entry :construction f)) %)))
        cases [[:reservation (revise reserve-catalog #(-> % (update :state-types dissoc :slot/audit-tag)
                                                            (update :frame disj :slot/audit-tag)))
                :state-types :missing :slot/audit-tag]
               [:reservation (revise reserve-catalog #(assoc-in % [:state-types :slot/status :name] :other/status))
                :state-types :mismatched :slot/status]
               [:reservation (revise reserve-catalog #(assoc-in % [:state-types :slot/audit-tag :optional?] true))
                :state-types :mismatched :slot/audit-tag]
               [:claim (revise catalog #(-> % (assoc-in [:state-types :test/extra] {:type :boolean})
                                                (update :frame conj :test/extra)))
                :state-types :unexpected :test/extra]
               [:claim (revise catalog #(assoc-in % [:state-types :membership/one :nullable?] true))
                :state-types :mismatched :membership/one]]]
    (doseq [[app bad domain difference field] cases]
      ;; The altered catalog is still internally consistent, including frames.
      (is (= (:declared-operation-ids bad)
             (:declared-operation-ids (operation-set/check-operation-set! bad))))
      (let [[source-var source prepare] (case app
                                         :claim [#'model/model-source (assoc claim-source :catalog bad) #(claim/prepare-backbone! claim-input)]
                                         :reservation [#'pilot/reservation-catalog bad #(reservation/prepare-backbone! reserve-input)])]
        (with-redefs-fn {source-var (constantly source)
                         #'authoring/prepare-backbone! sentinel}
          (fn []
            (let [err (fixture/error-data prepare)]
              (is (= :gesso.assurance.rule-normalize/reader-type-source-mismatch (:error/type err)))
              (is (= domain (last (:at err))))
              (is (contains? (get err difference) field)))))))
    (is (empty? @calls))
    (is (backbone/operation-acquisition-assembly? (:backbone (claim/prepare-backbone! claim-input))))
    (is (backbone/operation-acquisition-assembly? (:backbone (reservation/prepare-backbone! reserve-input))))
    (doseq [[app c] [[:example/two-helper-claim catalog] [:example/reservation reserve-catalog]]]
      (let [explicit (revise c #(update % :state-types
                                        (fn [types] (into {} (map (fn [[k t]] [k (merge {:optional? false :nullable? false} t)])) types))))]
        (is (= (:declared-operation-ids c)
               (:declared-operation-ids (original/require-original-rules! app explicit))))))))

(deftest claim-description-and-browser-use-the-selected-original-rule-floor
  (let [source (model/model-source)
        baseline (requirements/describe! source)
        browser (claim/browser-declaration)
        inventory-report (inventory/describe!)
        cases [[(update-in source [:catalog :invariants] dissoc :claim/nonnegative-revision)
                ::original/rule-inventory-mismatch]
               [(assoc-in source [:catalog :invariants :claim/nonnegative-revision :expression 2]
                          [:literal -1])
                ::original/predicate-structure-mismatch]
               [(update-in source [:catalog :operations]
                           #(mapv (fn [entry]
                                    (assoc-in entry [:construction :state-types :membership/one :nullable?] true)) %))
                :gesso.assurance.rule-normalize/reader-type-source-mismatch]]]
    (doseq [[bad expected] cases]
      (is (= (get-in source [:catalog :declared-operation-ids])
             (:declared-operation-ids (operation-set/check-operation-set! (:catalog bad)))))
      (with-redefs [model/model-source (constantly bad)]
        (doseq [run [#(requirements/describe! bad) claim/browser-declaration inventory/describe!]]
          (is (= expected (:error/type (fixture/error-data run)))))))
    (is (= baseline (requirements/describe! source)))
    (is (= browser (claim/browser-declaration)))
    (is (= inventory-report (inventory/describe!)))
    (is (= :none (:authority baseline) (:authority inventory-report)))))

(deftest selected-operation-subject-interfaces-cannot-disappear-or-name-a-sibling
  (let [claim-source (model/model-source)
        reserve-catalog (pilot/reservation-catalog)
        calls (atom 0)
        effect (fn [& _] (swap! calls inc))
        common {:principal-fn (constantly fixture/trusted-principal)}
        claim-input (merge common {:executor effect :may-read? (constantly true)
                                  :may-claim? (constantly true) :csrf-for (constantly "token")})
        reserve-input (merge common {:executors {:slot/reserve effect :slot/release effect}
                                    :authorized? (constantly true) :query effect :render effect})
        path [:operations 0 :construction :subject :interface]]
    (doseq [[app catalog source-var wrap prepare]
            [[:example/two-helper-claim (:catalog claim-source) #'model/model-source
              #(assoc claim-source :catalog %) #(claim/prepare-backbone! claim-input)]
             [:example/reservation reserve-catalog #'pilot/reservation-catalog identity
              #(reservation/prepare-backbone! reserve-input)]]]
      (let [id (get-in catalog [:operations 0 :id])
            sibling (get-in catalog [:operations 1 :id])
            expected (get-in catalog [:operations 0 :construction :subject])
            baseline (operation-set/check-operation-set! catalog)
            ;; Legitimate smaller declared catalog: the generic constructor
            ;; must not acquire the selected application's fixed denominator.
            smaller (assoc catalog :declared-operation-ids #{id}
                                   :operations [(first (:operations catalog))])]
        (is (= #{id} (:declared-operation-ids (operation-set/check-operation-set! smaller))))
        (is (= :none (:authority (operation-set/check-operation-set! smaller))))
        (doseq [interface [{:test/other true} {:operation sibling} {:operation id :test/extra true}]]
          (let [bad (assoc-in catalog path interface)
                generic (operation-set/check-operation-set! bad)
                actual (assoc expected :interface interface)]
            (is (not= expected actual))
            (is (= (:declared-operation-ids baseline) (:declared-operation-ids generic)))
            (is (not= (:fingerprint baseline) (:fingerprint generic)))
            (with-redefs-fn {source-var (constantly (wrap bad))
                             #'authoring/prepare-backbone! effect}
              (fn []
                (let [err (fixture/error-data prepare)]
                  (is (= ::original/operation-subject-mismatch (:error/type err)))
                  (is (= app (:application err)))
                  (is (= {id {:expected expected :actual actual}} (:mismatched-subjects err)))
                  (is (= #{} (:missing-subjects err) (:unexpected-subjects err))))))))
        (is (backbone/operation-acquisition-assembly? (:backbone (prepare))))))
    (is (zero? @calls))))
