(ns gesso.model.formal-observation-codec-test
  "Exercise the observation codec and actual transition without Recife/TLC."
  (:require [clojure.test :refer [deftest is]]
            [gesso.model.command :as command]
            [gesso.model.formal-observation :as observation]
            [gesso.model.formal-transition :as formal]))

(def ^:private version
  {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at})

(defn- contains-nil? [value]
  (boolean (some nil? (tree-seq coll? seq value))))

(defn- fixture [value]
  (let [before {:xt/id "unit" :revision 0 :created-at :t0 :updated-at :t0
                :value value}
        after (assoc before :revision 1 :updated-at :t1 :value :updated)
        target [:formal_units "unit"]
        initial {target before}
        final {target after}
        plan {:commands [(command/update-command :formal_units :update before after version)]
              :guards [] :emit false}
        physical {:initial-state initial :submission-order [0]
                  :submission-trace [{:plan-index 0 :status :committed
                                      :before initial :after final}]
                  :observations {:inspected-targets #{target}
                                 :statuses [:committed] :state final}}]
    (observation/prepared-case physical [plan])))

(deftest transition-generated-nil-is-encoded-before-tlc-test
  (let [case (fixture :initial)
        subject (:subject case)
        state (observation/initial-state case)
        advanced (observation/advance case state 0)
        decoded ((get-in case [:codec :decode]) (::formal/observations advanced))
        expected (::formal/observations
                  (formal/transition subject (formal/initial-state subject)
                                     (first (:actions subject))))]
    (is (nil? (:failed-precondition (first expected))))
    (is (not (contains-nil? (::formal/observations advanced))))
    (is (= expected decoded))
    (is (= :corresponds (:status (observation/observed-path-report case))))
    (is (= advanced (observation/advance case advanced 0)))
    (is (= :mismatch (:status (observation/observed-path-report
                               (-> case
                                   (assoc-in [:physical :submission-trace 0 :after]
                                             (get-in case [:physical :initial-state]))
                                   (assoc-in [:physical :observations :state]
                                             (get-in case [:physical :initial-state])))))))))

(deftest nullable-documents-and-literal-tokens-round-trip-test
  (let [value {nil [nil false "literal" :has_underscore :gessoformalcodec/nil0]}
        case (fixture value)
        {:keys [encode decode]} (:codec case)
        encoded (encode value)
        state (observation/initial-state case)]
    (is (keyword? (encode nil)))
    (is (not= (encode nil) (encode :gessoformalcodec/nil0)))
    (is (not (contains-nil? encoded)))
    (is (not (contains-nil? (::formal/documents state))))
    (is (= value (decode encoded)))
    (is (= (get-in case [:physical :initial-state]) (decode (::formal/documents state))))
    (is (= :corresponds (:status (observation/observed-path-report case))))))

(deftest transition-validates-original-document-field-identities-test
  ;; The original names address distinct XTDB columns. The codec's keyword0
  ;; token for :under_score may normalize to the literal KEYWORD0 column;
  ;; encoded names are transport data, not physical database identifiers.
  (let [target [:items :unit]
        before {:xt/id :unit :revision 0 :created-at :t0 :updated-at :t0
                :under_score :initial :gessoformalcodec/KEYWORD0 :literal}
        after (assoc before :revision 1 :updated-at :t1 :under_score :updated)
        initial {target before}
        final {target after}
        plan {:commands [(command/update-command :items :update before after version)]
              :guards [] :emit false}
        physical {:initial-state initial :submission-order [0]
                  :submission-trace [{:plan-index 0 :status :committed
                                      :before initial :after final}]
                  :observations {:inspected-targets #{target}
                                 :statuses [:committed] :state final}}
        case (observation/prepared-case physical [plan])
        state (observation/initial-state case)
        advanced (observation/advance case state 0)]
    (is (= :corresponds (:status (observation/observed-path-report case))))
    (is (= final ((get-in case [:codec :decode]) (::formal/documents advanced))))
    (is (= advanced (observation/advance case advanced 0)))))

(deftest recife-control-keywords-are-ordinary-document-data-test
  ;; Recife interprets these literals while generating the initial TLA
  ;; expression or reconstructing a StringValue/RecordValue. They must not
  ;; reach the backend unescaped when they originate in domain documents.
  (let [reserved #{:recife/null :recife.core/type :tla-edn.record/empty?}
        value [nil :recife/null {} {:tla-edn.record/empty? true}
               {:recife.core/type :recife.core/one-of
                :recife.core/possible-values [:first :second]}]
        case (fixture value)
        {:keys [encode decode]} (:codec case)
        encoded (encode value)
        state (observation/initial-state case)
        advanced (observation/advance case state 0)]
    (is (not-any? reserved (tree-seq coll? seq encoded)))
    (is (not= (encode nil) (encode :recife/null)))
    (is (not= (encode {}) (encode {:tla-edn.record/empty? true})))
    (is (= value (decode encoded)))
    (is (not-any? reserved (tree-seq coll? seq (::formal/documents state))))
    (is (not-any? reserved (tree-seq coll? seq (::formal/observations advanced))))
    (is (= :corresponds (:status (observation/observed-path-report case))))))

(deftest wide-integer-document-values-survive-transport-test
  (let [wide [2147483648 -2147483649 Long/MAX_VALUE Long/MIN_VALUE]
        value (zipmap wide (reverse wide))
        case (fixture value)
        {:keys [encode decode]} (:codec case)
        encoded (encode value)
        final (observation/advance case (observation/initial-state case) 0)]
    (is (every? keyword? (keys encoded)))
    (is (every? keyword? (vals encoded)))
    (is (= value (decode encoded)))
    (is (= 4 (count encoded)))
    (is (= 2147483647 (encode 2147483647)))
    (is (= -2147483648 (encode -2147483648)))
    (is (= :corresponds (:status (observation/observed-path-report case))))
    (is (= value (get-in (decode (::formal/observations final))
                         [0 :before [:formal_units "unit"] :value])))))

(deftest uuid-and-instant-document-values-survive-transport-test
  (let [id #uuid "00000000-0000-0000-0000-000000000001"
        instant (java.time.Instant/parse "2026-11-28T20:00:00.123456789Z")
        value {id instant :gessoformalcodec/scalar0 id}
        case (fixture value)
        {:keys [encode decode]} (:codec case)
        encoded (encode value)
        final (observation/advance case (observation/initial-state case) 0)]
    (is (every? keyword? (keys encoded)))
    (is (every? keyword? (vals encoded)))
    (is (not= (encode id) (encode :gessoformalcodec/scalar0)))
    (is (= value (decode encoded)))
    (is (= :corresponds (:status (observation/observed-path-report case))))
    (is (= value (get-in (decode (::formal/observations final))
                         [0 :before [:formal_units "unit"] :value])))))
