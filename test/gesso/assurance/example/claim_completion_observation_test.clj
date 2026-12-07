(ns gesso.assurance.example.claim-completion-observation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http])
  (:import [java.time Instant]))

(deftest completion-reader-requires-provider-verified-progression
  (let [target "request-list-l1"
        t (Instant/parse "2026-01-01T00:00:00Z")
        earlier (xtdb/basis "xtdb" 1 t)
        later (xtdb/basis "xtdb" 2 (.plusSeconds t 1))
        foreign (xtdb/basis "other" 2 (.plusSeconds t 1))
        regressing (xtdb/basis "xtdb" 3 (.minusSeconds t 1))
        minimum (progression/requirement earlier)
        encode (fn [id minimum basis advances]
                 (http/encode-response-witness
                  {:version 1 :fragment-id id :minimum minimum :basis basis :advances advances}))
        advance (fn [basis] [(progression/advance earlier basis)])
        initial (encode target nil earlier [])
        valid (encode target minimum later (advance later))
        observe #'completion/reader-progression-basis]
    (is (= earlier (observe target nil [initial])))
    (is (= earlier (observe target minimum [(encode target minimum earlier [])])))
    (is (= later (observe target minimum [valid])))
    (doseq [[label wires] [[:missing []]
                           [:duplicate [valid valid]]
                           [:malformed ["malformed"]]
                           [:foreign-target [(encode "other-target" minimum later (advance later))]]
                           [:missing-minimum [(encode target nil later [])]]
                           [:foreign-provider [(encode target minimum :opaque (advance :opaque))]]
                           [:foreign-database [(encode target minimum foreign (advance foreign))]]
                           [:regressing-time [(encode target minimum regressing (advance regressing))]]]]
      (is (nil? (observe target minimum wires)) label))
    (is (nil? (observe target (progression/requirement later)
                       [(encode target (progression/requirement later) earlier
                                [(progression/advance later earlier)])])))))

(deftest completion-refuses-changes-during-observations
  (doseq [phase [:initial-owner :durable-reobservation :final-owner :unchanged]]
    (let [assessment {:candidate-report :candidate
                      :requirements {:required-evidence #{:duty}}
                      :candidate-blockers {:profile :operational-release-qualification-required}}
          current (atom assessment)
          scope :fixture/private-installation
          owner {:system :system}
          observations (atom 0)
          effects (atom 0)
          change! #(swap! current assoc :missing #{:duty})
          entry {:assessment assessment :current! (fn [] @current)
                 :qualify! (fn [a] {:scope scope :assessment a :qualified-duties #{:duty}})}]
      (with-redefs-fn
        {#'admission/require-installed! (fn [_ _] entry)
         #'boot/read-active-private-installation!
         (fn [_]
           (let [n (swap! observations inc)]
             (when (or (and (= phase :initial-owner) (= n 1))
                       (and (= phase :final-owner) (= n 2)))
               (change!))
             {:candidate :candidate :activation :generation}))
         #'completion/exercise!
         (fn [_ _]
           (swap! effects inc)
           (fn []
             (when (= phase :durable-reobservation) (change!))
             :observed))}
        (fn []
          (let [result (try (#'admission/complete! scope owner {})
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
            (if (= phase :unchanged)
              (is (= :selected-completion-matched (:status result)))
              (is (= :candidate-changed-at-completion (:reason result)) phase))
            (is (= (if (= phase :initial-owner) 0 1) @effects) phase)))))))

(deftest completion-review-requires-the-retained-current-witness
  (doseq [phase [:missing :before :witness :after :matched]]
    (let [observation {:owner {:activation :generation} :matched-writer-premises #{:writer}}
          result {:positive :selected :witness :retained}
          reads (atom 0)
          reobservations (atom 0)
          entry {:assessment {:binding :candidate :requirements {:required-evidence #{:duty}}}
                 :completion-record
                 (atom (when-not (= :missing phase)
                         {:observation observation :result result
                          :reobserve! (fn [] (swap! reobservations inc)
                                        (if (= :witness phase) (assoc result :witness :changed) result))}))}]
      (with-redefs-fn
        {#'admission/require-installed! (fn [_ _] entry)
         #'admission/observe-completion-owner!
         (fn [& _]
           (let [n (swap! reads inc)]
             (if (or (and (= :before phase) (= n 1))
                     (and (= :after phase) (= n 2)))
               (assoc-in observation [:owner :activation] :foreign)
               observation)))
         #'completion/exercise! (fn [& _] (throw (AssertionError. "Review repeated the command")))}
        (fn []
          (let [review (try (admission/request-operational-completion-review! :owner)
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
            (is (= (case phase
                     :missing :completion-not-recorded
                     (:before :after) :completion-generation-changed
                     :witness :completion-witness-changed
                     :matched :independent-review-required)
                   (or (:reason review) (:status review))) phase)
            (is (= (if (#{:missing :before} phase) 0 1) @reobservations) phase)
            (when (= :matched phase)
              (is (= :none (:release-authority review)))
              (is (= result (get-in review [:subject :completion]))))))))))
