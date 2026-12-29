(ns gesso.assurance.operational-application-inventory-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.assurance.operational-semantic-inventory :as semantics]
            [gesso.assurance.operational-construction :as construction]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-constructor-source :as constructor]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.operational-release-requirements :as requirements]))

(deftest original-denominator-refuses-coordinated-source-and-ingress-drift
  (let [description (source/describe!)
        entries (ingress/reviewed-entry-points)
        binding {:run-fingerprint "source-review" :operational-source-fingerprint inventory/source-fingerprint}]
    (is (inventory/original-source? description))
    (is (inventory/original-ingress? entries))
    (is (= 56 (count (:entries description))))
    (is (= 16 (count entries)))
    (is (= inventory/source-fingerprint (:source-fingerprint (inventory/observe! binding))))
    (doseq [bad [(update description :entries dissoc (first (keys (:entries description))))
                 (assoc-in description [:entries [:example/reservation :command-route :slot/release]] "/foreign")
                 (assoc-in description [:source-owners (first (keys (:entries description)))] "foreign")
                 (update description :unresolved-source-duties dissoc :claim-writers)]]
      (is (not (inventory/original-source? bad)))
      (with-redefs [source/describe! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (inventory/observe! binding)))))
    (doseq [bad [(dissoc entries :raw-provider)
                 (assoc-in entries [:raw-provider :duty] :mediate)
                 (assoc-in entries [:adapter :sources] ['gesso.model.tx/transact!])
                 (update-in entries [:adapter :sources] #(mapv str %))]]
      (is (not (inventory/original-ingress? bad)))
      (with-redefs [ingress/reviewed-entry-points (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (inventory/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (inventory/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest packet-30-requires-original-source-and-protected-installed-inventory
  ;; Synthetic collected observations exercise the actual production issuer.
  (let [source-id inventory/source-fingerprint
        binding {:run-fingerprint "inventory-run" :operational-source-fingerprint source-id
                 :operational-inventory-fingerprint "framework"}
        orders :operational-job/claim-orders
        acquisition :operational-job/claim-acquisition
        reservation :operational-job/reservation-installed
        lifecycle :operational-job/writer-isolation-lifecycle
        node portable/job-id
        ids #{orders acquisition reservation lifecycle node}
        original (jobs/describe!)
        success {:test 1 :pass 1 :fail 0 :error 0}
        rows #(zipmap % (repeat success))
        scoped (fn [scope ids] {:scope scope :run-fingerprint (:run-fingerprint binding) :tests (rows ids)})
        inv-report (assoc (inventory/observe! binding) :tests (rows inventory/required-test-ids))
        portable-report (assoc portable/required-report :jvm-summary success :node-summary success
                               :reader-regressions {:scope :reviewed-rule-reader-regressions-v1 :tests (rows readers/required-test-ids)}
                               :semantic-inventory {:scope :reviewed-semantic-inventory-v1 :source-fingerprint source-id
                                                    :inventory-fingerprint "framework" :tests (rows semantics/required-test-ids)})
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc-in [node :portable] portable-report)
                    (assoc-in [orders :construction] {:scope :reviewed-public-operation-construction-v1
                                                     :source-fingerprint source-id :tests (rows construction/required-test-ids)})
                    (assoc-in [acquisition :request-authority] (scoped :reviewed-request-authority-v1 (floors/required-test-ids :reviewed-request-authority-v1)))
                    (assoc-in [acquisition :installed-adoption] (scoped :reviewed-installed-adoption-v1 (floors/required-test-ids :reviewed-installed-adoption-v1)))
                    (assoc-in [lifecycle :application-inventory] inv-report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 30] [:source-duty :claim-writers]}
                                                            :source-inventory-fingerprint source-id
                                                            :operational-inventory-fingerprint "framework"}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :source-inventory-evidence {:status :description-matched :fingerprint source-id
                                                                             :missing #{} :unexpected #{} :mismatched #{}}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports lifecycle) :application-inventory)
        test-id (first (sort inventory/required-test-ids))]
    (is (= 4 (count inventory/required-test-ids)))
    (is (inventory/complete-report? inv-report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 30]} (qualify assessment)))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed)))))
      (doseq [bad [(assoc-in assessment (conj path :scope) :foreign)
                   (assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (assoc-in assessment (conj path :source-fingerprint) "foreign")
                   (assoc-in assessment (conj path :ingress-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (update-in assessment (into (reports node) [:portable]) dissoc :semantic-inventory)
                   (update-in assessment (reports orders) dissoc :construction)
                   (update-in assessment (reports acquisition) dissoc :installed-adoption)
                   (assoc-in assessment [:candidate-evidence :source-inventory-evidence :missing] #{:route})
                   (assoc-in assessment [:requirements :required-evidence] #{[:source-duty :claim-writers]})]]
        (is (= #{} (qualify bad)))))
    (let [duty [:source-duty constructor/duty]
          report (assoc (constructor/observe! binding) :tests (rows constructor/required-test-ids))
          floor (requirements/describe!)
          all (-> assessment
                  (assoc-in [:requirements :source-duties] (:source-duties floor))
                  (assoc-in [:requirements :source-duty-consumers] (:source-duty-consumers floor))
                  (assoc-in [:requirements :required-evidence] #{[:packet 30] duty})
                  (assoc-in (conj (reports lifecycle) :constructor-source) report))
          path (conj (reports lifecycle) :constructor-source)
          test-id (first (sort constructor/required-test-ids))]
      (is (constructor/original-duty? floor))
      ;; Actual inventory, semantic, construction and adoption comparators;
      ;; the adjacent physical-frame and managed execution seams are synthetic.
      (with-redefs-fn {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})
                       #'run/managed-execution-matched? (constantly true)
                       #'admission/original-atomic-frame-matched? (constantly true)}
        (fn []
          (is (= #{[:packet 30] duty} (qualify all)))
          (is (= #{duty} (qualify (assoc-in all [:requirements :required-evidence] #{duty}))))
          (doseq [bad [(update-in all (reports lifecycle) dissoc :constructor-source)
                       (assoc-in all (conj path :scope) :foreign)
                       (assoc-in all (conj path :source-fingerprint) "foreign")
                       (assoc-in all (conj path :run-fingerprint) "foreign")
                       (assoc-in all (conj path :constructor-fingerprint) "foreign")
                       (assoc-in all (conj path :rule-fingerprint) "foreign")
                       (update-in all (conj path :tests) dissoc test-id)
                       (assoc-in all (into path [:tests test-id :pass]) 0)
                       (assoc-in all (into path [:tests test-id :fail]) 1)
                       (update-in all [:requirements :source-duties] dissoc constructor/duty)
                       (update-in all [:requirements :source-duty-consumers constructor/duty] pop)]]
            (is (= #{[:packet 30]} (qualify bad))))
          (doseq [bad [(update-in all (into (reports node) [:portable]) dissoc :reader-regressions)
                       (update-in all (reports orders) dissoc :construction)
                       (update-in all (reports acquisition) dissoc :installed-adoption)
                       (assoc-in all (marker lifecycle) [])]]
            (is (= #{} (qualify bad))))
          (with-redefs-fn {#'admission/original-atomic-frame-matched? (constantly false)}
            #(is (= #{[:packet 30]} (qualify all))))
          (with-redefs [run/managed-execution-matched? (constantly false)]
            (is (= #{[:packet 30]} (qualify all))))
          (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
            (is (= #{} (qualify all)))))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))

(deftest reviewed-constructor-and-rule-site-denominators
  (let [constructors (constructor/constructor-inventory!)
        rules (constructor/rule-inventory!)
        binding {:run-fingerprint "constructor-review" :operational-source-fingerprint inventory/source-fingerprint}]
    (is (= 22 (count constructors)))
    (is (= 181 (reduce + (map count (vals constructors)))))
    (let [previous (update constructors "gesso.model.inductive-plan" disj "mapped-table-columns!")
          previous-fingerprint "sha256:1b6eddd441fb60aad223a6b8b2d6682b103637dcc4d135e5da1f6f87e80026c7"
          report (assoc (constructor/observe! binding) :tests
                        (zipmap constructor/required-test-ids
                                (repeat {:test 1 :pass 1 :fail 0 :error 0})))]
      (is (contains? (get constructors "gesso.model.inductive-plan") "mapped-table-columns!"))
      (is (= previous-fingerprint (constructor/identity-of constructor/constructor-id previous)))
      (is (constructor/complete-report? binding report))
      (is (not (constructor/complete-report? binding
                                             (assoc report :constructor-fingerprint previous-fingerprint))))
      (with-redefs [constructor/constructor-inventory! (constantly previous)]
        (is (thrown? clojure.lang.ExceptionInfo (constructor/observe! binding)))))
    (is (= #{:example/two-helper-claim :example/reservation} (set (keys rules))))
    (is (= {:example/two-helper-claim [21 156 8] :example/reservation [10 29 2]}
           (into {} (map (fn [[app {:keys [sites frames]}]]
                           [app [(count sites) (reduce + (map count (vals sites))) (count frames)]]) rules))))
    (is (= constructor/constructor-fingerprint (:constructor-fingerprint (constructor/observe! binding))))
    (doseq [bad [(dissoc constructors "gesso.assurance.rule")
                 (update constructors "gesso.live.application-authoring" disj "prepare-backbone!")
                 (update constructors "gesso.live.application-authoring" conj "unknown-constructor!")
                 (update constructors "gesso.live.application-authoring" #(-> % (disj "prepare-backbone!") (conj "other-backbone!")))]]
      (with-redefs [constructor/constructor-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (constructor/observe! binding)))))
    (doseq [bad [(dissoc rules :example/reservation)
                 (update-in rules [:example/reservation :sites] dissoc [:guards :slot/reserve])
                 (assoc-in rules [:example/reservation :sites [:guards :slot/reserve] [2] :operand] :reserved)
                 (update-in rules [:example/reservation :frames] dissoc :slot/release)]]
      (with-redefs [constructor/rule-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (constructor/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (constructor/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest constructor-observation-requires-live-consumers
  (let [binding {:run-fingerprint "consumer-review"
                 :operational-source-fingerprint inventory/source-fingerprint}
        before (constructor/observe! binding)]
    ;; A Var can keep its name and arglists while losing its implementation.
    ;; A map is callable in Clojure but cannot implement these consumer functions.
    (doseq [consumer constructor/consumers
            replacement [nil {}]]
      (let [v (requiring-resolve consumer)
            refusal (with-redefs-fn {v replacement}
                      #(try (constructor/observe! binding)
                            (catch clojure.lang.ExceptionInfo e (ex-data e))))]
        (is (= ::constructor/unavailable-consumer (:error/type refusal)) (str consumer))
        (is (= consumer (:consumer refusal)))))
    (is (= before (constructor/observe! binding)))))
