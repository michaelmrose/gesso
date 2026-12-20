(ns gesso.assurance.operational-host-lifecycle-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-database-owner :as owner]
            [gesso.assurance.operational-in-process-writer :as in-process]
            [gesso.assurance.operational-external-writer :as external]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.example.claim-profile-run :as run]))

(defn lifecycle-fixture []
  ;; Synthetic collection isolates the actual production consumer.
  (let [binding {:run-fingerprint "host-lifecycle-run"}
        lifecycle :operational-job/writer-isolation-lifecycle
        reservation :operational-job/reservation-installed
        ids #{lifecycle reservation}
        original (jobs/describe!)
        report {:scope :reviewed-host-lifecycle-v1
                :run-fingerprint (:run-fingerprint binding)
                :tests (zipmap (floors/required-test-ids :reviewed-host-lifecycle-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        offered (-> (into {} (for [id ids] [id (get-in original [:jobs id :reports])]))
                    (assoc-in [lifecycle :host-lifecycle] report))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 8] [:packet 9] [:packet 14] [:packet 31]}}
                            :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}}}}} ids)
        host-binding binding
        binding (assoc binding :artifact-binding {:receipt {:artifact :fixture}})
        gates (zipmap [:claim-control/current-installation :claim-control/wrong-initializer]
                      (repeat {:status :passed :control-status :observed-match
                               :observation {:binding binding :facts {:receipt {:artifact :fixture}}}}))
        profile {:gates gates}
        release-report {:scope :reviewed-release-lifecycle-v1 :run-fingerprint (:run-fingerprint binding)
                        :tests (zipmap (floors/required-test-ids :reviewed-release-lifecycle-v1) (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        all (-> (reduce (fn [a id] (assoc-in a (into (marker id) [0 :binding]) binding)) assessment ids)
                (assoc :binding binding)
                (assoc-in [:candidate-evidence :binding] binding)
                (assoc-in [:candidate-evidence :collected-attempt :binding] binding)
                (assoc-in [:candidate-evidence :profile] profile)
                (assoc-in [:candidate-evidence :collected-attempt :gate-report] profile)
                (assoc-in (conj (reports lifecycle) :release-lifecycle) release-report)
                (assoc-in [:requirements :required-evidence] #{[:packet 9] [:packet 37] [:packet 38]}))]
    {:binding host-binding :lifecycle lifecycle :reservation reservation
     :original original :report report :marker marker :reports reports :receipt receipt
     :assessment assessment :release-binding binding :release-report release-report :all all}))

(deftest packet-09-requires-current-lifecycle-and-failed-compensation-observations
  (let [{:keys [binding lifecycle reservation original report marker reports receipt
                assessment release-binding release-report all]} (lifecycle-fixture)
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        path (conj (reports lifecycle) :host-lifecycle)
        test-id (first (sort (floors/required-test-ids :reviewed-host-lifecycle-v1)))]
    (is (= 15 (count (floors/required-test-ids :reviewed-host-lifecycle-v1))))
    (is (floors/complete-report? :reviewed-host-lifecycle-v1 report binding))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)]
      (is (= #{[:packet 9]} (qualify assessment)))
      (doseq [id [lifecycle reservation]]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed))))
        (is (= #{} (qualify (assoc-in assessment (into (marker id) [0 :binding]) {:run-fingerprint "foreign"})))))
      (doseq [bad [(update-in assessment (reports lifecycle) dissoc :host-lifecycle)
                   (assoc-in assessment (conj path :scope) :foreign)
                   (assoc-in assessment (conj path :run-fingerprint) "foreign")
                   (update-in assessment (conj path :tests) dissoc test-id)
                   (update-in assessment (conj path :tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                   (assoc-in assessment (into path [:tests test-id :pass]) 0)
                   (assoc-in assessment (into path [:tests test-id :fail]) 1)
                   (assoc-in assessment (into path [:tests test-id :error]) 1)
                   (assoc-in assessment (into (reports lifecycle) [:lifecycle :fresh-retired]) :accepted)
                   (assoc-in assessment (into (reports reservation) [:lifecycle :restart :successor :distinct-generation?]) false)
                   (assoc-in assessment [:requirements :required-evidence] #{[:packet 8] [:packet 31]})]]
        (is (= #{} (qualify bad)))))
    ;; The fourth premise has an independent original proposition and
    ;; requires both actual retained substitution rows, not just a green job.
    (let [selected (assoc assessment :requirements
                          (assoc (requirements/describe!) :required-evidence #{owner/duty owner/storage-duty}))
          qualify-storage #(-> (#'admission/qualify-operational-candidate! % {}) :prepared-writer-premises)
          verdict {:workspace-custody :independently-qualified :qualified-duties #{}}
          retained (into (reports reservation) [:lifecycle :provisioned :lifetime :retained-substitution])]
      (is (owner/storage-original-duty? selected))
      (with-redefs-fn {#'admission/qualify-operational! (constantly verdict)
                       #'run/managed-execution-matched? (constantly true)
                       #'admission/original-claim-deployment-matched? (constantly true)
                       #'owner/prepared? (constantly true)
                       #'owner/storage-prepared? (constantly true)
                       #'jobs/describe! (constantly original)}
        (fn []
          (is (= #{owner/duty owner/storage-duty} (qualify-storage selected)))
          (is (= #{} (:qualified-duties (#'admission/qualify-operational-candidate! selected {}))))
          (doseq [bad [(update-in selected [:requirements :writer-premises] dissoc owner/storage-premise)
                       (assoc-in selected [:requirements :writer-premises owner/storage-premise :dependencies] #{})
                       (update-in selected [:requirements :writer-premises] dissoc owner/premise)
                       (update-in selected [:requirements :required-evidence] disj owner/duty)
                       (update-in selected [:requirements :required-evidence] disj owner/storage-duty)
                       (assoc-in selected (marker reservation) [])
                       (assoc-in selected (conj (receipt reservation) :receipt-status) :failed)
                       (update-in selected retained dissoc :log)
                       (update-in selected retained dissoc :storage)
                       (assoc-in selected (into retained [:log :provider-starts]) 1)
                       (assoc-in selected (into retained [:storage :reason]) :foreign)]]
            (is (not (contains? (qualify-storage bad) owner/storage-duty))))
          (doseq [v [#'run/managed-execution-matched? #'admission/original-claim-deployment-matched?
                     #'owner/storage-prepared?]]
            (with-redefs-fn {v (constantly false)}
              #(is (not (contains? (qualify-storage selected) owner/storage-duty)))))
          (with-redefs-fn {#'admission/qualify-operational! (constantly (assoc verdict :workspace-custody :unqualified))}
            #(is (= #{} (qualify-storage selected)))))))
    (let [binding release-binding
          path (conj (reports lifecycle) :release-lifecycle)
          test-id (first (sort (floors/required-test-ids :reviewed-release-lifecycle-v1)))
          change-gate (fn [ks value]
                        (-> all (assoc-in (into [:candidate-evidence :profile :gates] ks) value)
                            (assoc-in (into [:candidate-evidence :collected-attempt :gate-report :gates] ks) value)))]
      (is (= 6 (count (floors/required-test-ids :reviewed-release-lifecycle-v1))))
      (is (floors/complete-report? :reviewed-release-lifecycle-v1 release-report binding))
      (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                    run/managed-execution-matched? (constantly true)]
        (is (= #{[:packet 9] [:packet 37]} (qualify all)))
        (is (= #{[:packet 37]} (qualify (assoc-in all [:requirements :required-evidence] #{[:packet 37]}))))
        (doseq [bad [(update-in all (reports lifecycle) dissoc :release-lifecycle)
                     (assoc-in all (conj path :scope) :foreign)
                     (assoc-in all (conj path :run-fingerprint) "foreign")
                     (update-in all (conj path :tests) dissoc test-id)
                     (assoc-in all (into path [:tests test-id :pass]) 0)
                     (assoc-in all (into path [:tests test-id :fail]) 1)
                     (assoc-in all (into path [:tests test-id :error]) 1)
                     (change-gate [:claim-control/current-installation :status] :blocked)
                     (change-gate [:claim-control/wrong-initializer :control-status] :unobserved)
                     (change-gate [:claim-control/wrong-initializer :observation :binding] {})
                     (change-gate [:claim-control/current-installation :observation :facts :receipt] :foreign)
                     (assoc-in all [:candidate-evidence :profile] {})]]
          (is (= #{[:packet 9]} (qualify bad))))
        (doseq [bad [(update-in all (reports lifecycle) dissoc :host-lifecycle)
                     (assoc-in all (marker reservation) [])
                     (assoc-in all (conj (receipt lifecycle) :receipt-status) :failed)]]
          (is (= #{} (qualify bad))))
        (with-redefs [run/managed-execution-matched? (constantly false)]
          (is (= #{[:packet 9]} (qualify all)))))
      ;; The original fifth premise depends on every prepared predecessor
      ;; and the bound physical release lifecycle, not merely their labels.
      (let [floor (requirements/describe!)
            writers (into #{} (filter #(= :writer-premise (first %))) (:required-evidence floor))
            lifecycle-duty [:writer-premise :gesso.assurance.reference-writer-isolation/lifecycle-isolation]
            premise (second lifecycle-duty)
            selected (assoc all :requirements (assoc floor :required-evidence writers))
            prepared #(-> (#'admission/qualify-operational-candidate! % {}) :prepared-writer-premises)
            verdict {:workspace-custody :independently-qualified :qualified-duties #{}}]
        (with-redefs-fn {#'admission/qualify-operational! (constantly verdict)
                         #'run/managed-execution-matched? (constantly true)
                         #'admission/original-claim-deployment-matched? (constantly true)
                         #'admission/original-claim-writers-matched? (constantly true)
                         #'owner/prepared? (constantly true)
                         #'owner/storage-prepared? (constantly true)
                         #'in-process/prepared? (constantly true)
                         #'external/prepared? (constantly true)
                         #'jobs/describe! (constantly original)}
          (fn []
            (is (= 5 (count writers)))
            (is (= writers (prepared selected)))
            (let [review (admission/writer-submission selected {})]
              (is (= writers (set (keys (:submitted review)))))
              (is (every? string? (vals (:submitted review))))
              (is (empty? (:unresolved review)))
              (is (= #{:submitted :unresolved} (set (keys review)))))
            ;; A prior readiness reference cannot survive a changed provider.
            (with-redefs [external/prepared? (fn [opts] (= :current (:provider opts)))]
              (let [prior (admission/writer-submission selected {:provider :current})
                    changed (assoc selected :submitted-evidence (:submitted prior))
                    review (admission/writer-submission changed {})]
                (is (= writers (set (keys (:submitted prior)))))
                (is (= {external/duty :external-writer lifecycle-duty :writer-dependencies}
                       (:unresolved review)))
                (is (= (set (keys (:submitted review))) (prepared changed)))
                (is (not (contains? (prepared changed) lifecycle-duty)))))
            (doseq [duty writers]
              (is (not (contains? (prepared (update-in selected [:requirements :required-evidence] disj duty)) lifecycle-duty)))
              (is (not (contains? (prepared (update-in selected [:requirements :writer-premises] dissoc (second duty))) lifecycle-duty))))
            (doseq [bad [(assoc-in selected [:requirements :writer-premises premise :dependencies] #{})
                         (assoc-in selected [:requirements :writer-premises premise :required-interval] :activation-only)
                         (assoc-in selected [:requirements :writer-premises premise :proposition] [:foreign])
                         (update-in selected (reports lifecycle) dissoc :release-lifecycle)
                         (assoc-in selected (into path [:tests test-id :fail]) 1)
                         (assoc-in selected (into (reports lifecycle) [:lifecycle :fresh-retired]) :accepted)
                         (assoc-in selected (into (reports reservation) [:lifecycle :restart :successor :distinct-generation?]) false)
                         (assoc-in selected (marker reservation) [])]]
              (is (not (contains? (prepared bad) lifecycle-duty))))
            (doseq [v [#'owner/prepared? #'owner/storage-prepared? #'in-process/prepared?
                       #'external/prepared? #'run/managed-execution-matched?]]
              (with-redefs-fn {v (constantly false)}
                #(is (not (contains? (prepared selected) lifecycle-duty)))))
            (with-redefs-fn {#'admission/qualify-operational! (constantly (assoc verdict :workspace-custody :unqualified))}
              #(is (= #{} (prepared selected)))))))
      ;; Packet 37 consumes packet 9's retained host observation, not a
      ;; second execution of the same comparison or a cached live check.
      (let [calls (atom 0)
            check floors/complete-report?]
        (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                      run/managed-execution-matched? (constantly true)
                      floors/complete-report? (fn [scope report binding]
                                                (when (= :reviewed-host-lifecycle-v1 scope)
                                                  (swap! calls inc))
                                                (check scope report binding))]
          (is (= #{[:packet 9] [:packet 37]} (qualify all)))
          (is (= 1 @calls))
          (is (= #{} (qualify (update-in all (reports lifecycle) dissoc :host-lifecycle))))
          (is (= 2 @calls))
          (is (= #{[:packet 9] [:packet 37]} (qualify all)))
          (is (= 3 @calls))))
      (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
        (is (= #{} (qualify all)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))
