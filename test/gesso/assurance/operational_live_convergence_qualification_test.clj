(ns gesso.assurance.operational-live-convergence-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-live-acquisition :as acquisition]
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-role-execution :as role]
            [gesso.assurance.operational-role-source :as role-source]
            [gesso.assurance.operational-choreo :as choreo]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-portable-rule-job :as portable-job]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-execution-plan-test :as fixtures]
            [gesso.assurance.operational-publication-qualification-test :as publication-fixtures]
            [gesso.assurance.operational-construction :as construction]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.operational-generation :as generation]
            [gesso.assurance.example.claim-profile-run :as run]))

;; Ordinary tests deliberately retain a fixture Aleph report: Aleph is opt-in.
;; The same regression can consume a physical report on the Aleph classpath.
(def ^:dynamic *aleph-provider-observer* providers/expected-report)

(deftest packet-29-requires-current-physical-recovery-and-browser-adoption
  ;; Synthetic recollection; the real report comparators and issuer run.
  (let [binding {:run-fingerprint "convergence-run"
                 :operational-job-fingerprint "inventory"
                 :operational-source-fingerprint inventory/source-fingerprint
                 :artifact-binding {:receipt {:artifact {:algorithm :sha-256 :size 1
                                                         :digest (apply str (repeat 64 "d"))}}}}
        claim :operational-job/claim-acquisition
        reservation :operational-job/reservation-installed
        recovery :operational-job/claim-recovery
        browser :operational-job/claim-browser
        framework inputs/framework-job-id
        aleph :claim-job/aleph
        control :claim-control/aleph-delivery
        ids #{claim reservation recovery browser}
        original (jobs/describe!)
        tests (fn [scope ids] {:scope scope :run-fingerprint "convergence-run"
                               :tests (zipmap ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))})
        offered (-> (into {} (for [id ids] [id (#'fixtures/synthetic-reports {:binding binding} id)]))
                    (assoc-in [claim :live-acquisition] (tests :reviewed-live-acquisition-v1 acquisition/required-test-ids))
                    (assoc-in [claim :commit-publication] (tests :reviewed-commit-publication-v1 publication/required-test-ids))
                    (assoc-in [recovery :worker-recovery] (tests :reviewed-outbox-worker-recovery-v1 (floors/required-test-ids :reviewed-outbox-worker-recovery-v1))))
        framework-row (fixtures/synthetic-framework-marker {:binding binding})
        join (inputs/browser-join binding (offered browser) (get-in framework-row [:reports :framework-browser]))
        gate (fn [lane] {:status :passed :lane lane :selected? true
                         :correlation :correlated-exit :receipt-status :passed})
        profile {:binding binding :status :selected-checks-passed-only
                 :required-job-ids #{aleph framework} :required-gates #{control}
                 :job-gates {aleph (gate :aleph) framework (gate :chromium)}
                 :gates {control {:status :passed :control-status :observed-match
                                  :evidence-class :tested :contract-implemented? true
                                  :original-jobs #{aleph} :selected-jobs #{aleph}
                                  :job-executions {aleph {:correlation :correlated-exit :receipt-status :passed}}
                                  :observation {:binding binding :job-id aleph :control-id control
                                                :boundary :boundary/live-acquisition :outcome :accepted}}}}
        shard-id #(str (namespace %) "-" (name %))
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers (shard-id id)])
        reports (fn [id] (into (marker id) [0 :reports]))
        receipt (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        execution [:candidate-evidence :collected-attempt :jobs (shard-id framework)]
        framework-report (conj (reports framework) :framework-browser)
        combined [:candidate-evidence :execution-summary :combined-selected]
        assessment (reduce (fn [a id]
                             (-> a
                                 (assoc-in (marker id) [{:binding binding :job-id id :reports (offered id)}])
                                 (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                        :observation-report :matched})))
                           {:binding binding :requirements {:required-evidence #{[:packet 29] [:packet 60]}}
                            :candidate-evidence {:binding binding :profile profile
                                                 :collected-attempt {:binding binding :gate-report profile}
                                                 :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                        :required-claim-jobs #{aleph framework}
                                                                                        :required-claim-controls #{control}
                                                                                        :claim-job-blockers {} :claim-control-blockers {}
                                                                                        :required-supplement-jobs ids
                                                                                        :supplement-job-blockers {}
                                                                                        :browser-join join}}}} ids)
        assessment (-> assessment
                       (assoc-in (marker framework) [framework-row])
                       (assoc-in execution {:status :correlated-exit :receipt {:status :passed :exit-code 0}
                                            :observation {:binding binding}}))
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)]
    (is (= :matched (:status join)))
    (is (inputs/matches-report? binding :browser (offered browser)))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})
                  jobs/describe! (constantly original)
                  ;; The preceding real comparator independently checked the
                  ;; source stamps. Reuse a fresh computation for mutation
                  ;; probes rather than recompiling assemblies on every row.
                  inputs/application-stamps (constantly (inputs/application-stamps))]
      (is (= #{[:packet 29]} (qualify assessment)))
      (let [browsed (offered browser)
            a (get-in browsed [:assembly-receipts :claim])
            b (assoc-in a [:artifact :digest] (apply str (repeat 64 "e")))
            counts {:test 1 :pass 20 :fail 0 :error 0}
            direction (fn [from to] {:from (:artifact from) :to (:artifact to) :counts counts
                                     :resolution :already-incorporated :retained-cut :matched})
            snapshot (get-in browsed [:build-inputs :snapshot])
            c (-> a (assoc-in [:artifact :digest] (apply str (repeat 64 "f")))
                  (assoc-in [:stamp :optimistic-wire-version] generation/incompatible-version))
            report {:scope :reviewed-same-source-generations-v1 :run-fingerprint (:run-fingerprint binding)
                    :old {:build-id (random-uuid) :pid 100 :receipt a}
                    :new {:build-id (random-uuid) :pid 101 :receipt b}
                    :snapshot {:inputs (:source snapshot) :java (get-in snapshot [:toolchain :java-version])
                               :clojure (get-in snapshot [:toolchain :clojure])
                               :decoder {:version (get-in a [:stamp :optimistic-wire-version])
                                         :protocol {:size 1 :sha256 (apply str (repeat 64 "a"))}
                                         :transport {:size 1 :sha256 (apply str (repeat 64 "b"))}}}
                    :forward (direction a b) :reverse (direction b a)
                    :incompatible-build {:build-id (random-uuid) :pid 102 :receipt c
                                         :snapshot {:inputs (update (:source snapshot) :classpath
                                                                    #(into [[[:external "/fixture/overlay"] [:directory {:files 1 :sha256 (apply str (repeat 64 "c"))}]]] %))
                                                    :java (get-in snapshot [:toolchain :java-version])
                                                    :clojure (get-in snapshot [:toolchain :clojure])
                                                    :decoder {:version generation/incompatible-version
                                                              :protocol {:size 2 :sha256 (apply str (repeat 64 "d"))}
                                                              :transport {:size 1 :sha256 (apply str (repeat 64 "b"))}}}}
                    :incompatible {:scope :controlled-incompatible-wire-and-request-gate :from (:artifact a) :to (:artifact b)
                                   :rejected-artifact (:artifact c) :counts counts}}
            path (conj (reports browser) :generation-compatibility)
            all (-> assessment (assoc-in path report)
                    (assoc-in [:requirements :required-evidence] #{[:packet 23] [:packet 38]}))]
        (is (generation/matches? binding browsed report))
        (with-redefs [run/managed-execution-matched? (constantly true)]
          (is (= #{[:packet 23] [:packet 38]} (qualify all)))
          (doseq [bad [(update-in all (reports browser) dissoc :generation-compatibility)
                       (assoc-in all (conj path :run-fingerprint) "foreign")
                       (assoc-in all (into path [:new :pid]) 100)
                       (assoc-in all (into path [:new :build-id]) (get-in report [:old :build-id]))
                       (assoc-in all (into path [:new :receipt]) a)
                       (assoc-in all (into path [:new :receipt :stamp :optimistic-wire-version]) "2")
                       (assoc-in all (into path [:snapshot :inputs]) {})
                       (assoc-in all (into path [:snapshot :decoder :version]) "2")
                       (update-in all (into path [:snapshot :decoder]) dissoc :transport)
                       (assoc-in all (into path [:forward :to]) (:artifact a))
                       (assoc-in all (conj path :reverse) (:forward report))
                       (assoc-in all (into path [:reverse :retained-cut]) :changed)
                       (assoc-in all (into path [:forward :resolution]) :committed)
                       (update-in all path dissoc :incompatible-build)
                       (assoc-in all (into path [:incompatible-build :pid]) 101)
                       (assoc-in all (into path [:incompatible-build :receipt]) a)
                       (assoc-in all (into path [:incompatible-build :snapshot :decoder :protocol]) (get-in report [:snapshot :decoder :protocol]))
                       (assoc-in all (into path [:incompatible-build :snapshot :inputs :classpath 0 1 1 :files]) 2)
                       (assoc-in all (into path [:incompatible :rejected-artifact]) (:artifact b))
                       (assoc-in all (into path [:incompatible :counts :fail]) 1)
                       (assoc-in all (into path [:incompatible :scope]) :historical-decoder)]]
            (is (= #{[:packet 23]} (qualify bad))))
          (is (= #{} (qualify (assoc-in all (marker framework) [])))))
        ;; Reuse the actual generation consumer; isolate the already tested
        ;; physical lifecycle and submission consumers at their join seams.
        (let [lifecycle :operational-job/writer-isolation-lifecycle
              report-path (conj (reports lifecycle) :release-completion)
              completion-report (tests :reviewed-release-completion-v1 (floors/required-test-ids :reviewed-release-completion-v1))
              full (-> all
                       (update-in (conj combined :required-supplement-jobs) conj lifecycle)
                       (assoc-in (marker lifecycle) [{:binding binding :job-id lifecycle
                                                      :reports {:release-completion completion-report}}])
                       (assoc-in (receipt lifecycle) {:correlation :correlated-exit :receipt-status :passed
                                                      :observation-report :matched})
                       (assoc-in [:requirements :required-evidence] #{[:packet 38] [:packet 39]}))
              test-id (first (sort (floors/required-test-ids :reviewed-release-completion-v1)))]
          (is (= 12 (count (floors/required-test-ids :reviewed-release-completion-v1))))
          (with-redefs-fn {#'run/managed-execution-matched? (constantly true)
                           #'admission/original-release-lifecycle-matched? (constantly true)
                           #'admission/original-submission-matched? (constantly true)}
            (fn []
              (is (= #{[:packet 38] [:packet 39]} (qualify full)))
              (is (= #{[:packet 39]} (qualify (assoc-in full [:requirements :required-evidence] #{[:packet 39]}))))
              (doseq [bad [(update-in full (reports lifecycle) dissoc :release-completion)
                           (assoc-in full (conj report-path :scope) :foreign)
                           (assoc-in full (conj report-path :run-fingerprint) "foreign")
                           (update-in full (conj report-path :tests) dissoc test-id)
                           (assoc-in full (into report-path [:tests test-id :pass]) 0)
                           (assoc-in full (into report-path [:tests test-id :fail]) 1)
                           (assoc-in full (into report-path [:tests test-id :error]) 1)
                           (assoc-in full (marker lifecycle) [])
                           (assoc-in full (conj (receipt lifecycle) :receipt-status) :failed)]]
                (is (= #{[:packet 38]} (qualify bad))))
              (is (= #{} (qualify (update-in full (reports browser) dissoc :generation-compatibility))))
              (is (= #{} (qualify (assoc-in full (marker framework) []))))
              (doseq [v [#'admission/original-release-lifecycle-matched? #'admission/original-submission-matched?]]
                (with-redefs-fn {v (constantly false)}
                  #(is (= #{[:packet 38]} (qualify full)))))
              (with-redefs [run/managed-execution-matched? (constantly false)]
                (is (= #{} (qualify full))))
              (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
                (is (= #{} (qualify full)))))))
        (with-redefs [run/managed-execution-matched? (constantly false)]
          (is (= #{[:packet 23]} (qualify all)))))
      ;; The original shell permission duty consumes the browser evidence
      ;; independently of Live recovery and the other browser duties.
      (let [both (assoc-in assessment [:requirements :required-evidence]
                           #{[:packet 23] [:packet 29] [:packet 22] [:packet 24]})
            shell-only (assoc-in assessment [:requirements :required-evidence] #{[:packet 23]})]
        (is (= #{[:packet 23] [:packet 29]} (qualify both)))
        (is (= #{[:packet 23]} (qualify shell-only)))
        (doseq [id [claim reservation recovery]]
          (is (= #{[:packet 23]} (qualify (assoc-in both (marker id) [])))))
        (doseq [bad [(assoc-in both (marker browser) [])
                     (assoc-in both (marker framework) [])
                     (assoc-in both (into (reports browser) [:browser :wrong-target]) :unobserved)
                     (assoc-in both (into (reports browser) [:browser :obsolete-target-effect]) :unobserved)
                     (update-in both (into (reports browser) [:browser]) dissoc :retained-obsolete-response)
                     (assoc-in both (into (reports browser) [:browser :current-acquisition]) :unobserved)
                     (update-in both (into framework-report [:scenarios :ended])
                                #(vec (remove #{:retired-fragment-aborts-in-flight-request-and-cannot-resurrect-replacement-test} %)))
                     (update-in both (into framework-report [:scenarios :ended])
                                #(vec (remove #{:managed-response-refusals-preserve-physical-footprint-and-debt-test} %)))
                     (assoc-in both [:candidate-evidence :collected-attempt :gate-report :status] :blocked)
                     (assoc-in both (into execution [:receipt :exit-code]) 1)
                     (assoc-in both (into (reports browser) [:browser :artifact :digest]) "foreign")
                     (assoc-in both (into (reports browser) [:assembly-receipts :claim :stamp]) {})]]
          (is (= #{} (qualify bad)))))
      (let [path (conj (reports browser) :optimistic-settlement)
            report (tests :reviewed-browser-settlement-v1 (floors/required-test-ids :reviewed-browser-settlement-v1))
            all (-> assessment (assoc-in path report)
                    (assoc-in [:requirements :required-evidence] #{[:packet 23] [:packet 24] [:packet 29]}))
            id (first (sort (floors/required-test-ids :reviewed-browser-settlement-v1)))]
        (is (= 12 (count (floors/required-test-ids :reviewed-browser-settlement-v1))))
        (is (floors/complete-report? :reviewed-browser-settlement-v1 report binding))
        (is (= #{[:packet 23] [:packet 24] [:packet 29]} (qualify all)))
        (is (= #{[:packet 24]} (qualify (assoc-in all [:requirements :required-evidence] #{[:packet 24]}))))
        (is (= #{[:packet 23] [:packet 24]} (qualify (assoc-in all (marker recovery) []))))
        (doseq [bad [(assoc-in all (conj path :run-fingerprint) "foreign")
                     (update-in all (conj path :tests) dissoc id)
                     (update-in all (conj path :tests) #(assoc (dissoc % id) "substitute" (get % id)))
                     (assoc-in all (into path [:tests id :pass]) 0)
                     (assoc-in all (into path [:tests id :fail]) 1)
                     (assoc-in all (into path [:tests id :error]) 1)]]
          (is (= #{[:packet 23] [:packet 29]} (qualify bad))))
        (doseq [bad [(update-in all (reports browser) dissoc :pending-reload)
                     (update-in all (reports browser) dissoc :unresolved-reload)
                     (assoc-in all (into (reports browser) [:browser :selected-reader-continuity]) :unobserved)
                     (assoc-in all (into (reports browser) [:unresolved-reload :original-command]) :unobserved)
                     (update-in all (into framework-report [:scenarios :ended])
                                #(vec (remove #{:continuity-restore-failure-is-local-and-later-refresh-recovers-test} %)))]]
          (is (= #{} (qualify bad)))))
      (let [path (conj (reports browser) :pure-adapter)
            report (tests :reviewed-pure-browser-adapter-v1 (floors/required-test-ids :reviewed-pure-browser-adapter-v1))
            settlement-report (tests :reviewed-browser-settlement-v1 (floors/required-test-ids :reviewed-browser-settlement-v1))
            all (-> assessment (assoc-in path report)
                    (assoc-in (conj (reports browser) :optimistic-settlement) settlement-report)
                    (assoc-in [:requirements :required-evidence] #{[:packet 22] [:packet 23] [:packet 24] [:packet 29]}))
            id (first (sort (floors/required-test-ids :reviewed-pure-browser-adapter-v1)))]
        (is (= 83 (count (floors/required-test-ids :reviewed-pure-browser-adapter-v1))))
        (is (floors/complete-report? :reviewed-pure-browser-adapter-v1 report binding))
        (is (= (:tests settlement-report) (select-keys (:tests report) (floors/required-test-ids :reviewed-browser-settlement-v1))))
        (is (= #{[:packet 22] [:packet 23] [:packet 24] [:packet 29]} (qualify all)))
        (is (= #{[:packet 22]} (qualify (assoc-in all [:requirements :required-evidence] #{[:packet 22]}))))
        (is (= #{[:packet 22] [:packet 23] [:packet 24]} (qualify (assoc-in all (marker recovery) []))))
        (is (= #{[:packet 22] [:packet 23] [:packet 29]}
               (qualify (update-in all (reports browser) dissoc :optimistic-settlement))))
        (doseq [bad [(update-in all (reports browser) dissoc :pure-adapter)
                     (assoc-in all (conj path :scope) :wrong-scope)
                     (assoc-in all (conj path :run-fingerprint) "foreign")
                     (update-in all (conj path :tests) dissoc id)
                     (update-in all (conj path :tests) #(assoc (dissoc % id) "substitute" (get % id)))
                     (assoc-in all (into path [:tests id :pass]) 0)
                     (assoc-in all (into path [:tests id :fail]) 1)
                     (assoc-in all (into path [:tests id :error]) 1)]]
          (is (= #{[:packet 23] [:packet 24] [:packet 29]} (qualify bad))))
        (doseq [bad [(assoc-in all (marker framework) [])
                     (assoc-in all (into (reports browser) [:browser :wrong-target]) :unobserved)]]
          (is (= #{} (qualify bad))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify all)))))
      (let [id portable/job-id
            rows (zipmap (readers/test-ids (portable-job/role-test-inventory))
                         (repeat {:test 1 :pass 1 :fail 0 :error 0}))
            report {:scope :reviewed-role-local-execution-v1 :run-fingerprint "convergence-run"
                    :hosts #{:jvm :node} :corpus-counts role/corpus-counts
                    :correspondence :equal-portable-observations :jvm-tests rows :node-tests rows}
            offered (update (#'fixtures/synthetic-reports {:binding binding} id) :portable
                            assoc :jvm-summary {:test 1 :pass 1 :fail 0 :error 0}
                                  :node-summary {:test 1 :pass 1 :fail 0 :error 0} :role-execution report)
            path (into (reports id) [:portable :role-execution])
            test-id (first (sort (keys rows)))
            all (-> assessment
                    (assoc-in (marker id) [{:binding binding :job-id id :reports offered}])
                    (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})
                    (update-in (conj combined :required-supplement-jobs) conj id)
                    (assoc-in [:requirements :required-evidence] #{[:packet 5] [:packet 21] [:packet 23]}))]
        (is (= 166 (count rows)))
        (is (role/complete-report? report binding))
        (is (= #{[:packet 5] [:packet 21] [:packet 23]} (qualify all)))
        (is (= #{[:packet 21]} (qualify (assoc-in all [:requirements :required-evidence] #{[:packet 21]}))))
        (doseq [bad [(assoc-in all (conj path :run-fingerprint) "foreign")
                     (assoc-in all (conj path :hosts) #{:jvm})
                     (assoc-in all (into path [:corpus-counts :action]) 255)
                     (assoc-in all (conj path :correspondence) :unmatched)
                     (update-in all (conj path :node-tests) dissoc test-id)
                     (update-in all (conj path :jvm-tests) #(assoc (dissoc % test-id) "substitute" (get % test-id)))
                     (assoc-in all (into path [:node-tests test-id :fail]) 1)
                     (assoc-in all (into (reports id) [:build-inputs :run-fingerprint]) "foreign")]]
          (is (= #{[:packet 5] [:packet 23]} (qualify bad))))
        (is (= #{[:packet 5]} (qualify (assoc-in all (marker framework) []))))
        (is (= #{[:packet 23]} (qualify (assoc-in all (marker id) []))))
        (let [orders :operational-job/claim-orders
              source-id (:operational-source-fingerprint binding)
              duty [:source-duty role-source/duty]
              floor (requirements/describe!)
              source-report (role-source/observe! binding)
              original-tests (fn [scope ids] {:scope scope :source-fingerprint source-id
                                               :tests (zipmap ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))})
              order-report (assoc (get-in original [:jobs orders :reports])
                                  :construction (original-tests :reviewed-public-operation-construction-v1 construction/required-test-ids)
                                  :choreo (original-tests :reviewed-global-choreo-admission-v1 choreo/required-test-ids)
                                  :role-source source-report)
              full (-> all
                       (assoc-in (marker orders) [{:binding binding :job-id orders :reports order-report}])
                       (assoc-in (receipt orders) {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})
                       (update-in (conj combined :required-supplement-jobs) conj orders)
                       (assoc-in (conj (reports browser) :pure-adapter)
                                 (tests :reviewed-pure-browser-adapter-v1 (floors/required-test-ids :reviewed-pure-browser-adapter-v1)))
                       (assoc-in (conj (reports claim) :request-authority)
                                 (tests :reviewed-request-authority-v1 (floors/required-test-ids :reviewed-request-authority-v1)))
                       (assoc :requirements (assoc floor :required-evidence #{[:packet 19] [:packet 21] duty}))
                       (assoc-in [:candidate-evidence :source-inventory-evidence]
                                 {:status :description-matched :fingerprint source-id :missing #{} :unexpected #{} :mismatched #{}}))
              source-path (conj (reports orders) :role-source)]
          (is (role-source/original-duty? floor))
          (is (role-source/matches? binding source-report))
          (with-redefs [run/managed-execution-matched? (constantly true)]
            (is (= #{[:packet 19] [:packet 21] duty} (qualify full)))
            (is (= #{duty} (qualify (assoc-in full [:requirements :required-evidence] #{duty}))))
            (doseq [bad [(update-in full (reports orders) dissoc :role-source)
                         (assoc-in full (conj source-path :run-fingerprint) "foreign")
                         (assoc-in full (conj source-path :source-fingerprint) "foreign")
                         (update-in full (into source-path [:inventory :commands]) dissoc :slot/release)
                         (update-in full (into source-path [:inventory :commands :request/claim :entry :browser]) disj :observed-basis)
                         (assoc-in full (into source-path [:inventory :commands :slot/reserve :execute :role]) :browser)
                         (update-in full (into source-path [:inventory :recovery :authoritatively-known]) disj :gesso.live.optimistic/authoritative-basis)
                         (assoc-in full (into source-path [:inventory :recovery :policy :commit-unknown :mode-owner]) :browser)
                         (assoc-in full (into source-path [:inventory :acquisition :claim :scope]) "foreign")
                         (update-in full [:requirements :source-duty-consumers role-source/duty] pop)
                         (update-in full [:requirements :source-duties] dissoc role-source/duty)
                         (update-in full (reports orders) dissoc :choreo)
                         (update-in full (into (reports id) [:portable]) dissoc :role-execution)
                         (update-in full (reports browser) dissoc :pure-adapter)
                         (assoc-in full (into (reports recovery) [:recovery :origin :run-fingerprint]) "foreign")
                         (update-in full (reports claim) dissoc :request-authority)
                         (update-in full (reports claim) dissoc :live-acquisition)
                         (assoc-in full (marker framework) [])
                         (assoc-in full (conj (receipt orders) :receipt-status) :failed)]]
              (is (not (contains? (qualify bad) duty))))
            (with-redefs [run/managed-execution-matched? (constantly false)]
              (is (= #{[:packet 19] [:packet 21]} (qualify full))))
            (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
              (is (= #{} (qualify full))))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify all)))))
      (let [lifecycle :operational-job/writer-isolation-lifecycle
            node portable/job-id
            host-report {:origins (providers/observe! binding :host)
                         :tests (zipmap providers/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
            compiler (providers/expected-report binding :compiler)
            add-compiler (fn [report]
                           (let [snapshot (update-in (get-in report [:build-inputs :snapshot]) [:source :classpath]
                                                     conj [[:external "/fixture/cljs.jar"]
                                                           [:file {:size 1 :sha256 (get-in compiler [:artifacts :cljs 2])}]])
                                 artifacts (get-in report [:build-inputs :artifacts])]
                             (assoc report :compiler-provider compiler
                                    :build-inputs (assoc (inputs/report! snapshot snapshot artifacts artifacts)
                                                         :run-fingerprint (:run-fingerprint binding)))))
            lifecycle-offered (assoc (get-in original [:jobs lifecycle :reports])
                                     :provider-profile host-report)
            node-offered (add-compiler (#'fixtures/synthetic-reports {:binding binding} node))
            aleph-path [:gates control :observation :facts :provider-profile]
            current-profile (assoc-in profile aleph-path (*aleph-provider-observer* binding :aleph))
            with-jobs (reduce (fn [a [id report]]
                                (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports report}])
                                    (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed :observation-report :matched})
                                    (update-in (conj combined :required-supplement-jobs) conj id)))
                              assessment [[lifecycle lifecycle-offered] [node node-offered]])
            all (-> with-jobs (update-in (reports browser) add-compiler)
                    (assoc-in [:candidate-evidence :profile] current-profile)
                    (assoc-in [:candidate-evidence :collected-attempt :gate-report] current-profile)
                    (assoc-in [:requirements :required-evidence] #{[:packet 8] [:packet 9] [:packet 23]}))
            change-aleph (fn [f] (-> all (update-in (into [:candidate-evidence :profile] aleph-path) f)
                                    (update-in (into [:candidate-evidence :collected-attempt :gate-report] aleph-path) f)))
            path (conj (reports lifecycle) :provider-profile)
            test-id (first (sort providers/required-test-ids))]
        (is (= 7 (count providers/required-test-ids)))
        (is (providers/complete-host-report? binding host-report))
        (is (= #{[:packet 8] [:packet 23]} (qualify all)))
        (is (= #{[:packet 8] [:packet 9] [:packet 23]}
               (qualify (assoc-in all (conj (reports lifecycle) :host-lifecycle)
                                 (tests :reviewed-host-lifecycle-v1 (floors/required-test-ids :reviewed-host-lifecycle-v1))))))
        (let [resolve-jar @#'providers/jar-origin!
              wrong-jar (resolve-jar "com/biffweb/core.clj")]
          ;; Keep the exact retained reports. Only the admitting JVM's
          ;; selected XTDB resource resolution is substituted in these probes.
          (with-redefs-fn {#'providers/jar-origin!
                           (fn [resource]
                             (if (= "xtdb/node.clj" resource) wrong-jar
                                 (resolve-jar resource)))}
            #(is (= #{[:packet 23]} (qualify all))))
          (with-redefs-fn {#'providers/jar-origin!
                           (fn [resource]
                             (if (= "xtdb/node.clj" resource)
                               (throw (ex-info "Missing provider." {:reason :ambiguous-resource :count 0}))
                               (resolve-jar resource)))}
            #(is (= #{[:packet 23]} (qualify all)))))
        (doseq [bad [(update-in all (reports lifecycle) dissoc :provider-profile)
                     (update-in all (conj path :origins) dissoc :source-adapter)
                     (assoc-in all (into path [:origins :scope]) :reviewed-local-provider-origins-v1)
                     (assoc-in all (into path [:origins :source-adapter :deps-sha256]) "foreign")
                     (update-in all (into path [:origins :artifacts]) dissoc :xtdb-api)
                     (assoc-in all (into path [:origins :run-fingerprint]) "foreign")
                     (assoc-in all (into path [:origins :java-feature]) 26)
                     (assoc-in all (into path [:origins :artifacts :biff-core 0]) "foreign")
                     (assoc-in all (into path [:origins :artifacts :xtdb-core 2]) "foreign")
                     (update-in all (conj path :tests) dissoc test-id)
                     (assoc-in all (into path [:tests test-id :error]) 1)
                     (change-aleph (constantly nil))
                     (change-aleph #(dissoc % :source-adapter))
                     (change-aleph #(assoc-in % [:source-adapter :resources "com/biffweb/xtdb.clj"] "foreign"))
                     (change-aleph #(update % :artifacts dissoc :xtdb-core))
                     (change-aleph #(assoc-in % [:artifacts :xtdb-core 2] "foreign"))
                     (change-aleph #(assoc-in % [:artifacts :aleph 2] "foreign"))
                     (change-aleph #(assoc % :run-fingerprint "foreign"))
                     (update-in all (reports browser) dissoc :compiler-provider)
                     (update-in all (reports node) dissoc :compiler-provider)
                     (assoc-in all (into (reports node) [:compiler-provider :run-fingerprint]) "foreign")
                     (assoc-in all (marker node) [])
                     (assoc-in all (marker lifecycle) [])]]
          (is (= #{[:packet 23]} (qualify bad))))
        ;; A conflicting gate report also invalidates browser evidence.
        (is (= #{} (qualify (assoc-in all (into [:candidate-evidence :profile] aleph-path) nil))))
        (let [report (get-in all (reports node))
              snapshot (get-in report [:build-inputs :snapshot])
              artifacts (get-in report [:build-inputs :artifacts])
              replace-classpath (fn [f] (let [changed (update-in snapshot [:source :classpath] f)]
                                         (assoc report :build-inputs
                                                (assoc (inputs/report! changed changed artifacts artifacts)
                                                       :run-fingerprint (:run-fingerprint binding)))))]
          (doseq [bad [(replace-classpath pop) (replace-classpath #(conj % (peek %)))]]
            (is (= #{[:packet 23]} (qualify (assoc-in all (reports node) bad))))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify all)))))
      (let [orders :operational-job/claim-orders
            lifecycle :operational-job/writer-isolation-lifecycle
            source-id (:operational-source-fingerprint binding)
            order-report (-> (get-in original [:jobs orders :reports])
                             (update :helper-1 #'publication-fixtures/audited-order)
                             (update :helper-2 #'publication-fixtures/audited-order)
                             (assoc :construction {:scope :reviewed-public-operation-construction-v1
                                                   :source-fingerprint source-id
                                                   :tests (zipmap construction/required-test-ids
                                                                  (repeat {:test 1 :pass 1 :fail 0 :error 0}))}))
            all (-> (reduce (fn [a [id report]]
                              (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports report}])
                                  (assoc-in (receipt id) {:correlation :correlated-exit :receipt-status :passed
                                                         :observation-report :matched})
                                  (update-in (conj combined :required-supplement-jobs) conj id)))
                            assessment [[orders order-report] [lifecycle (get-in original [:jobs lifecycle :reports])]])
                    (assoc-in (conj (reports claim) :request-authority)
                              (tests :reviewed-request-authority-v1 (floors/required-test-ids :reviewed-request-authority-v1)))
                    (assoc-in (conj (reports claim) :installed-adoption)
                              (tests :reviewed-installed-adoption-v1 (floors/required-test-ids :reviewed-installed-adoption-v1)))
                    (assoc-in [:requirements :source-inventory-fingerprint] source-id)
                    (assoc-in [:candidate-evidence :source-inventory-evidence]
                              {:status :description-matched :fingerprint source-id
                               :missing #{} :unexpected #{} :mismatched #{}})
                    (assoc-in [:requirements :required-evidence] #{[:packet 34] [:packet 35]}))]
        (is (= #{[:packet 34]} (qualify all)))
        (doseq [id (conj ids orders lifecycle)]
          (is (= #{} (qualify (assoc-in all (marker id) []))))
          (is (= #{} (qualify (assoc-in all (conj (receipt id) :receipt-status) :failed)))))
        (doseq [bad [(assoc-in all (marker framework) [])
                     (assoc-in all (into execution [:receipt :exit-code]) 1)
                     (update-in all (reports orders) dissoc :construction)
                     (update-in all (reports claim) dissoc :installed-adoption)
                     (update-in all (reports claim) dissoc :request-authority)
                     (assoc-in all (into (reports orders) [:helper-1 :publication-history :steps 0 :recorded-envelope]) :unmatched)
                     (update-in all (reports claim) dissoc :commit-publication)
                     (update-in all (reports claim) dissoc :live-acquisition)
                     (update-in all (reports recovery) dissoc :worker-recovery)
                     (assoc-in all (into (reports recovery) [:recovery :origin :run-fingerprint]) "foreign")
                     (assoc-in all (into (reports browser) [:reservation-browser :reader-write]) :accepted)
                     (assoc-in all (into (reports browser) [:reservation-browser :reader-adoption]) :unobserved)
                     (assoc-in all (into (reports browser) [:reservation-browser :originating-intents]) :unmatched)
                     (assoc-in all (into (reports browser) [:reservation-browser :artifact :digest]) "foreign")
                     (update-in all (reports browser) dissoc :pending-reload)
                     (update-in all (reports browser) dissoc :unresolved-reload)
                     (assoc-in all (into (reports browser) [:browser :wrong-target]) :accepted)
                     (assoc-in all [:candidate-evidence :source-inventory-evidence :missing] #{:route})
                     (assoc-in all [:requirements :required-evidence] #{[:packet 35]})]]
          (is (= #{} (qualify bad))))
        (is (= #{[:packet 23]} (qualify (-> all
                                          (assoc-in [:requirements :required-evidence] #{[:packet 23] [:packet 34]})
                                          (update-in (reports orders) dissoc :construction)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify all)))))
      (let [path (conj (reports claim) :operating-envelope)
            aleph-path [:gates control :observation :facts]
            reference {:scope :reviewed-reference-envelope-v1 :run-fingerprint (:run-fingerprint binding)
                       :limits envelope/limits :elapsed-ms 180000 :peak-rss-kib 3145728 :exit-code 0
                       :java-feature 25 :os "Linux" :timezone "America/Los_Angeles"
                       :tests (zipmap envelope/reference-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
            facts {:provider-profile (providers/expected-report binding :aleph)
                   :operating-envelope (tests :reviewed-aleph-envelope-v1 envelope/aleph-test-ids)}
            all (-> assessment (assoc-in path reference)
                    (assoc-in (into [:candidate-evidence :profile] aleph-path) facts)
                    (assoc-in (into [:candidate-evidence :collected-attempt :gate-report] aleph-path) facts))
            alter-aleph (fn [f] (-> all
                                   (update-in (into [:candidate-evidence :profile] aleph-path) f)
                                   (update-in (into [:candidate-evidence :collected-attempt :gate-report] aleph-path) f)))
            id (first (sort envelope/reference-test-ids))
            aid (first (sort envelope/aleph-test-ids))]
        (is (= 10 (count envelope/reference-test-ids)))
        (is (= 3 (count envelope/aleph-test-ids)))
        (is (= #{[:packet 29] [:packet 60]} (qualify all)))
        (is (= #{[:packet 60]} (qualify (assoc-in all [:requirements :required-evidence] #{[:packet 60]}))))
        (doseq [bad [(update-in all (reports claim) dissoc :operating-envelope)
                     (assoc-in all (conj path :scope) :foreign)
                     (assoc-in all (conj path :run-fingerprint) "foreign")
                     (assoc-in all (into path [:limits :wall-ms]) 180001)
                     (assoc-in all (conj path :elapsed-ms) 180001)
                     (assoc-in all (conj path :elapsed-ms) 0)
                     (assoc-in all (conj path :peak-rss-kib) 3145729)
                     (assoc-in all (conj path :peak-rss-kib) 0)
                     (assoc-in all (conj path :exit-code) 1)
                     (assoc-in all (conj path :java-feature) 26)
                     (assoc-in all (conj path :os) "foreign")
                     (assoc-in all (conj path :timezone) "UTC")
                     (update-in all (conj path :tests) dissoc id)
                     (assoc-in all (into path [:tests id :fail]) 1)
                     (alter-aleph #(dissoc % :provider-profile))
                     (alter-aleph #(dissoc % :operating-envelope))
                     (alter-aleph #(assoc-in % [:operating-envelope :run-fingerprint] "foreign"))
                     (alter-aleph #(update-in % [:operating-envelope :tests] dissoc aid))
                     (alter-aleph #(assoc-in % [:operating-envelope :tests aid :error] 1))]]
          (is (= #{[:packet 29]} (qualify bad))))
        (doseq [bad [(update-in all (reports recovery) dissoc :worker-recovery)
                     (update-in all (reports claim) dissoc :live-acquisition)
                     (assoc-in all (marker reservation) [])
                     (assoc-in all (conj (receipt claim) :receipt-status) :failed)]]
          (is (= #{} (qualify bad))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify all)))))
      (doseq [id ids]
        (is (= #{} (qualify (assoc-in assessment (marker id) []))))
        (is (= #{} (qualify (assoc-in assessment (conj (receipt id) :receipt-status) :failed)))))
      (doseq [bad [(assoc-in assessment (marker framework) [])
                   (update-in assessment (marker framework) conj framework-row)
                   (assoc-in assessment (into (marker framework) [0 :binding]) {:run-fingerprint "foreign"})
                   (assoc-in assessment (conj execution :status) :missing-observation)
                   (assoc-in assessment (into execution [:receipt :exit-code]) 1)
                   (assoc-in assessment (into execution [:observation :binding]) {:run-fingerprint "foreign"})
                   (assoc-in assessment (into combined [:claim-job-blockers framework]) :failed)
                   (assoc-in assessment (conj combined :browser-join :status) :blocked)
                   (update-in assessment (into framework-report [:scenarios :ended]) pop)
                   (assoc-in assessment (into framework-report [:summary :fail]) 1)
                   (assoc-in assessment (into framework-report [:responses "/assets/gesso-live.js" :status]) 404)
                   (update-in assessment (reports browser) dissoc :reservation-browser)
                   (update-in assessment (reports claim) dissoc :reconnect)
                   (update-in assessment (reports claim) dissoc :commit-publication)
                   (update-in assessment (reports recovery) dissoc :worker-recovery)]]
        (is (= #{} (qualify bad)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment)))
      (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{[:packet 23]})))))))
