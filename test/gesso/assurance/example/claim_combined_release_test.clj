(ns gesso.assurance.example.claim-combined-release-test
  "Independent JVM job for the combined Operational release diagnostic."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.operational-acceptance-jobs :as operational-jobs]
            [gesso.assurance.operational-release-requirements :as release-requirements]
            [gesso.assurance.operational-execution-plan-test :as operational-fixture]
            [gesso.assurance.operational-job-observation :as operational-observation]
            [gesso.assurance.subject :as subject]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]))

(defn- check-incomplete-native! [root r input options]
  ;; Synthetic stopped basket, not a native execution. Every other
  ;; selected job has a passing receipt and correlated wrapper exit.
  (let [id :operational-job/claim-browser
        shard-id "operational-job-claim-browser"
        selected? #(= shard-id (:id %))
        incomplete (-> input
                       (update :receipts #(into [] (remove selected?) %))
                       (update :exit-markers dissoc shard-id)
                       (update :operational-markers dissoc shard-id)
                       (assoc-in [:supervisor-report :overall] :incomplete)
                       (update-in [:supervisor-report :jobs]
                                  #(mapv (fn [row] (if (selected? row)
                                                     (assoc (select-keys row [:id :runtime])
                                                            :status :claimed-without-result)
                                                     row)) %)))
        attempt (run/evaluate-collected-attempt! r root incomplete)
        report (release-evidence/assess-activation! root r attempt options)
        combined (get-in report [:candidate-evidence :execution-summary :combined-selected])
        row (get-in combined [:job-dispositions id])]
    (is (= :blocked (:status report) (:status combined)))
    (is (= :operational-execution-blocked
           (get-in report [:candidate-evidence :blockers :profile])))
    (is (= 18 (count (:job-dispositions combined))))
    (is (contains? (:boundary-blockers combined) :incomplete-supervised-execution))
    (is (= (:supervisor-report incomplete)
           (get-in attempt [:attempt-input :supervisor-report])))
    (is (= {:selected? true :supervisor-status :claimed-without-result
            :receipt-status :missing :exit-code nil
            :wrapper-status :missing-receipt :observation-status :unobserved}
           row))
    (is (= :incomplete-execution (get-in combined [:supplement-job-blockers id])))
    (is (= :blocked (get-in report [:release-evaluation :decisions :candidate :status])))
    (doseq [phase [:installation :activation :completion]]
      (is (= :not-examined (get-in report [:release-evaluation :decisions phase :status]))))
    (is (= :none (:release-authority report) (:runtime-effect-permission report)))
    (is (= :not-issued (:certificate report)))
    (is (= :inconsistent-successful-report
           (:reason (fixture/error-data
                     #(run/evaluate-collected-attempt!
                       r root (assoc-in incomplete [:supervisor-report :overall] :pass))))))))

(defn- with-combined-attempt! [root options check!]
  ;; Real release entry and attempt reconstruction, synthetic stopped
  ;; basket and control matches. Neither can establish managed execution
  ;; or the independent release qualification of the complete O scope.
  (let [r (run/bind-checkout!
           (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                               :observers (zipmap jobs/required-lanes (repeat {:status :available}))
                               :selected-operational-job-ids operational-jobs/required-job-ids})
           run-fixture/run-id root)
        inventory (#'run/expected-inventory r root)
        m (assoc inventory :format :shard/jobs :version 1
                  :inventory-sha256 (#'run/inventory-sha256 inventory))
        receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
        shard-id #(str (namespace %) "-" (name %))
        markers (into {} (map (fn [id] [(shard-id id) [(operational-observation/observation
                                                        {:binding (:binding r) :job-id id} id
                                                        (#'operational-fixture/synthetic-reports r id))]]))
                      operational-jobs/required-job-ids)
        input {:manifest m :receipts receipts
               :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
               :control-markers {} :operational-markers (assoc markers (shard-id :claim-job/browser-framework) [(operational-fixture/synthetic-framework-marker r)])
               :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                   :overall :pass :unpublished [] :jobs receipts}
               :collection-boundary {:origin :rechecked :workspace :rechecked
                                     :worker-termination :trusted-stopped-run-premise}}
        evaluate controls/evaluate!
        matching (fn [& args]
                   (update (apply evaluate args) :controls
                           #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) %)))
        fail (fn [& _] (throw (AssertionError. "unexpected release probe")))]
    (with-redefs [controls/evaluate! matching boot/probe-installation! fail
                  boot/probe-activation! fail boot/probe-completion! fail]
      (check! root r input options))))

(defn- check-combined-release! [root r input options]
  (let [shard-id #(str (namespace %) "-" (name %))
        reservation-id :operational-job/reservation-installed
        reservation-path [:operational-markers (shard-id reservation-id) 0 :reports :lifecycle]
        ;; Reuse the old two-role report under a CURRENT binding and a
        ;; correlated successful receipt. This must fail on report content,
        ;; not merely an obsolete run fingerprint.
        partial (update-in input reservation-path select-keys [:writer :acquisition])
        original-path [:selection :operational-supplement :original]
        original (get-in r (into [:plan] original-path))
        reduced (update-in original [:jobs reservation-id :reports :lifecycle]
                           select-keys [:writer :acquisition])
        fingerprint (fn [id interface]
                      (:fingerprint (subject/describe-subject
                                      {:kind :application :id id :interface interface})))
        reduced (assoc reduced :fingerprint
                       (fingerprint :operational-profile/selected-jobs-v1 (dissoc reduced :fingerprint)))
        old-plan (assoc-in (dissoc (:plan r) :plan-fingerprint) original-path reduced)
        old-plan (assoc old-plan :plan-fingerprint (fingerprint profile/profile-id old-plan))
        old-binding (assoc (dissoc (:binding r) :run-fingerprint)
                           :plan-fingerprint (:plan-fingerprint old-plan)
                           :operational-job-fingerprint (:fingerprint reduced))
        old-run (assoc r :plan old-plan :binding
                       (assoc old-binding :run-fingerprint (run/binding-fingerprint old-binding)))]
      (is (not= (:fingerprint original) (:fingerprint reduced)))
      (is (= (:required-job-ids (get-in r [:plan :selection]))
             (get-in old-plan [:selection :required-job-ids])))
      (is (= (set (keys (:jobs original))) (set (keys (:jobs reduced)))))
      (is (= :stale-or-altered-plan
             (:reason (fixture/error-data #(release-evidence/assess! root old-run nil options)))))
      (doseq [[in expected selected-status fixture-status]
              [[input :operational-release-qualification-required :selected-checks-passed-only :matched-historical-fixture]
               [(update input :operational-markers dissoc (shard-id :operational-job/reservation-installed))
                :operational-execution-blocked :blocked :unobserved]
               [partial :operational-execution-blocked :blocked :mismatched]]]
        (let [attempt (run/evaluate-collected-attempt! r root in)
              report (release-evidence/assess! root r attempt options)
              candidate (:candidate-evidence report)
              combined (get-in candidate [:execution-summary :combined-selected])
              diagnostic (:reservation-acceptance-evidence report)]
          (is (= fixture-status (:status diagnostic)))
          (is (= reservation-id (:job-id diagnostic)))
          (is (= :historical-installed-fixture-only (:scope diagnostic)))
          (is (= (get-in r [:binding :run-fingerprint]) (:run-fingerprint diagnostic)))
          (is (= :not-qualified (:current-deployment diagnostic)))
          (is (= :not-performed (:live-scope-match diagnostic) (:qualification diagnostic)))
          (is (= :none (:release-authority diagnostic) (:runtime-effect-permission diagnostic)))
          (is (= :blocked (:status candidate) (:status report)))
          (is (= expected (get-in candidate [:blockers :profile])))
          (is (= selected-status (:status combined)))
          (is (= 18 (count (:job-dispositions combined))))
          (is (= 12 (count (:unqualified-capabilities combined))))
          (is (= :blocked (get-in candidate [:execution-summary :strict-status])))
          (is (= :incomplete (get-in report [:release-evaluation :decisions :candidate :rows :release-check/current-profile-candidate :status])))
          (is (= :not-examined (get-in report [:release-evaluation :decisions :installation :status])))
          (is (= :none (:release-authority report)))
          (is (= :not-issued (:certificate report)))
          (if (= :blocked selected-status)
            (do
              (is (= fixture-status (get-in combined [:supplement-job-blockers reservation-id])))
              (is (= :not-examined (get-in report [:release-evaluation :decisions :activation :status]))))
            (do
              (is (empty? (:supplement-job-blockers combined)))
              (is (= report (release-evidence/assess-installation! root r attempt options)))
              (is (= report (release-evidence/assess-activation! root r attempt options)))
              (is (= report (release-evidence/assess-completion! root r attempt options {})))))))))

(defn- with-current-candidate! [check!]
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           admission (induction/build-inductive-mapped-admission! mapped)
           path (fixture/child-path dir "claim.js")
           options {:executor (fn [_] (throw (AssertionError. "unexpected execution")))
                    :principal-fn (constantly fixture/trusted-principal)
                    :may-read? (constantly true) :may-claim? (constantly true)
                    :csrf-for (constantly "token") :mapped-source mapped
                    :admission admission :artifact-path path}
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))]
       (git! "init" "-q")
       (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n/.ygg/\n")
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (spit path "/* original */")
       (build/record-generated-artifact! browser path)
       (with-combined-attempt! root options check!)))))

(deftest combined-release-requires-current-reservation-acceptance
  (with-current-candidate! check-combined-release!))

(deftest combined-release-refuses-unfinished-native-browser-job
  (with-current-candidate! check-incomplete-native!))

(deftest operational-admission-retains-independent-original-duties
  (with-current-candidate!
    (fn [root r input options]
      (let [attempt (run/evaluate-collected-attempt! r root input)
            floor (release-requirements/describe!)
            packet [:packet 60]
            duty [:source-duty :claim-deployment]
            ;; References are deliberately synthetic, never qualified evidence.
            complete (zipmap (:required-evidence floor) (repeat "fixture-reference"))
            assess #(release-evidence/assess-operational-admission! root r attempt options %)
            result (assess (dissoc complete packet duty))]
        (is (= #{1 3 5 8 9 10 11 12 14 15 17 19 21 22 23 24 26 27 28 29 30 31
                 34 35 36 37 38 39 59 60 61 62} (set (keys (:packets floor)))))
        (is (= 8 (count (:source-duties floor))))
        (is (= 5 (count (:writer-premises floor))))
        (is (= 45 (count (:required-evidence floor))))
        (is (= 11 (count (:required-strict-jobs floor))))
        (is (= 7 (count (:required-supplement-jobs floor))))
        (is (= 21 (count (:required-controls floor))))
        (is (= #{:candidate :installation :activation :completion}
               (set (keys (:selected-phase-gates floor)))))
        (is (= :operational/envelope (get-in floor [:packets 60 :capability])))
        (is (= :operational-envelope (get-in floor [:packets 60 :boundary])))
        (is (= :original-deployment-owned-principal-policy-and-initializer
               (get-in floor [:source-duties :claim-deployment :missing])))
        (is (= floor (:requirements result)))
        ;; Independent qualification consumes the actual reconstructed attempt.
        (let [candidate (:candidate-evidence result)]
          (is (= attempt (:collected-attempt candidate)))
          (is (= (:binding r) (:binding candidate)))
          (is (= (:gate-report attempt) (:profile candidate)))
          (is (= (:execution-summary attempt) (:execution-summary candidate)))
          (is (= :not-performed (:qualification candidate)))
          (is (= :none (:release-authority candidate))))
        ;; The current selected consumers include the source-owned initial
        ;; Reservation page and its shared managed content boundary. They
        ;; remain locators on open original duties, not qualification evidence.
        (doseq [[id expected] [[:rendered-surfaces
                                #{'gesso.assurance.example.reservation-view/page-response
                                  'gesso.live.outbox.managed-html/admit-content!}]
                               [:reservation-deployment
                                #{'gesso.assurance.example.reservation-view/page-response}]]]
          (let [locators (set (get-in floor [:source-duty-consumers id]))
                disposition (get-in result [:source-duty-dispositions id])]
            (is (every? locators expected))
            (is (every? #(var? (requiring-resolve %)) expected))
            (is (= locators (set (:selected-consumers disposition))))
            (is (= :open (:qualification disposition)))))
        (is (= (:binding r) (:binding result)))
        (is (= :blocked (:selected-candidate-status result)))
        (is (= #{packet duty} (:missing result)
               (get-in result [:blockers :missing-original-duties])))
        (is (= 43 (count (:unverified result))))
        (let [restored (assess complete)]
          (is (= floor (:requirements restored)))
          (is (empty? (:missing restored)))
          (is (= (:required-evidence floor) (:unverified restored)))
          (doseq [report [result restored]]
            (is (= :blocked (:status report)))
            (is (= :independent-evidence-not-verified (get-in report [:blockers :qualification])))
            (is (= :not-issued (:candidate-admission report) (:certificate report)))
            (is (= :none (:release-authority report)))))))))

(deftest operational-admission-binds-collected-observations-to-candidate
  (with-current-candidate!
    (fn [root r input options]
      (let [attempt (run/evaluate-collected-attempt! r root input)
            marker (get-in input [:operational-markers "operational-job-claim-orders" 0])
            origin (.getCanonicalPath (io/file root))
            row {:origin origin :observation marker}
            foreign-run (run/bind-checkout! (:plan r) "89e10a2b-f156-4667-a219-0eb78dd297fb" root)
            submitted {[:packet 11] row
                       [:packet 19] (assoc row :origin (str origin "/foreign"))
                       [:packet 30] (assoc-in row [:observation :binding :revision] "foreign")
                       [:packet 10] (assoc-in row [:observation :binding :application-id] :example/foreign)
                       [:packet 14] (assoc-in row [:observation :binding :artifact-binding :path] "foreign.js")
                       [:packet 15] (assoc-in row [:observation :binding] (:binding foreign-run))
                       [:packet 12] (assoc-in row [:observation :reports] {})
                       [:packet 60] row
                       [:source-duty :claim-deployment] row
                       [:packet 17] "reference-only"}
            report (release-evidence/assess-operational-admission! root r attempt options submitted)
            dispositions (:observation-dispositions report)]
        (is (= :operational-job/claim-orders (:job-id marker)))
        (is (= (:binding r) (:binding marker) (:binding report)))
        (is (= origin (:origin report)))
        (is (= {[:packet 11] :current-selected-observation
                [:packet 19] :wrong-origin
                [:packet 30] :wrong-candidate-binding
                [:packet 10] :wrong-candidate-binding
                [:packet 14] :wrong-candidate-binding
                [:packet 15] :wrong-candidate-binding
                [:packet 12] :not-current-observation
                [:packet 60] :unrelated-job
                [:source-duty :claim-deployment] :unrelated-job
                [:packet 17] :reference-only}
               dispositions))
        (is (= (dissoc dispositions [:packet 11] [:packet 17])
               (get-in report [:blockers :evidence-subject-mismatches])))
        (is (= (set (keys submitted)) (:unverified report)))
        (is (= :description-matched (get-in report [:reusable-source-evidence :comparison :status])))
        (is (= :original-source-description-only (get-in report [:reusable-source-evidence :scope])))
        (is (= :not-performed (get-in report [:reusable-source-evidence :qualification])))
        (is (= :blocked (:status report)))
        (is (= :not-issued (:candidate-admission report) (:certificate report)))
        (is (= :none (:release-authority report)))
        ;; A report from this very run may still fail the original job's
        ;; observation contract. Exact marker identity does not repair it.
        (let [shard-id "operational-job-reservation-installed"
              path [:operational-markers shard-id 0]
              incomplete (update-in input (into path [:reports :lifecycle]) select-keys [:writer :acquisition])
              bad-attempt (run/evaluate-collected-attempt! r root incomplete)
              bad (release-evidence/assess-operational-admission!
                   root r bad-attempt options
                   {[:packet 34] {:origin origin :observation (get-in incomplete path)}})]
          (is (= :unmatched-job (get-in bad [:observation-dispositions [:packet 34]])))
          (is (= {[:packet 34] :unmatched-job} (get-in bad [:blockers :evidence-subject-mismatches])))
          (is (= :blocked (:status bad)))
          (is (= :none (:release-authority bad))))))))
