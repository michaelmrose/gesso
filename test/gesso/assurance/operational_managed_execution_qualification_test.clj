(ns gesso.assurance.operational-managed-execution-qualification-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [clojure.walk :as walk]
            [clojure.string :as str]
            [gesso.assurance.example.claim-managed-custody-qualification-test :as signed]
            [gesso.assurance.example.claim-operational :as operational]
            [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-managed-inventory-test :as inventory]
            [gesso.assurance.example.claim-managed-collection-test :as managed-fixture]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.operational-execution-plan-test :as fixtures]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.application-preflight.fixture :as temp]))

(defn- launcher-request! [root current previous stopped]
  (let [dir (io/file root "target/recovery")
        successor (get-in current [:candidate-evidence :collected-attempt])
        write! #(spit (io/file dir %1) (pr-str %2))
        stop (io/file dir "adverse-stopped-at.txt")
        options {:private (Object.)}
        submitted {[:packet 61] "selected"}
        assessment (assoc current :candidate-blockers {:profile :operational-release-qualification-required
                                                       :workspace :not-observed})
        request! #(operational/request-retry-review! root "target/recovery" :policy :host)
        reason #(-> (temp/error-data request!) :reason)]
    (.mkdirs (io/file dir "successor"))
    (doseq [[path value] {"plan.edn" (get-in previous [:run :plan])
                          "run.edn" (:run previous) "adverse-attempt.edn" previous
                          "adverse-recollected.edn" previous "successor/run.edn" (:run successor)
                          "successor/attempt.edn" successor}]
      (write! path value))
    (spit stop (str stopped "\n"))
    ;; Isolate the trusted deployment and current assessment. Exercise the
    ;; real admission precheck, v2 request and prior basket reconstruction.
    (with-redefs [operational/assess-operational!
                  (fn [origin bound attempt policy host]
                    (is (= [root (:run successor) successor :policy :host] [origin bound attempt policy host]))
                    {:options options :submitted submitted :unresolved {}})
                  evidence/assess-operational-admission!
                  (fn [origin bound attempt opts rows]
                    (is (identical? opts options))
                    (is (= [root (:run successor) successor submitted] [origin bound attempt rows]))
                    assessment)]
      (let [request (request!)]
        (is (= request (custody/retry-review-request! current previous stopped)))
        (write! "adverse-recollected.edn" successor)
        (is (= :recovery-pair-mismatch (reason)))
        (write! "adverse-recollected.edn" previous)
        (write! "successor/run.edn" (:run previous))
        (is (= :recovery-pair-mismatch (reason)))
        (write! "successor/run.edn" (:run successor))
        (spit stop "invalid")
        (is (= :invalid-stop-observation (reason)))
        (spit stop stopped)
        (with-redefs [operational/assess-operational! (constantly {:unresolved {[:packet 61] :missing}})]
          (is (= :unresolved-retry-inputs (reason))))
        (let [issue admission/request-managed-retry-custody-review!]
          (with-redefs [admission/request-managed-retry-custody-review!
                        (fn [& args]
                          (let [issued (apply issue args)]
                            (spit stop "2026-11-30T00:03:00Z")
                            issued))]
            (is (= :recovery-pair-changed (reason)))))
        request))))

(defn- check-retry-admission! [root current stopped write! record]
  ;; Keep an unmet writer duty so even the matching signature cannot
  ;; issue a handle. The real issuer decides the two execution packets.
  (let [writer [:writer-premise :gesso.assurance.reference-writer-isolation/lifecycle-isolation]
        assessment (-> current
                       (update-in [:requirements :required-evidence] conj writer)
                       (assoc :candidate-blockers {:profile :operational-release-qualification-required
                                                   :workspace :not-observed}))
        stop (io/file root "target/recovery/adverse-stopped-at.txt")
        refusal #(temp/error-data (fn [] (operational/admit-retry! root "target/recovery" :policy :host)))]
    (spit stop stopped)
    (with-redefs [operational/assess-operational! (constantly {:options {} :submitted {} :unresolved {}})
                  evidence/assess-operational-admission! (constantly assessment)]
      (let [result (refusal)]
        (is (= :qualification-incomplete (:reason result)))
        (is (= :independently-qualified (:workspace-custody result)))
        (is (= #{[:packet 59] [:packet 61]} (:qualified-duties result)))
        (is (= #{} (:prepared-writer-premises result))))
      ;; This instant still falls inside the valid interval. Only exact
      ;; correspondence with the launcher-selected pair distinguishes it.
      (write! (assoc-in record [:retry :stopped-at] "2026-11-30T00:03:00Z"))
      (is (= :matched (:managed-retry (custody/qualify! current))))
      (is (= :retry-subject-mismatch (:custody-refusal (refusal))))
      (write! (-> record (assoc :format :gesso.assurance/managed-custody-decision-v1) (dissoc :retry)))
      (is (= :retry-subject-mismatch (:custody-refusal (refusal))))
      (write! record))))

(defn- check-retry-consumption! [root current write! record]
  ;; Limit the fixture to the two execution packets. Exercise real handle
  ;; issuance and consumption, stopping at the private acquisition boundary.
  (let [assessment (assoc current :candidate-blockers {:profile :operational-release-qualification-required
                                                       :workspace :not-observed})
        issue! #(operational/admit-retry! root "target/recovery" :policy :host)
        install #(temp/error-data (fn [] (admission/install-admitted! %)))
        replacement (assoc-in record [:retry :stopped-at] "2026-11-30T00:03:00Z")
        collect run/collect!
        calls (atom 0)]
    (with-redefs [operational/assess-operational! (constantly {:options {} :submitted {} :unresolved {}})
                  evidence/assess-operational-admission! (constantly assessment)
                  boot/install-private! (fn [& _]
                                          (swap! calls inc)
                                          (throw (ex-info "Test acquisition boundary" {:reason :acquisition-reached})))]
      (doseq [timing [:before-install :during-recollection]]
        (let [handle (issue!)
              before? (= timing :before-install)
              _ (when before? (write! replacement))
              result (with-redefs [run/collect! (if before?
                                                 collect
                                                 (fn [& args]
                                                   (let [attempt (apply collect args)]
                                                     (write! replacement)
                                                     attempt)))]
                       (install handle))]
          (is (= :qualification-incomplete (:reason result)) (str timing))
          (is (= (if before? :retry-subject-mismatch :decision-changed-during-retry)
                 (:custody-refusal result)) (str timing))
          (write! record)
          (is (= :unissued-admission (:reason (install handle))))))
      (is (zero? @calls))
      (is (= :acquisition-reached (:reason (install (issue!)))))
      (is (= 1 @calls)))))

(defn- check-full-floor-admission! [root current record]
  ;; Reconstruct and prepare the real candidate, including the mapped
  ;; deployment options. Only the collected native observations are synthetic.
  (let [attempt (get-in current [:candidate-evidence :collected-attempt])
        bound (:run attempt)
        source (:managed-source attempt)
        floor (requirements/describe!)
        required (:required-evidence floor)
        writers (into #{} (filter #(= :writer-premise (first %))) required)
        duties (reduce disj required writers)
        starts (atom 0)
        deny (fn [& _] (throw (AssertionError. "Unexpected deployment effect")))
        policy {:submission-mode! deny :may-disclose? deny}
        host (zipmap [:principal-fn :may-read? :may-claim? :csrf-for
                      :authorize-request? :observe!] (repeat deny))
        collect run/collect!]
    (is (= 45 (count required)))
    (is (= 40 (count duties)))
    (is (= 5 (count writers)))
    (with-redefs [run/collect! (fn [requested origin basket]
                                (if (= bound requested)
                                  (do (is (= root origin))
                                      (is (= (managed/basket-path root source) basket))
                                      attempt)
                                  (collect requested origin basket)))
                  run/observe-managed-workspaces!
                  (fn [binding managed-source]
                    (is (= (:binding bound) binding))
                    (is (= source managed-source))
                    (:retained-workspaces current))
                  managed/observe-worker-records!
                  (fn [managed-source manifest receipts basket]
                    (is (= source managed-source))
                    (is (= manifest (get-in attempt [:attempt-input :manifest])))
                    (is (= receipts (get-in attempt [:attempt-input :receipts])))
                    (is (= (managed/basket-path root source) basket))
                    (:worker-records current))
                  boot/install-private! (fn [& _]
                                          (swap! starts inc)
                                          (deny))]
      (let [{:keys [options submitted unresolved assessment]}
            (operational/assess-operational! root bound attempt policy host)
            ;; Explicit unverified references exercise the issuer even
            ;; though the launcher correctly stops on unresolved writers.
            offered (merge submitted (zipmap writers (repeat "unverified fixture reference")))
            refuse #(temp/error-data (fn [] (admission/admit-operational!
                                           root bound attempt options % (:retry record))))]
        (is (= duties (set (keys submitted))))
        (is (= writers (set (keys unresolved)) (:missing assessment)))
        (is (= {:claim-deployment 3 :claim-writers 1 :writer-dependencies 1}
               (frequencies (vals unresolved))))
        (is (run/managed-execution-matched? assessment))
        (is (= :description-matched (get-in assessment [:candidate-evidence :source-inventory-evidence :status])))
        (is (= :selected-checks-passed-only (get-in assessment [:candidate-report :status])))
        (is (= :none (:release-authority assessment)))
        (let [blocked (temp/error-data #(operational/admit-retry! root "target/recovery" policy host))]
          (is (= :unresolved-retry-inputs (:reason blocked)))
          (is (= unresolved (:unresolved blocked))))
        (let [missing (refuse (dissoc offered [:packet 61]))]
          (is (= :candidate-incomplete (:reason missing)))
          (is (= #{[:packet 61]} (get-in missing [:assessment :missing]))))
        (let [refusal (refuse offered)]
          (is (= :qualification-incomplete (:reason refusal)))
          (is (= floor (get-in refusal [:assessment :requirements])))
          (is (= #{} (get-in refusal [:assessment :missing])
                     (get-in refusal [:assessment :unexpected])))
          (is (evidence/original-candidate-floor-matched? (:assessment refusal)))
          (is (= :independently-qualified (:workspace-custody refusal)))
          (is (every? (:qualified-duties refusal) [[:packet 59] [:packet 61]]))
          (is (= (reduce disj duties (:qualified-duties refusal)) (:unqualified-duties refusal)))
          ;; No compilation was done for this fixture, so the bound bytes
          ;; and passing receipts cannot satisfy release build correspondence.
          (is (contains? (:unqualified-duties refusal) [:packet 62]))
          (is (= #{} (:prepared-writer-premises refusal)))
          (is (= writers (:unprepared-writer-premises refusal)))
          (is (= :none (get-in refusal [:assessment :release-authority])))))
      (is (zero? @starts)))))

(deftest complete-managed-execution-requires-the-original-single-attempt
  ;; Real checkout binding, managed manifest and collection reconstruction;
  ;; synthetic supervisor, exits, control facts and supplemental observations.
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           path "target/claim.js"
           file (io/file root path)
           _ (.mkdirs (.getParentFile file))
           _ (spit file "/* opaque test-only artifact */")
           _ (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) (str file))
           request {:profile-id profile/profile-id :artifact-path path
                    :observers (zipmap claim-jobs/required-lanes (repeat {:status :available}))
                    :selected-operational-job-ids jobs/required-job-ids}
           r (run/bind-checkout! (selection/freeze! request) fixtures/run-id root)
           binding (:binding r)
           shard-id #(str (namespace %) "-" (name %))
           m (#'fixtures/manifest r)
           declarations (:controls (profile/describe!))
           control-records (for [job (claim-jobs/jobs) id (:controls job)
                                 :let [declaration (declarations id)]]
                             (controls/observation {:binding binding :job-id (:id job)} (:id job) id
                                                   (or (:expected-boundary declaration) :boundary/fixture)
                                                   (if (= :positive (:kind declaration)) :accepted :refused) {}))
           control-map (merge (zipmap (map :id (:jobs m)) (repeat []))
                              (group-by #(shard-id (:job-id %)) control-records))
           supplemental (into {} (for [id jobs/required-job-ids]
                                   [(shard-id id) [(observation/observation {:binding binding :job-id id} id
                                                                           (#'fixtures/synthetic-reports r id))]]))
           standalone {:receipts (mapv #(#'fixtures/receipt m % 0) (:jobs m))
                       :exit-markers (into {} (map (fn [j] [(:id j) [(#'fixtures/marker r j 0)]])) (:jobs m))
                       :control-markers control-map
                       :operational-markers (assoc supplemental (shard-id inputs/framework-job-id) [(fixtures/synthetic-framework-marker r)])
                       :supervisor-report {:format :shard/report :version 1 :overall :pass :unpublished []}
                       :collection-boundary {:origin :rechecked :workspace :not-observed
                                             :worker-termination :trusted-stopped-run-premise}}
           input (#'managed-fixture/managed-input root r 1 standalone)
           real-evaluate controls/evaluate!
           attempt (with-redefs [controls/evaluate!
                                 (fn [run corr _]
                                   (let [evaluation (real-evaluate run corr {})
                                         records (into {} (map (juxt :control-id identity)) control-records)]
                                     (update evaluation :controls
                                             #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match
                                                                                         :observation (records id))])) %))))]
                     (run/evaluate-collected-attempt! r root input))
           assessment {:binding binding :origin root :requirements {:required-evidence #{[:packet 59] [:packet 61]}}
                       :collection-evidence {:status :managed-recollected :managed-source (:managed-source attempt)
                                             :boundary (:collection-boundary attempt)}
                       :candidate-evidence {:binding binding :collected-attempt attempt :profile (:gate-report attempt)
                                            :execution-summary (:execution-summary attempt) :collection-boundary (:collection-boundary attempt)
                                            :supervisor {:overall :pass :unpublished [] :managed-source (:managed-source attempt)}}}
           a [:candidate-evidence :collected-attempt]
           raw (conj a :attempt-input)
           support (shard-id inputs/framework-job-id)
           control-job (shard-id :claim-job/requirements)
           qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)]
       (is (= 18 (count (:jobs attempt))))
       (is (= 21 (count control-records)))
       (is (= :selected-checks-passed-only (get-in attempt [:execution-summary :combined-selected :status])))
       (is (run/managed-execution-matched? assessment))
       ;; Replacing every copy of the source record does not make a late
       ;; preflight consistent with the original terminal receipts.
       (let [source (:managed-source attempt)
             late (assoc-in source [:preflight :completed-at] "2026-12-01T00:00:00.000000001Z")
             changed (walk/postwalk #(if (= source %) late %) assessment)]
         (is (not (run/managed-execution-matched? changed))))
       ;; Even an unchanged passing receipt cannot authorize a contradictory
       ;; retained Shard subprocess outcome at the production evaluator.
       (doseq [row [(assoc (get-in assessment (into raw [:supervisor-report :jobs 0]))
                           :execution-outcome :timed-out)
                    (dissoc (get-in assessment (into raw [:supervisor-report :jobs 0])) :execution-outcome)]]
         (is (not (run/managed-execution-matched?
                    (assoc-in assessment (into raw [:supervisor-report :jobs 0]) row)))))
       (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})]
         (is (= #{[:packet 59]} (qualify assessment)))
         (doseq [bad [(assoc-in assessment [:collection-evidence :status] :unmanaged-diagnostic)
                      (assoc-in assessment (into raw [:manifest :version]) 1)
                      (assoc-in assessment (into raw [:manifest :inventory-sha256]) "foreign")
                      (update-in assessment (into raw [:manifest :jobs]) pop)
                      (update-in assessment (into raw [:receipts]) pop)
                      (update-in assessment (into raw [:receipts]) #(conj % (peek %)))
                      (assoc-in assessment (into raw [:receipts 0 :exit-code]) 7)
                      (assoc-in assessment (into raw [:receipts 0 :status]) :timed-out)
                      (assoc-in assessment (into raw [:supervisor-report :overall]) :fail)
                      (assoc-in assessment (into raw [:supervisor-report :unpublished]) ["pending"])
                      (update-in assessment (into raw [:supervisor-report :jobs]) pop)
                      (assoc-in assessment (into raw [:supervisor-report :jobs 0 :start-evidence :worker-id]) "foreign")
                      (assoc-in assessment (into raw [:managed-source :preflight :status]) :failed)
                      (update-in assessment (into raw [:exit-markers]) dissoc support)
                      (update-in assessment (into raw [:exit-markers support]) #(conj % (peek %)))
                      (assoc-in assessment (into raw [:exit-markers support 0 :binding :run-fingerprint]) "foreign")
                      (update-in assessment (into a [:jobs]) dissoc support)
                      (update-in assessment (into raw [:control-markers control-job]) pop)
                      (update-in assessment (into raw [:control-markers control-job]) #(conj % (peek %)))
                      (update-in assessment (into raw [:operational-markers]) dissoc support)
                      (assoc-in assessment (into a [:run :plan :selection :observers :formal :status]) :unavailable)
                      (assoc-in assessment (into a [:operational-exits :jobs :operational-job/claim-orders :receipt-status]) :failed)
                      (assoc-in assessment (into a [:execution-summary :combined-selected :supervisor :overall]) :fail)
                      (assoc-in assessment [:candidate-evidence :execution-summary :combined-selected :job-dispositions :claim-job/browser-framework :exit-code] 1)
                      (assoc-in assessment [:requirements :required-evidence] #{[:packet 61]})]]
           (is (= #{} (qualify bad)))))
       (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
         (is (= #{} (qualify assessment))))
       ;; Actual signature verification, real prior manifest reconstruction,
       ;; synthetic retained native records and collector transport only.
       (let [previous-id "00000000-0000-0000-0000-000000000055"
             prior (run/bind-run! (:plan r) previous-id (:revision binding) (:environment binding)
                                  (get-in binding [:artifact-binding :receipt]))
             pm (#'fixtures/manifest prior)
             job (first (:jobs pm))
             raw-prior (#'managed-fixture/managed-input root prior 2
                         (assoc standalone :receipts [(#'fixtures/receipt pm job 7)]
                                :exit-markers {(:id job) [(#'fixtures/marker prior job 7)]}
                                :control-markers {} :operational-markers {}
                                :supervisor-report {:format :shard/report :version 1 :overall :incomplete :unpublished []}))
             prior-input (walk/postwalk #(if (and (string? %) (str/starts-with? % "2026-12-01T"))
                                          (str/replace % "2026-12-01T" "2026-11-30T") %) raw-prior)
             previous (run/evaluate-collected-attempt! prior root prior-input)
             workspaces {:status :current-mounts-matched}
             workers {:status :terminal-records-matched
                      :supervisor-observations {:status :wrapper-records-matched
                                                :phases [{:exit-observed-at "2026-12-01T00:02:00Z"}]}
                      :native-observations {:status :boundary-records-matched
                                            :phases [{:retired-at "2026-12-01T00:03:00Z"}]}
                      :zfs-observations {:status :dataset-records-matched
                                         :phases [{:retired-at "2026-12-01T00:04:00Z"}]}
                      :namespace-observations {:status :phase-pairs-matched}
                      :namespace-execution-observations {:status :dispatch-records-matched}}
             current (-> assessment (assoc :retained-workspaces workspaces :worker-records workers)
                         (update :candidate-evidence assoc :retained-workspaces workspaces :worker-records workers))
             stopped "2026-11-30T00:02:00Z"
             pair (#'signed/key-pair)
             ;; The fixture decision is independently provisioned, with
             ;; its temporary file outside the tracked source cut.
             file (io/file root "target/retry-decision.edn")
             config (#'signed/key-config pair file)
             collect (fn [requested origin basket]
                       (is (= prior requested))
                       (is (= root origin))
                       (is (str/ends-with? basket (str "run-" (get-in prior-input [:managed-source :ygg-run-id]))))
                       previous)]
         (with-redefs-fn {#'custody/provisioned config #'run/collect! collect}
           (fn []
             (let [request (launcher-request! root current previous stopped)
                   record {:format (:decision-format request) :subject (:subject request)
                           :decision :accepted :observations (:required-observations request)
                           :retry (:retry request) :issued-at "2026-12-01T01:00:00Z"
                           :valid-until (str (.plusSeconds (java.time.Instant/now) 600))}
                   write! #(#'signed/write-decision! pair file %)]
               (is (= :gesso.assurance/managed-custody-decision-v2 (:decision-format request)))
               (is (= :none (:authority request)))
               (write! record)
               (check-retry-admission! root current stopped write! record)
               (check-retry-consumption! root current write! record)
               (check-full-floor-admission! root current record)
               (is (= #{[:packet 59] [:packet 61]} (qualify current)))
               (is (= #{[:packet 61]} (qualify (assoc-in current [:requirements :required-evidence] #{[:packet 61]}))))
               (write! (-> record (assoc :format :gesso.assurance/managed-custody-decision-v1) (dissoc :retry)))
               (is (= #{[:packet 59]} (qualify current)))
               (doseq [bad [(update-in record [:retry :observations] disj :predecessor-descendant-termination)
                            (assoc-in record [:retry :previous-run-id] (:run-id binding))
                            (assoc-in record [:retry :stopped-at] "2026-12-01T00:01:00Z")
                            (assoc-in record [:retry :stopped-at] "2026-11-30T00:00:00Z")
                            (assoc-in record [:retry :attempt-input :supervisor-report :overall] :pass)
                            (assoc-in record [:retry :attempt-input :receipts 0 :exit-code] 8)
                            (assoc-in record [:retry :attempt-input :managed-source :ygg-run-id] (get-in input [:managed-source :ygg-run-id]))
                            (assoc-in record [:retry :attempt-input :managed-source :clones 0 :guid] (get-in input [:managed-source :clones 0 :guid]))
                            (assoc-in record [:retry :attempt-input :receipts] [])
                            (assoc-in record [:retry :attempt-input :supervisor-report :jobs] [])
                            (assoc record :issued-at "2026-11-30T23:59:59Z")
                            ;; All job receipts finish at 00:01, but the
                            ;; retained retirement observations are later.
                            (assoc record :issued-at "2026-12-01T00:01:30Z")
                            (assoc record :issued-at "2026-12-01T00:02:30Z")
                            (assoc record :issued-at "2026-12-01T00:03:30Z")]]
                 (write! bad)
                 (is (= #{} (qualify current))))
               (write! record)
               (with-redefs [run/collect! (fn [& _] (throw (ex-info "Missing basket" {})))]
                 (is (= #{} (qualify current))))
               (is (= #{} (qualify (assoc-in current [:candidate-evidence :worker-records :status] :foreign))))
               (is (= #{} (qualify (assoc-in current (into raw [:receipts 0 :exit-code]) 7))))
               (is (= #{} (qualify (assoc-in current (conj a :execution-summary :combined-selected :status) :blocked))))))))))))
