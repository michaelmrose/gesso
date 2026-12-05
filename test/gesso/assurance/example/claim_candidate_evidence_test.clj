(ns gesso.assurance.example.claim-candidate-evidence-test
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-managed-collection-test :as managed-fixture]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed-worker]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.operational-acceptance-jobs :as operational-jobs]
            [gesso.assurance.operational-job-observation :as operational-observation]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.subject :as subject]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- check-managed-current! [root r input options]
  ;; Real disk collection with a synthetic supervisor report, not Ygg.
  (let [m-input (#'managed-fixture/managed-input root r 1 input)
        source (:managed-source m-input)
        basket (io/file (managed/basket-path root source))
        source-file (io/file basket "source.edn")
        report (:supervisor-report m-input)
        shell! shell/sh]
    (.mkdirs (io/file basket "results"))
    (.mkdirs (io/file basket "logs"))
    (spit (io/file basket "jobs.edn") (pr-str (:manifest m-input)))
    (spit source-file (pr-str source))
    (doseq [{:keys [id log] :as row} (:receipts m-input)]
      (spit (io/file basket "results" (str id ".edn")) (pr-str row))
      (spit (io/file basket log)
            (apply str (map #(str "GESSO-ASSURANCE-EXECUTION " (pr-str %) "\n")
                            (get-in m-input [:exit-markers id])))))
    (with-redefs [shell/sh (fn [& args]
                             (if (= ["shard" "report"] (vec (take 2 args)))
                               {:exit 0 :out (pr-str report) :err ""}
                               (apply shell! args)))]
      (let [collected (run/collect! r root (str basket))
            result (evidence/assess! root r collected options)]
        (is (= source (get-in result [:supervisor :managed-source])))
        (is (= :blocked (:status result)))
        (is (= :not-observed (get-in result [:blockers :workspace])))
        (is (= :incomplete (get-in result [:retained-workspaces :status])))
        (is (= :workspace-absent (get-in result [:retained-workspaces :workspaces 0 :observation])))
        (is (= :not-observed (get-in result [:retained-workspaces :historical-worker-custody])))
        (is (= :incomplete (get-in result [:worker-records :status])))
        (is (every? #(= :worker-record-missing (:observation %)) (get-in result [:worker-records :jobs])))
        (is (= :not-observed (get-in result [:worker-records :worker-termination])))
        (is (= :blocked (:status (release-evidence/assess-activation! root r collected options))))
        (spit source-file (pr-str (update-in source [:preflight :duration-ms] inc)))
        (is (= :managed-basket-changed
               (:reason (fixture/error-data #(evidence/assess! root r collected options)))))))))

(defn- check-isolation-release-diagnostic! [root options]
  ;; Synthetic stopped-run reports exercise real reconstruction and the
  ;; release diagnostic, not managed execution or a live isolation match.
  (let [id :operational-job/writer-isolation-lifecycle
        r (run/bind-checkout!
           (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                               :observers (zipmap jobs/required-lanes (repeat {:status :available}))
                               :selected-operational-job-ids #{id}})
           run-fixture/run-id root)
        inventory (#'run/expected-inventory r root)
        manifest (assoc inventory :format :shard/jobs :version 1
                        :inventory-sha256 (#'run/inventory-sha256 inventory))
        receipts (mapv #(#'run-fixture/receipt manifest % 0) (:jobs manifest))
        job (first (filter #(= id (get-in % [:unit :profile-job-id])) (:jobs manifest)))
        shard-id (:id job)
        row (operational-observation/observation {:binding (:binding r) :job-id id} id
              (get-in (operational-jobs/describe!) [:jobs id :reports]))
        input {:manifest manifest :receipts receipts
               :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs manifest))
               :control-markers {} :operational-markers {shard-id [row]}
               :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 manifest)
                                   :overall :pass :unpublished [] :jobs receipts}
               :collection-boundary {:origin :rechecked :workspace :rechecked
                                     :worker-termination :trusted-stopped-run-premise}}
        assess (fn [in] (let [attempt (run/evaluate-collected-attempt! r root in)]
                          (with-redefs [boot/probe-activation! (fn [& _] (throw (AssertionError. "unexpected activation")))]
                            (release-evidence/assess-activation! root r attempt options))))]
    (is (some? row))
    (doseq [[in expected] [[input :matched-historical-fixture]
                           [(assoc input :operational-markers {}) :unobserved]
                           [(assoc-in input [:operational-markers shard-id 0 :reports :lifecycle :retained-retired]
                                      :matched) :mismatched]]]
      (let [result (assess in) diagnostic (:writer-isolation-evidence result)]
        (is (= expected (:status diagnostic)))
        (is (= id (:job-id diagnostic)))
        (is (= (get-in r [:binding :run-fingerprint]) (:run-fingerprint diagnostic)))
        (is (= :historical-installed-fixture-only (:scope diagnostic)))
        (is (= :not-qualified (:current-deployment diagnostic)))
        (is (= :not-performed (:live-scope-match diagnostic) (:premise-acceptance diagnostic)
               (:qualification diagnostic)))
        (is (= :none (:release-authority diagnostic) (:runtime-effect-permission diagnostic)
               (:release-authority result)))
        (is (= :not-issued (:certificate diagnostic)))
        (is (= :blocked (:status result)))
        (is (= :operational-execution-blocked (get-in result [:candidate-evidence :blockers :profile])))
        (is (= :not-examined (get-in result [:release-evaluation :decisions :activation :status])))))))

(defn- check-original-source-release! [root r attempt options]
  (let [path [:plan :selection :source-inventory]
        original (source/describe!)
        omitted [:example/reservation :command-route :slot/release]
        substituted [:example/reservation :invariant :slot/at-most-one-claim]
        fingerprint (fn [id interface]
                      (:fingerprint (subject/describe-subject
                                      {:kind :application :id id :interface interface})))
        ;; Rehash a coordinated reduced proposal. A consistent caller digest
        ;; must not be allowed to replace the original source denominator.
        rebind (fn [proposed]
                 (let [inventory (assoc proposed :fingerprint
                                         (fingerprint :operational-profile/selected-source-inventory-v3
                                                      (select-keys proposed [:entries :source-owners :unresolved-source-duties])))
                       plan (assoc-in (dissoc (:plan r) :plan-fingerprint)
                                      [:selection :source-inventory] inventory)
                       plan (assoc plan :plan-fingerprint (fingerprint profile/profile-id plan))
                       binding (assoc (dissoc (:binding r) :run-fingerprint)
                                      :plan-fingerprint (:plan-fingerprint plan)
                                      :operational-source-fingerprint (:fingerprint inventory))]
                   (assoc r :plan plan :binding
                          (assoc binding :run-fingerprint (run/binding-fingerprint binding)))))
        reduced (rebind (update original :entries dissoc omitted))
        changed (rebind (assoc-in original [:entries substituted] [:literal true]))
        fail (fn [& _] (throw (AssertionError. "unexpected host probe")))]
    (is (= (:fingerprint original) (get-in r [:binding :operational-source-fingerprint])))
    (with-redefs [boot/probe-installation! fail boot/probe-activation! fail boot/probe-completion! fail]
      (doseq [[bad field expected] [[(update-in r [:plan :selection] dissoc :source-inventory)
                                    :missing (set (keys (:entries original)))]
                                   [reduced :missing #{omitted}]
                                   [changed :mismatched #{substituted}]
                                   [(rebind (update original :source-owners dissoc omitted)) :missing #{}]
                                   [(rebind (update original :unresolved-source-duties dissoc :claim-deployment)) :missing #{}]
                                   [(assoc-in r (conj path :fingerprint) "foreign") :missing #{}]
                                   [(assoc-in r [:binding :operational-source-fingerprint] "foreign") :missing #{}]]
              entry [release-evidence/assess! release-evidence/assess-installation!
                     release-evidence/assess-activation!
                     (fn [root bound attempt options]
                       (release-evidence/assess-completion! root bound attempt options {}))]]
        (let [error (fixture/error-data #(entry root bad attempt options))]
          (is (= :original-source-inventory-mismatch (:reason error)))
          (is (= expected (get-in error [:source-inventory-report field])))))
      (with-redefs [reservation/surface (assoc reservation/surface :fragment-route "/changed-source")]
        (let [error (fixture/error-data #(release-evidence/assess-activation! root r attempt options))]
          (is (= :original-source-inventory-mismatch (:reason error)))
          (is (contains? (get-in error [:source-inventory-report :mismatched])
                         [:example/reservation :fragment-route :reservation-slot])))))))

(defn- check-pre-traffic-drift! [root r positive options invocations]
  (let [original-assess evidence/assess! original-start host/install-private!
        entered? (atom false) captured (atom nil)
        refusal (with-redefs [evidence/assess! (fn [& args]
                                               (cond-> (apply original-assess args)
                                                 @entered? (assoc :status :blocked)))
                             host/install-private! (fn [assembly delegate config & startup-checks]
                                           (let [check! (:pre-traffic-check! config)]
                                             (apply original-start assembly delegate
                                               (assoc config :pre-traffic-check!
                                                 (fn [system]
                                                   (reset! captured system)
                                                   (reset! entered? true)
                                                   (with-open [client (HttpClient/newHttpClient)]
                                                     (let [base (get-in system [host/listener-key :base-url])
                                                           request (-> (HttpRequest/newBuilder (URI/create (str base "/claim-assets/runtime.js")))
                                                                       (.timeout (Duration/ofSeconds 5)) .GET .build)]
                                                       (is (= 503 (.statusCode (.send client request (HttpResponse$BodyHandlers/ofString)))))))
                                                   (check! system))) startup-checks)))]
                  (fixture/error-data #(release-evidence/assess-activation! root r positive options)))
        worker (get @captured managed-worker/handle-key)]
    (is (= :release-probe-pre-traffic-refused (:reason refusal)))
    (is (some? @captured))
    (is (= :stopped (:status (lifecycle/status worker))))
    (is (zero? (:cycles (lifecycle/status worker))))
    (is ((:drained? (get @captured host/listener-key))))
    (is (= 503 (:status ((:biff.ring/handler @captured) {:request-method :get :uri "/claim-assets/runtime.js"}))))
    (is (empty? @invocations))))

(deftest current-candidate-and-selected-profile-remain-diagnostic
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           calls (atom [])
           mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           admission (induction/build-inductive-mapped-admission! mapped)
           path (fixture/child-path dir "claim.js")
           options {:executor #(swap! calls conj %) :principal-fn (constantly fixture/trusted-principal)
                    :may-read? (constantly true) :may-claim? (constantly true)
                    :csrf-for (constantly "token") :mapped-source mapped
                    :admission admission :artifact-path path}
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))
           restore! #(do (spit path "/* original */") (build/record-generated-artifact! browser path))
           _ (git! "init" "-q")
           _ (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n/.ygg/\n")
           _ (git! "add" ".gitignore")
           _ (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
           receipt (restore!)
           r (run/bind-checkout!
              (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                                  :observers (zipmap jobs/required-lanes (repeat {:status :available}))})
              run-fixture/run-id root)
           inventory (#'run/expected-inventory r root)
           m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
           receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
           input {:manifest m :receipts receipts
                  :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
                  :control-markers {}
                  :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                      :overall :pass :unpublished [] :jobs receipts}
                  :collection-boundary {:origin :rechecked :workspace :rechecked
                                        :worker-termination :trusted-stopped-run-premise}}
           attempt #(run/evaluate-collected-attempt! r root %)
           assess #(evidence/assess! root r % options)
           blocked (attempt input)
           d (assess blocked)
           release-blocked (release-evidence/assess! root r blocked options)
           evaluate controls/evaluate!
           ;; Substitute control dispositions ONLY for the positive aggregate
           ;; test; no actual browser observation is produced or emitted.
           matching (fn [& args]
                      (update (apply evaluate args) :controls
                              (fn [rows] (into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) rows))))]
       (is (= :blocked (:status d)))
       (is (= :blocked (:status release-blocked)))
       ;; A blocked candidate cannot start an installation probe, even with
       ;; intentionally invalid host options.
       (is (= release-blocked (release-evidence/assess-installation! root r blocked options)))
       (is (= release-blocked (release-evidence/assess-activation! root r blocked options)))
       (is (= :incomplete (get-in release-blocked [:release-evaluation :decisions :candidate :rows :release-check/current-profile-candidate :status])))
       (is (= :not-examined (get-in release-blocked [:release-evaluation :decisions :installation :status])))
       (is (= :strict-execution-blocked (get-in d [:blockers :profile])))
       (is (= 21 (count (get-in d [:profile :required-gates]))))
       (is (= 11 (count (get-in d [:profile :required-job-ids]))))
       (is (= (:artifact receipt) (get-in d [:candidate :artifact])))
       (is (seq (get-in d [:candidate :conditional-induction :original-open-obligations])))
       (is (thrown? clojure.lang.ExceptionInfo (assess (:gate-report blocked))))
       (is (thrown? clojure.lang.ExceptionInfo (assess (assoc-in blocked [:execution-summary :strict-status] :passed))))
       (is (= :not-selected (get-in release-blocked [:writer-isolation-evidence :status])))
       (check-isolation-release-diagnostic! root options)
       (check-original-source-release! root r blocked options)
       (check-managed-current! root r input options)
       (with-redefs [controls/evaluate! matching]
         (let [positive (attempt input)
               result (assess positive)
               release-result (release-evidence/assess! root r positive options)
               release-report (:release-evaluation release-result)
               standalone (assess (attempt (assoc-in input [:collection-boundary :workspace] :not-observed)))
               failed (assess (attempt (assoc-in input [:supervisor-report :overall] :fail)))]
           (is (= :selected-checks-passed-only (:status result)))
           (let [observed (get-in release-result [:candidate-evidence :source-inventory-evidence])]
             (is (= (:fingerprint (source/describe!)) (:fingerprint observed)))
             (is (= :description-matched (:status observed)))
             (is (= :not-established (:physical-coverage observed)))
             (is (= :none (:authority observed)))
             (is (= :not-issued (:certificate observed))))
           (is (= :blocked (:status release-result)))
           ;; Reuse the real source-owned Claim deployment fixture, replacing
           ;; only its test exercise body. The production host and strict
           ;; publication executor must not be substituted.
           (with-redefs-fn
             {#'recovery/check-source-owned-boot!
              (fn [host-options _winner _before invocations & _]
                (let [installed (release-evidence/assess-installation! root r positive host-options)
                      installed-report (:release-evaluation installed)]
                  (is (= :blocked (:status installed)))
                  (is (= :retired-before-activation (:probe-lifecycle installed)))
                  (is (= :checks-passed-only (get-in installed-report [:decisions :installation :status])))
                  (is (= :subject-unavailable (get-in installed-report [:decisions :activation :blockers :subject])))
                  (is (= :not-examined (get-in installed-report [:decisions :completion :status])))
                  (is (= {:ring-status 503 :worker-status :waiting-for-activation :cycles 0}
                         (get-in installed [:installation-evidence :fence])))
                  (is (= receipt (get-in installed [:installation-evidence :browser-receipt])))
                  (is (= :matched-durable-manifest (get-in installed [:installation-evidence :installation :publication])))
                  (is (= :none (:release-authority installed) (:runtime-effect-permission installed)))
                  (is (= :not-issued (:activation-eligibility installed-report)))
                  ;; A directly inspected lexical handle cannot be used after the
                  ;; deliberate startup abort has cleaned up the installed owner.
                  (let [escaped (atom nil)
                        observed (boot/probe-installation! host-options
                                   (fn [observe!] (reset! escaped observe!) (observe!)))]
                    (is (not= (:id observed) (get-in installed [:installation-evidence :id])))
                    (is (= :installation-probe-expired
                           (try (@escaped) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
                  (check-pre-traffic-drift! root r positive host-options invocations)
                  (let [active (release-evidence/assess-activation! root r positive host-options)
                        active-report (:release-evaluation active)
                        installation (:installation-evidence active)
                        activation (:activation-evidence active)]
                    (is (= :blocked (:status active)))
                    (is (= :retired-after-activation (:probe-lifecycle active)))
                    (is (= :checks-passed-only (get-in active-report [:decisions :installation :status])
                           (get-in active-report [:decisions :activation :status])))
                    (is (= :subject-unavailable (get-in active-report [:decisions :completion :blockers :subject])))
                    (is (= (:id installation) (:id activation)))
                    (is (= (:worker-ref installation) (:worker-ref activation)))
                    (is (= (:artifact receipt) (:artifact activation)))
                    (is (= 200 (:http-status activation)))
                    (is (true? (:completed-cycle? activation)))
                    (is (= :none (:release-authority active) (:runtime-effect-permission active)))
                    (is (= :not-issued (:activation-eligibility active-report) (:completion-claim active-report))))
                  (let [escaped (atom nil)]
                    (boot/probe-activation! host-options
                      (fn [observe!] (reset! escaped observe!) (observe!)))
                    (is (= :activation-probe-expired
                           (try (@escaped) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
                  (is (thrown? clojure.lang.ExceptionInfo
                               (release-evidence/assess-installation! root r positive
                                 (assoc-in host-options [:initializer 0 2 :status] :claimed))))
                  (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
                        headers {:helper helper :reader {"fixture-principal" "reader"}
                                 :denied (assoc helper "fixture-gate" "no")}
                        _ (is (empty? @invocations))
                        _ (is (= :invalid-completion-headers
                                 (try (release-evidence/assess-completion! root r positive host-options
                                        (assoc headers :denied helper))
                                      nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
                        ;; A helper is not a read-only observer even if the
                        ;; request headers differ. Refuse before submitting.
                        _ (is (= :completion-reader-precondition-mismatch
                                 (try (release-evidence/assess-completion! root r positive host-options
                                        (assoc headers :reader (dissoc helper "x-gesso-proving-csrf")))
                                      nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
                        _ (is (empty? @invocations))
                        _ (let [original-assess evidence/assess! n (atom 0)]
                            (is (= :release-probe-pre-completion-refused
                                   (:reason (with-redefs [evidence/assess! (fn [& args]
                                                                          (cond-> (apply original-assess args)
                                                                            (>= (swap! n inc) 3) (assoc :status :blocked)))]
                                              (fixture/error-data #(release-evidence/assess-completion! root r positive host-options headers))))))
                            (is (empty? @invocations)))
                        done (release-evidence/assess-completion! root r positive host-options headers)
                        report (:release-evaluation done)]
                    (is (= :selected-checks-passed-only (:status done)))
                    (is (= :retired-after-completion (:probe-lifecycle done)))
                    (is (= :checks-passed-only (get-in report [:decisions :completion :status])))
                    (is (= :passed (get-in report [:decisions :completion :rows :release-check/required-behavior :status])
                           (get-in report [:decisions :completion :rows :release-check/forbidden-effect-refusal :status])))
                    (is (= (get-in done [:activation-evidence :id]) (get-in done [:completion-evidence :id])))
                    (is (= 1 (count @invocations)))
                    (is (= :none (:release-authority done) (:runtime-effect-permission report)))
                    (is (= :not-issued (:completion-claim report) (:certificate done))))
                  ))}
             #(recovery/run-source-owned-claim-startup! path))
           (is (= :checks-passed-only (get-in release-report [:decisions :candidate :status])))
           (is (= :subject-unavailable (get-in release-report [:decisions :installation :blockers :subject])))
           (is (= :not-examined (get-in release-report [:decisions :activation :status])
                                (get-in release-report [:decisions :completion :status])))
           (is (= #{:release-check/current-profile-candidate :release-check/installed-correspondence
                    :release-check/activated-boundary :release-check/required-behavior
                    :release-check/forbidden-effect-refusal} (:required-gates release-report)))
           (is (= 21 (count (get-in release-result [:candidate-evidence :profile :required-gates]))))
           (is (= 11 (count (get-in release-result [:candidate-evidence :profile :required-job-ids]))))
           (is (= :none (:release-authority release-result) (:release-authority release-report)
                        (:runtime-effect-permission release-report)))
           (is (= :not-issued (:installation-eligibility release-report) (:activation-eligibility release-report)
                              (:completion-claim release-report)))
           (is (thrown? clojure.lang.ExceptionInfo
                        (release-evidence/assess! root r (:gate-report positive) options)))
           (is (= :none (:release-authority result) (:runtime-effect-permission result)))
           (is (= :not-issued (:candidate-admission result) (:certificate result)))
           (is (= :not-performed (:qualification result) (:release-evaluation result)))
           (is (= :blocked (:status standalone) (:status failed)))
           (is (= :not-observed (get-in standalone [:blockers :workspace])))
           (is (= :strict-execution-blocked (get-in failed [:blockers :profile])))
           (is (thrown? clojure.lang.ExceptionInfo
                        (evidence/assess! root r positive (assoc options :admission (induction/describe-mapped-admission admission)))))
           (let [other (fixture/child-path dir "other.js")]
             (spit other (slurp path))
             (build/record-generated-artifact! browser other)
             (is (thrown? clojure.lang.ExceptionInfo
                          (evidence/assess! root r positive (assoc options :artifact-path other)))))
           (let [original-assess evidence/assess! calls (atom 0)
                 drift (with-redefs [evidence/assess! (fn [& args]
                                                       (cond-> (apply original-assess args)
                                                         (> (swap! calls inc) 1) (assoc :status :blocked)))]
                         (release-evidence/assess! root r positive options))]
             (is (= :subject-diverged (get-in drift [:release-evaluation :decisions :candidate :blockers :subject])))
             (is (= :not-examined (get-in drift [:release-evaluation :decisions :installation :status]))))
           (spit path "/* substituted */")
           (build/record-generated-artifact! browser path)
           (is (thrown? clojure.lang.ExceptionInfo (assess positive)))
           (restore!)
           (spit (io/file root "untracked") "dirty")
           (is (thrown? clojure.lang.ExceptionInfo (assess positive)))))
       (is (empty? @calls))))))

(deftest completion-refuses-foreign-fragments-and-altered-durable-rows
  (let [matches? #'completion/reader-fragment-matches?
        target "request-list-l1"
        body (str "<section id=\"request-list-l1\"><span data-field=\"status\">claimed</span><span data-field=\"helper\">helper-1</span>" reader-observation/local-controls-html "</section>")
        field "<span data-field=\"status\">claimed</span>"
        before {:xt/id "r1" :status :open :revision 0 :created-at "t0"
                :updated-at "t0" :request/location-id "l1"}
        request (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                    :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        durable? #'completion/claimed-rows-match?]
    (is (matches? target "claimed" "helper-1" body))
    (doseq [bad [(str "<div>" body "</div>")
                 (str body body)
                 (clojure.string/replace body "request-list-l1" "request-list-l2")
                 (clojure.string/replace body field (str field field))
                 (clojure.string/replace body "</section>" "<button id=\"foreign-action\"/></section>")
                 (clojure.string/replace body "helper-1" "helper-2")]]
      (is (not (matches? target "claimed" "helper-1" bad)) bad))
    (is (durable? [before] [request] [assignment]))
    (doseq [[requests assignments] [[[request] [(assoc assignment :xt/id "foreign")]]
                                    [[request] [(assoc assignment :revision 1)]]
                                    [[request] [(assoc assignment :request/location-id "l2")]]
                                    [[(assoc request :request/location-id "l2")] [assignment]]
                                    [[(assoc request :created-at "t2")] [assignment]]
                                    [[(assoc request :unexpected true)] [assignment]]
                                    [[request request] [assignment]]]]
      (is (not (durable? [before] requests assignments))))))

(deftest release-refuses-real-checkout-drift-at-private-fence
  ;; Synthetic stopped Claim-only basket and matching control dispositions;
  ;; the checkout, release reassessment and installed host are real.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           path (fixture/child-path dir "claim.js")
           tracked (io/file root ".gitignore")
           original "*.js\n*.gesso-artifact.edn\n/.ygg/\n"
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))]
       (git! "init" "-q")
       (spit tracked original)
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (spit path "/* opaque test artifact */")
       (build/record-generated-artifact! browser path)
       (let [r (run/bind-checkout!
                (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                                    :observers (zipmap jobs/required-lanes (repeat {:status :available}))})
                run-fixture/run-id root)
             inventory (#'run/expected-inventory r root)
             m (assoc inventory :format :shard/jobs :version 1
                      :inventory-sha256 (#'run/inventory-sha256 inventory))
             receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
             input {:manifest m :receipts receipts
                    :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
                    :control-markers {}
                    :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                        :overall :pass :unpublished [] :jobs receipts}
                    :collection-boundary {:origin :rechecked :workspace :rechecked
                                          :worker-termination :trusted-stopped-run-premise}}
             evaluate controls/evaluate!]
         (with-redefs [controls/evaluate! (fn [& args]
                                           (update (apply evaluate args) :controls
                                                   #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) %)))]
           (let [attempt (run/evaluate-collected-attempt! r root input)]
             (with-redefs-fn
               {#'recovery/check-source-owned-boot!
                (fn [options _winner _before invocations & _]
                  (let [activate! host/activate-private-for-probe!
                        captured (atom nil)
                        request-status (fn [system]
                                         (with-open [client (HttpClient/newHttpClient)]
                                           (let [url (str (get-in system [host/listener-key :base-url]) "/claim-assets/runtime.js")
                                                 request (-> (HttpRequest/newBuilder (URI/create url))
                                                             (.timeout (Duration/ofSeconds 5)) .GET .build)]
                                             (.statusCode (.send client request (HttpResponse$BodyHandlers/ofString))))))]
                    (try
                      (let [error (with-redefs [host/activate-private-for-probe!
                                               (fn [system check!]
                                                 (reset! captured system)
                                                 (activate! system
                                                   (fn []
                                                     (is (= 503 (request-status system)))
                                                     (is (zero? (:cycles (lifecycle/status (get system managed-worker/handle-key)))))
                                                     ;; A real tracked checkout change after installation,
                                                     ;; immediately before the actual release recheck.
                                                     (spit tracked "# changed while fenced\n" :append true)
                                                     (check!))))]
                                    (fixture/error-data #(release-evidence/assess-activation! root r attempt options)))
                            system @captured
                            worker (get system managed-worker/handle-key)]
                        (is (= :unclean-or-foreign-checkout (:reason error)))
                        (is (some? system))
                        (is (= :stopped (:status (lifecycle/status worker))))
                        (is (zero? (:cycles (lifecycle/status worker))))
                        (is ((:drained? (get system host/listener-key))))
                        (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
                        (is (empty? @invocations)))
                      (finally (spit tracked original)))
                    (is (= r (run/bind-checkout! (:plan r) (get-in r [:binding :run-id]) root)))))}
               #(recovery/run-source-owned-claim-startup! path)))))))))

(deftest release-activation-requires-all-original-http-assets
  ;; Synthetic stopped basket; actual installed host and HTTP responses.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           path (fixture/child-path dir "claim.js")
           tracked (io/file root ".gitignore")
           original "*.js\n*.gesso-artifact.edn\n/.ygg/\n"
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))]
       (git! "init" "-q")
       (spit tracked original)
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (spit path "/* opaque test artifact */")
       (build/record-generated-artifact! browser path)
       (let [r (run/bind-checkout!
                (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                                    :observers (zipmap jobs/required-lanes (repeat {:status :available}))})
                run-fixture/run-id root)
             inventory (#'run/expected-inventory r root)
             m (assoc inventory :format :shard/jobs :version 1
                      :inventory-sha256 (#'run/inventory-sha256 inventory))
             receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
             input {:manifest m :receipts receipts
                    :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
                    :control-markers {}
                    :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                        :overall :pass :unpublished [] :jobs receipts}
                    :collection-boundary {:origin :rechecked :workspace :rechecked
                                          :worker-termination :trusted-stopped-run-premise}}
             evaluate controls/evaluate!]
         (with-redefs [controls/evaluate! (fn [& args]
                                           (update (apply evaluate args) :controls
                                                   #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) %)))]
           (let [attempt (run/evaluate-collected-attempt! r root input)]
             (with-redefs-fn
               {#'recovery/check-source-owned-boot!
                (fn [options _winner _before invocations & _]
                  (let [original-shell @#'boot/shell
                        original-probe boot/probe-activation!
                        changed (atom nil)
                        altered (atom [])
                        reports (atom nil)]
                    (with-redefs-fn
                      {#'boot/shell
                       (fn [& args]
                         (let [delegate (apply original-shell args)]
                           (fn [ctx]
                             (let [response (delegate ctx)]
                               ;; Alter only actual listener requests, never
                               ;; the direct pre-traffic delegate observation.
                               (if (and (:server-port ctx) (= @changed (:uri ctx)))
                                 (do (swap! altered conj (:uri ctx))
                                     (update response :body str "/* foreign */"))
                                 response)))))
                       #'boot/probe-activation!
                       (fn [options inspect! qualify!]
                         (original-probe options
                           (fn [observe!]
                             (let [good (inspect! observe!)
                                   observed (observe!)
                                   expected (get-in observed [:installation :installation :static-assets])]
                               (is (= #{"/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"}
                                      (set (keys expected))))
                               (is (= expected (get-in good [:activation-evidence :static-assets])))
                               (is (= :checks-passed-only (get-in good [:release-evaluation :decisions :activation :status])))
                               (doseq [asset (keys expected)]
                                 (let [bad (inspect! #(update-in observed [:activation :static-assets] dissoc asset))]
                                   (is (= :blocked (get-in bad [:release-evaluation :decisions :activation :status])))
                                   (is (= :not-examined (get-in bad [:release-evaluation :decisions :completion :status])))))
                               (doseq [asset ["/claim-assets/htmx.js" "/claim-assets/sse.js"]]
                                 (reset! changed asset)
                                 (try
                                   (let [error (fixture/error-data observe!)]
                                     (is (= :activation-static-asset-mismatch (:reason error)))
                                     (is (= asset (:path error)))
                                     (is (= (get expected asset) (:expected error))))
                                   (finally (reset! changed nil))))
                               (reset! reports good)
                               good))
                           qualify!))}
                      #(release-evidence/assess-activation! root r attempt options))
                    (is (= ["/claim-assets/htmx.js" "/claim-assets/sse.js"] @altered))
                    (is (= :none (:release-authority @reports)))
                    (is (= :not-issued (:certificate @reports)))
                    (is (empty? @invocations))))}
               #(recovery/run-source-owned-claim-startup! path)))))))))
