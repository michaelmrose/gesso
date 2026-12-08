(ns gesso.assurance.example.claim-release-admission-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-combined-release-test :as combined]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-private-installation-test :as private]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-acceptance-jobs :as acceptance]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.writer-isolation-requirements :as writer]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.outbox.activation :as activation]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.worker-capture :as capture]
            [xtdb.node :as xtn]))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(def ^:private scope :fixture/private-installation)

(defn- fixture-qualification [assessment]
  ;; Deliberately test-only. This checks issuer mechanics, not the truth of
  ;; any of the 45 Operational qualification inputs.
  {:scope scope :assessment assessment
   :qualified-duties (get-in assessment [:requirements :required-evidence])})

(defn- submitted []
  (zipmap (:required-evidence (requirements/describe!)) (repeat "fixture-reference")))

(deftest production-refuses-before-acquisition
  (#'combined/with-current-candidate!
   (fn [root bound input options]
     (let [attempt (run/evaluate-collected-attempt! bound root input)
           refs (submitted)
           acquire-count (atom 0)
           qualification-count (atom 0)
           admit #(admission/admit-operational! root bound attempt options %)]
       (with-redefs-fn {#'admission/qualify-operational! (fn [& _] (swap! qualification-count inc) nil)
                         #'host/install-private! (fn [& _] (swap! acquire-count inc)
                                                  (throw (AssertionError. "Unexpected host acquisition")))}
         (fn []
           (doseq [[offered reason] [[(dissoc refs [:packet 60]) :candidate-incomplete]
                                   [refs :managed-collection-required]]]
             (let [error (refusal #(admit offered))]
               (is (= ::admission/admission-refused (:error/type error)))
               (is (= reason (:reason error)))
               (is (= :none (get-in error [:assessment :release-authority])))
               (is (= {:status :unmanaged-diagnostic :managed-source nil
                       :boundary (:collection-boundary attempt) :qualification :not-performed}
                      (get-in error [:assessment :collection-evidence])))))
           (is (= :unissued-admission (:reason (refusal #(admission/install-admitted! {:status :admitted})))))
           (is (zero? @qualification-count))
           (is (zero? @acquire-count))))))))

(deftest managed-description-does-not-discharge-workspace-custody
  ;; Synthetic input exercises the actual production issuer and its refusal.
  ;; Neither historical custody nor a successful native run is claimed.
  (let [source {:format :shard/source :version 1}
        boundary {:origin :rechecked :workspace :not-observed
                  :worker-termination :trusted-stopped-run-premise}
        retained {:status :current-mounts-matched :scope :retained-workspaces-current-only
                  :historical-worker-custody :not-observed :qualification :not-performed :authority :none}
        candidate {:supervisor {:managed-source source} :collection-boundary boundary
                   :retained-workspaces retained
                   :blockers {:profile :operational-release-qualification-required
                              :workspace :not-observed}}
        assessment (requirements/assess-submission! candidate "fixture-origin" {} (submitted))
        current (atom assessment)
        seen (atom [])
        starts (atom 0)
        original-qualify @#'admission/qualify-operational!
        admit #(admission/admit-operational! nil nil nil {} (submitted))
        all-duties {:scope :release-scope/operational :assessment assessment
                    :qualified-duties (get-in assessment [:requirements :required-evidence])}]
    (is (= {:status :managed-recollected :managed-source source
            :boundary boundary :qualification :not-performed}
           (:collection-evidence assessment)))
    (is (= (:blockers candidate) (:candidate-blockers assessment)))
    (is (= retained (:retained-workspaces assessment)))
    (with-redefs-fn {#'evidence/assess-operational-admission! (fn [& _] @current)
                     #'admission/qualify-operational! (fn [a evaluation] (swap! seen conj a) (original-qualify a evaluation))
                     #'boot/install-private! (fn [& _] (swap! starts inc) (throw (AssertionError. "unexpected acquisition")))}
      (fn []
        ;; The real production qualifier still refuses, but now receives the
        ;; exact pending custody and worker evidence, rather than deadlocking
        ;; before that independent check can happen.
        (is (= :qualification-incomplete (:reason (refusal admit))))
        (is (= [assessment] @seen))
        (doseq [broken [(assoc-in assessment [:candidate-blockers :candidate] :blocked)
                        (update assessment :candidate-blockers dissoc :workspace)
                        (assoc-in assessment [:collection-evidence :boundary :workspace] :rechecked)
                        (assoc-in assessment [:collection-evidence :managed-source] nil)
                        (assoc-in assessment [:collection-evidence :status] :unmanaged-diagnostic)
                        (assoc assessment :missing #{[:packet 59]})]]
          (reset! current broken)
          (is (= :candidate-incomplete (:reason (refusal admit)))))
        (is (= [assessment] @seen))
        (is (zero? @starts))))
    ;; Even a test-only full packet verdict does not clear custody. Only an
    ;; explicitly independent verdict for this exact assessment can do so.
    (doseq [qualification [all-duties
                           (assoc all-duties :workspace-custody :current-mounts-matched)
                           (assoc all-duties :workspace-custody :independently-qualified
                                  :assessment (assoc assessment :origin "other-origin"))]]
      (is (= :qualification-incomplete
             (:reason (refusal #(#'admission/require-qualified!
                                  :release-scope/operational assessment (constantly qualification)))))))
    (let [writer-duties (into #{} (filter #(= :writer-premise (first %))) (:qualified-duties all-duties))
          ready (-> all-duties (assoc :workspace-custody :independently-qualified
                                     :prepared-writer-premises writer-duties)
                    (update :qualified-duties #(reduce disj % writer-duties)))]
      (is (= :qualification-incomplete
             (:reason (refusal #(#'admission/require-qualified! :release-scope/operational assessment
                                  (constantly (assoc all-duties :workspace-custody :independently-qualified)))))))
      (is (= assessment (#'admission/require-qualified!
                         :release-scope/operational assessment (constantly ready))))
      (is (= :qualification-incomplete
             (:reason (refusal #(#'admission/require-qualified! :release-scope/operational assessment
                                  (constantly (assoc ready :prepared-writer-premises #{}))))))))
    (is (= :none (:release-authority assessment)))))

(deftest original-reservation-initializer-observation-reaches-independent-qualification
  ;; Use the actual selected lifecycle report contract and the production
  ;; admission consumer. The collected marker and managed source are fixture
  ;; inputs, not independent historical custody or a release verdict.
  (let [job :operational-job/reservation-installed
        shard "operational-job-reservation-installed"
        duty [:source-duty :reservation-initializer]
        origin "fixture-origin"
        binding {:run-fingerprint "fixture-run" :operational-job-fingerprint "fixture-jobs"}
        reports (get-in (acceptance/describe!) [:jobs job :reports])
        marker (observation/observation {:binding binding :job-id job} job reports)
        candidate {:binding binding :supervisor {:managed-source {:format :shard/source}}
                   :collection-boundary {:workspace :not-observed}
                   :blockers {:profile :operational-release-qualification-required
                              :workspace :not-observed}
                   :execution-summary {:combined-selected {:required-supplement-jobs #{job}
                                                           :supplement-job-blockers {}}}}
        row {:origin origin :observation marker}
        offered (assoc (submitted) duty row)
        assess (fn [c markers refs] (requirements/assess-submission! c origin markers refs))
        current (atom (assess candidate {shard [marker]} offered))
        original @current
        seen (atom []) starts (atom 0)
        qualify @#'admission/qualify-operational!]
    (is (= #{job} (:matched-jobs (acceptance/review! {job reports}))))
    (is (= :current-selected-observation (get-in original [:observation-dispositions duty])))
    (is (= :open (get-in original [:source-duty-dispositions :reservation-initializer :qualification])))
    (is (= :none (:release-authority original)))
    (is (nil? (get-in original [:blockers :evidence-subject-mismatches])))
    (with-redefs-fn {#'evidence/assess-operational-admission! (fn [& _] @current)
                     #'admission/qualify-operational! (fn [a evaluation] (swap! seen conj a) (qualify a evaluation))
                     #'boot/install-private! (fn [& _] (swap! starts inc) (throw (AssertionError. "unexpected acquisition")))}
      (fn []
        (is (= :qualification-incomplete
               (:reason (refusal #(admission/admit-operational! nil nil nil {} offered)))))
        (is (= [original] @seen))
        (let [foreign (assoc-in row [:observation :binding :run-fingerprint] "foreign")
              missing-initializer (update-in marker [:reports :lifecycle :writer :observed-writers]
                                             disj :initializer/bootstrap)
              incomplete (update marker :reports dissoc :lifecycle)
              wrong-job (assoc marker :job-id :operational-job/claim-orders)]
          (doseq [[c markers refs edge reason]
                  [[candidate {shard [marker]} (assoc offered duty foreign) duty :wrong-candidate-binding]
                   [candidate {shard [marker]} (assoc offered duty (assoc row :origin "foreign")) duty :wrong-origin]
                   [candidate {} offered duty :not-current-observation]
                   [candidate {shard [marker marker]} offered duty :not-current-observation]
                   [(assoc-in candidate [:execution-summary :combined-selected :supplement-job-blockers job] :failed)
                    {shard [marker]} offered duty :unmatched-job]
                   [candidate {shard [missing-initializer]}
                    (assoc offered duty (assoc row :observation missing-initializer)) duty :unmatched-job]
                   [candidate {shard [incomplete]}
                    (assoc offered duty (assoc row :observation incomplete)) duty :unmatched-job]
                   [candidate {shard [marker]} (assoc offered duty (assoc row :observation wrong-job)) duty :unrelated-job]
                   [candidate {shard [marker]} (assoc offered [:source-duty :claim-deployment] row)
                    [:source-duty :claim-deployment] :unrelated-job]]]
            (reset! current (assess c markers refs))
            (is (= reason (get-in @current [:blockers :evidence-subject-mismatches edge])))
            (is (= :candidate-incomplete
                   (:reason (refusal #(admission/admit-operational! nil nil nil {} refs)))))))
        (is (= [original] @seen))
        (is (zero? @starts))))))

(deftest retain-exact-submitted-evidence-for-independent-qualification
  ;; Distinct references can have exactly the same selected disposition.
  (let [candidate {:binding {:run-fingerprint "fixture-run"}
                   :candidate {:status :selected-checks-passed-only}
                   :blockers {:profile :operational-release-qualification-required}}
        origin "fixture-origin"
        marker {:job-id :operational-job/claim-orders :binding (:binding candidate)}
        candidate (assoc-in candidate [:execution-summary :combined-selected]
                            {:required-supplement-jobs #{(:job-id marker)}})
        markers {"operational-job-claim-orders" [marker]}
        packet [:packet 60]
        selected [:packet 11]
        offered (assoc (submitted) selected {:origin origin :observation marker})
        refs (atom offered)
        current! #(requirements/assess-submission! candidate origin markers @refs)
        original (current!)
        qualified (atom [])
        qualify! (fn [assessment]
                   (swap! qualified conj (:submitted-evidence assessment))
                   (fixture-qualification assessment))
        acquired (atom 0)
        handle (#'admission/issue! scope current! qualify! {})]
    (is (= offered (:submitted-evidence original)))
    (is (= :current-selected-observation
           (get-in original [:observation-dispositions selected])))
    (is (= :reference-only (get-in original [:observation-dispositions packet])))
    (is (= [offered] @qualified))
    (is (= :none (:release-authority original)))
    (is (= original (current!)))
    (swap! refs assoc packet "substituted-reference")
    (let [changed (current!)]
      (is (= @refs (:submitted-evidence changed)))
      (is (= (:observation-dispositions original) (:observation-dispositions changed)))
      (is (not= original changed)))
    (with-redefs [boot/install-private! (fn [& _]
                                        (swap! acquired inc)
                                        (throw (ex-info "Unexpected acquisition" {:reason :unexpected-acquisition})))]
      (is (= :candidate-changed (:reason (refusal #(#'admission/consume! scope handle)))))
      (is (zero? @acquired))
      (is (= [offered] @qualified))
      (is (= :unissued-admission (:reason (refusal #(#'admission/consume! scope handle))))))))

(deftest retain-reconstructed-execution-for-independent-qualification
  (let [candidate {:binding {:run-fingerprint "fixture-run"}
                   :blockers {:profile :operational-release-qualification-required}
                   :collected-attempt {:attempt-input {:receipts [{:id "strict-job" :duration-ms 10}]}}
                   :profile {:gates {:control/fixture {:status :passed}}}}
        current (atom candidate)
        current! #(requirements/assess-submission! @current "fixture-origin" {} (submitted))
        received (atom nil)
        qualify! (fn [assessment]
                   (reset! received (:candidate-evidence assessment))
                   (fixture-qualification assessment))
        before (current!)
        handle (#'admission/issue! scope current! qualify! {})
        acquired (atom 0)]
    (is (= candidate (:candidate-evidence before) @received))
    (swap! current assoc-in [:collected-attempt :attempt-input :receipts 0 :duration-ms] 11)
    (let [after (current!)]
      (is (= (:observation-dispositions before) (:observation-dispositions after)))
      (is (= @current (:candidate-evidence after)))
      (is (not= before after)))
    (with-redefs [boot/install-private! (fn [& _]
                                        (swap! acquired inc)
                                        (throw (ex-info "Unexpected acquisition" {:reason :unexpected-acquisition})))]
      (is (= :candidate-changed (:reason (refusal #(#'admission/consume! scope handle)))))
      (is (zero? @acquired))
      (is (= :unissued-admission (:reason (refusal #(#'admission/consume! scope handle))))))))

(deftest refuse-retained-mount-identity-change-before-private-acquisition
  ;; A fixture-only decision isolates the existing consuming boundary. Two
  ;; successful current mount samples may still identify different mounts.
  ;; Neither fixture supplies historical custody or production authority.
  (let [candidate {:binding {:run-fingerprint "fixture-run"}
                   :blockers {:profile :operational-release-qualification-required}
                   :retained-workspaces {:scope :retained-workspaces-current-only
                                         :status :current-mounts-matched
                                         :workspaces [{:dataset "pool/clone" :guid "9"
                                                       :observation :current-checkout-matched
                                                       :mount-identity {:mount-id "42" :device "0:42"}}]}}
        current (atom candidate)
        assess! #(requirements/assess-submission! @current "fixture-origin" {} (submitted))
        first-assessment (assess!)
        handle (#'admission/issue! scope assess! fixture-qualification {})
        acquired (atom 0)]
    (swap! current assoc-in [:retained-workspaces :workspaces 0 :mount-identity :mount-id] "43")
    (let [changed (assess!)]
      (is (= :current-mounts-matched (get-in changed [:retained-workspaces :status])))
      (is (= (:candidate-blockers first-assessment) (:candidate-blockers changed)))
      (is (not= first-assessment changed)))
    (with-redefs [boot/install-private! (fn [& _]
                                        (swap! acquired inc)
                                        (throw (AssertionError. "unexpected acquisition")))]
      (is (= :candidate-changed (:reason (refusal #(#'admission/consume! scope handle)))))
      (is (zero? @acquired))
      (is (= :unissued-admission (:reason (refusal #(#'admission/consume! scope handle))))))))

(deftest initial-issuance-observes-once-before-qualification
  (let [original {:requirements {:required-evidence #{[:packet 59]}}
                  :candidate-blockers {:profile :operational-release-qualification-required}}
        current (atom original)
        events (atom [])
        observe! (fn [] (swap! events conj :observe) @current)
        issue! (fn [qualify!] (#'admission/issue! scope observe! qualify! {}))
        qualify! (fn [assessment]
                   (swap! events conj :qualify)
                   (fixture-qualification assessment))]
    (is (= :qualification-incomplete
           (:reason (refusal #(issue! (fn [_] (swap! events conj :qualify) nil))))))
    (is (= [:observe :qualify] @events))
    (reset! events [])
    (let [handle (issue! qualify!)]
      (is (some? handle))
      (is (= [:observe :qualify :observe] @events))
      ;; Consumption must not reuse the observation from issuance.
      (reset! events [])
      (swap! current assoc :origin "changed")
      (is (= :candidate-changed
             (:reason (refusal #(#'admission/consume! scope handle)))))
      (is (= [:observe] @events)))
    (reset! current original)
    (reset! events [])
    (is (= :candidate-changed
           (:reason (refusal #(issue! (fn [assessment]
                                        (swap! events conj :qualify)
                                        (swap! current assoc :origin "changed-during-qualification")
                                        (fixture-qualification assessment)))))))
    (is (= [:observe :qualify :observe] @events))))

(deftest refuse-candidate-drift-during-independent-qualification
  (let [original {:requirements (requirements/describe!)
                  :candidate-blockers {:profile :operational-release-qualification-required}
                  :submitted-evidence (submitted)}
        current (atom original)
        drift? (atom true)
        qualify! (fn [assessment]
                   (when @drift?
                     (swap! current assoc-in [:submitted-evidence [:packet 60]] "changed"))
                   (fixture-qualification assessment))
        issue! #(#'admission/issue! scope (fn [] @current) qualify! {})
        acquired (atom 0)]
    (is (= :candidate-changed (:reason (refusal issue!))))
    (reset! current original)
    (reset! drift? false)
    (let [handle (issue!)]
      (reset! drift? true)
      (with-redefs [boot/install-private! (fn [& _]
                                          (swap! acquired inc)
                                          (throw (ex-info "Unexpected acquisition" {:reason :unexpected-acquisition})))]
        (is (= :candidate-changed (:reason (refusal #(#'admission/consume! scope handle)))))
        (is (zero? @acquired))
        (is (= :unissued-admission (:reason (refusal #(#'admission/consume! scope handle)))))))))

(defn- check-fixture-admission! [options]
  (let [candidate (boot/prepare-candidate! options)
        floor (requirements/describe!)
        ;; A fixture assessment, scoped to the real prepared artifact and
        ;; options. No claim about a native run or the 45 qualification inputs.
        assessment {:candidate-report (:report candidate)
                    :binding {:artifact-binding {:receipt (:receipt candidate)}}
                    :requirements floor :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        current (atom assessment)
        current! #(deref current)
        qualify! (atom fixture-qualification)
        issue! #(#'admission/issue! scope current! (fn [a] (@qualify! a)) options)
        consume! #(#'admission/consume! scope %)]
    (is (= :qualification-incomplete (:reason (refusal #(#'admission/issue! scope current! (constantly nil) options)))))
    (let [handle (issue!)]
      (is (= :wrong-admission-scope (:reason (refusal #(admission/install-admitted! handle)))))
      (swap! current assoc :missing #{[:packet 60]})
      (is (= :candidate-changed (:reason (refusal #(consume! handle)))))
      (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
      (reset! current assessment))
    (let [handle (issue!)]
      (reset! qualify! (constantly nil))
      (is (= :qualification-incomplete (:reason (refusal #(consume! handle)))))
      (reset! qualify! fixture-qualification))
    (let [handle (issue!) owner (consume! handle)
          system (:system owner) worker (get system managed/handle-key)]
      (try
        (is (= :selected-private-installation-matched (:status (boot/read-private-installation! owner))))
        (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
        (is (= :waiting-for-activation (:status (lifecycle/status worker))))
        (is (zero? (:cycles (lifecycle/status worker))))
        (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
        (finally (boot/stop! owner))))))

(deftest fixture-admission-is-scoped-current-and-single-use
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (check-fixture-admission! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- retained-rows [owner]
  (let [node (get-in owner [:system :xtdb/connectable])]
    (into {} (for [table ["requests" "request_assignments" "memberships"
                         "gesso_commands" "gesso_transition_evidence"
                         "gesso_live_outbox" "gesso_publication_manifests"]]
               [table (set (xtdb/q-from node (str "SELECT *, _system_from FROM " table)))]))))

(defn- check-exact-installation! [options]
  (let [{:keys [report receipt]} (boot/prepare-candidate! options)
        assessment {:candidate-report report :binding {:artifact-binding {:receipt receipt}}
                    :requirements (requirements/describe!) :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        consume! #(#'admission/consume! scope %)
        issue! #(#'admission/issue! scope % fixture-qualification options)
        helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
        original (consume! (issue! (constantly assessment)))]
    ;; Establish actual incorporated state before attempting a replacement.
    (try
      (is (true? (boot/activate-private-for-probe! original)))
      (is (= 1 (get-in ((completion/exercise! (:system original)
                          {:helper helper :reader {"fixture-principal" "reader"}
                           :denied (assoc helper "fixture-gate" "no")}))
                       [:positive :journal-count])))
      (finally (boot/stop! original)))
    (let [baseline (consume! (issue! (constantly assessment)))
          before (try (retained-rows baseline) (finally (boot/stop! baseline)))
          starts (atom 0)]
      (is (= 1 (count (get before "gesso_commands")) (count (get before "request_assignments"))))
      ;; A self-consistent but wrong admitted report must fail before host acquisition.
      (with-redefs [host/install-private! (fn [& _] (swap! starts inc)
                                             (throw (AssertionError. "Unexpected acquisition")))]
        (doseq [foreign [(assoc-in assessment [:candidate-report :source-fingerprint] "foreign")
                         (assoc-in assessment [:binding :artifact-binding :receipt :stamp] "foreign")]]
          (is (= :admitted-candidate-installation-mismatch
                 (:reason (refusal #(consume! (issue! (constantly foreign))))))))
        (is (zero? @starts)))
      ;; Change the issuer's observation only after a real owner is installed.
      (let [install! boot/install-private! acquired (atom nil)
            checked-installed? (atom false)
            current! (fn [] (if (and @acquired (compare-and-set! checked-installed? false true))
                             (let [owner @acquired system (:system owner)
                                   worker (get system managed/handle-key)]
                               (with-open [client (java.net.http.HttpClient/newHttpClient)]
                                 (is (= 503 (#'private/status! client system))))
                               (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                               (is (zero? (:cycles (lifecycle/status worker))))
                               (is (= before (retained-rows owner)))
                               (assoc assessment :missing #{[:packet 60]}))
                             assessment))
            handle (issue! current!)]
        (with-redefs [boot/install-private! (fn [& args]
                                            (let [owner (apply install! args)]
                                              (reset! acquired owner) owner))]
          (is (= :candidate-changed-after-installation (:reason (refusal #(consume! handle))))))
        (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
        (let [system (:system @acquired) worker (get system managed/handle-key)]
          (is (= :stopped (:status (lifecycle/status worker))))
          (is (zero? (:cycles (lifecycle/status worker))))
          (is ((:drained? (get system host/listener-key))))
          (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))))
      (let [successor (consume! (issue! (constantly assessment)))
            observed (boot/read-private-installation! successor)]
        (try
          (is (= report (:candidate observed)))
          (is (= receipt (:browser-receipt successor)))
          (is (= :matched-installed-delegate-and-listener (get-in observed [:installation :handler])))
          (is (= :matched (get-in observed [:installation :effect-bindings :status])))
          (is (= :matched-current-owned-generation (get-in successor [:installation :writer])))
          (is (= before (retained-rows successor)))
          (finally (boot/stop! successor)))))))

(deftest exact-admitted-installation-preserves-retained-state
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (check-exact-installation! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- check-issuer-activation! [options]
  (let [options (assoc-in options [:worker-options :poll-ms] 50)
        {:keys [report receipt]} (boot/prepare-candidate! options)
        assessment {:candidate-report report :binding {:artifact-binding {:receipt receipt}}
                    :requirements (requirements/describe!) :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        current (atom assessment) qualified? (atom true) checks (atom 0)
        issue! #(#'admission/issue! scope (fn [] @current)
                  (fn [a] (swap! checks inc) (when @qualified? (fixture-qualification a))) options)
        owner (#'admission/consume! scope (issue!))
        system (:system owner) worker (get system managed/handle-key)
        activate! #(#'admission/activate! scope owner)
        before (retained-rows owner)
        helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}]
    (try
      (with-open [client (java.net.http.HttpClient/newHttpClient)]
        (let [fenced! (fn []
                        (is (= 503 (#'private/status! client system)))
                        (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                        (is (zero? (:cycles (lifecycle/status worker))))
                        (is (= before (retained-rows owner))))]
          (fenced!)
          (is (= :wrong-admission-scope (:reason (refusal #(admission/activate-admitted! owner)))))
          (is (= :unissued-admitted-installation
                 (:reason (refusal #(#'admission/activate! scope (with-meta owner {:copy true}))))))
          (is (= 3 @checks))
          (reset! qualified? false)
          (is (= :qualification-incomplete (:reason (refusal activate!))))
          ;; Even a literal true at the lower-level diagnostic entry cannot
          ;; replace the qualification captured when this owner was acquired.
          (is (= :qualification-incomplete
                 (:reason (refusal #(host/activate-private-for-probe! system (constantly true))))))
          (fenced!)
          (reset! qualified? true)
          (swap! current assoc :missing #{[:packet 60]})
          (is (= :candidate-changed-at-activation (:reason (refusal activate!))))
          (is (= :candidate-changed-at-activation
                 (:reason (refusal #(boot/activate-private-for-probe! owner)))))
          (fenced!)
          (reset! current assessment)
          (is (true? (activate!)))
          (is (= 6 @checks))
          (is (= 200 (#'private/status! client system)))
          (is (= :private-activation-owner-not-current (:reason (refusal activate!))))
          (let [result ((completion/exercise! system {:helper helper :reader {"fixture-principal" "reader"}
                                                     :denied (assoc helper "fixture-gate" "no")}))
                deadline (+ (System/nanoTime) 30000000000)]
            (is (= 200 (get-in result [:positive :http-status])))
            (is (= 1 (get-in result [:positive :journal-count])))
            (is (= 403 (get-in result [:negative :http-status])))
            (loop []
              (let [rows (xtdb/q-from (:xtdb/connectable system) "SELECT * FROM gesso_live_outbox")]
                (if (and (seq rows) (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) rows))
                  (is (pos? (:cycles (lifecycle/status worker))))
                  (if (< (System/nanoTime) deadline)
                    (do (Thread/sleep 50) (recur))
                    (is false (str "Worker failed to acknowledge: " rows)))))))))
      (finally (boot/stop! owner)))
    (is (= :private-activation-owner-not-current (:reason (refusal activate!))))))

(deftest issuer-requalifies-at-actual-activation
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (check-issuer-activation! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- pending-worker-handoff! [options]
  (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
        old (boot/start! (assoc options :worker-options {:worker-id "pending-predecessor" :poll-ms 60000}))
        old-system (:system old) old-node (:xtdb/connectable old-system)
        old-worker (get old-system managed/handle-key)
        history coverage/observe-local-processed-retained-clocked-inputs!
        {:keys [before cut]} (try
                              (#'recovery/await-worker-state! old-worker #(and (= :idle (:status %)) (= 1 (:cycles %))))
                              (is (= 1 (get-in ((completion/exercise! old-system
                                                 {:helper helper :reader {"fixture-principal" "reader"}
                                                  :denied (assoc helper "fixture-gate" "no")}))
                                                [:positive :journal-count])))
                              {:before (retained-rows old) :cut (history old-node)}
                              (finally (boot/stop! old)))
        pending (get before "gesso_live_outbox")
        ids (set (map :xt/id pending))
        protected (dissoc before "gesso_live_outbox")
        retired (lifecycle/status old-worker)
        new-owner! (fn [worker-id qualified?]
                     (let [opts (assoc options :worker-options {:worker-id worker-id :poll-ms 50})
                           {:keys [report receipt]} (boot/prepare-candidate! opts)
                           assessment {:candidate-report report :binding {:artifact-binding {:receipt receipt}}
                                       :requirements (requirements/describe!) :missing #{} :unexpected #{}
                                       :candidate-blockers {:profile :operational-release-qualification-required}}]
                       (#'admission/consume! scope
                        (#'admission/issue! scope (constantly assessment)
                         #(when @qualified? (fixture-qualification %)) opts))))
        assert-fenced! (fn [owner]
                         (let [system (:system owner) node (:xtdb/connectable system)
                               worker (get system managed/handle-key)]
                           (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                           (is (zero? (:cycles (lifecycle/status worker))))
                           (is (= before (retained-rows owner)))
                           (is (= cut (history node)))))
        q (atom true)
        blocked (new-owner! "unqualified-replacement" q)
        blocked-system (:system blocked)
        blocked-worker (get blocked-system managed/handle-key)]
    (try
      (is (= :observed (:status cut)))
      (is (seq ids))
      (is (every? #(and (= :pending (:gesso.live.outbox/status %))
                         (nil? (:gesso.live.outbox/lease-id %))) pending))
      (is (= :stopped (:status retired)))
      (is (= 1 (:cycles retired)))
      (is (= :retired-lifecycle (:reason (refusal #(lifecycle/restart-after-acquisition! old-worker {:worker-id "old-restart"})))))
      (reset! q false)
      (let [window (host/capture-worker-outcomes!
                    blocked-system (inc (* 2 (count ids)))
                    (fn []
                      (is (= :qualification-incomplete (:reason (refusal #(#'admission/activate! scope blocked)))))
                      (Thread/sleep 200)
                      (assert-fenced! blocked)))]
        (is (= :returned (:outcome window)))
        (is (= :invalidated-local-worker-outcome-window (:policy-window window)))
        (is (empty? (:calls window))))
      (finally (boot/stop! blocked)))
    (is (= :stopped (:status (lifecycle/status blocked-worker))))
    (is (zero? (:cycles (lifecycle/status blocked-worker))))
    (is (= :retired-lifecycle (:reason (refusal #(lifecycle/restart-after-acquisition! blocked-worker {:worker-id "blocked-restart"})))))
    (let [owner (new-owner! "qualified-successor" (atom true))
          system (:system owner) node (:xtdb/connectable system)
          worker (get system managed/handle-key)]
      (try
        (assert-fenced! owner)
        (let [window (host/capture-worker-outcomes!
                      system (* 2 (count ids))
                      (fn []
                        (is (true? (#'admission/activate! scope owner)))
                        (#'recovery/await-worker-state! worker #(and (= :idle (:status %)) (= (count ids) (:total-dispatch-accepted %))))))
              _ (is (= :returned (:outcome window)))
              binding (capture/qualify-installed-source! system window)
              steps (:maintenance-attribution binding)
              after (retained-rows owner)
              terminal (into {} (map (juxt :xt/id identity)) (get after "gesso_live_outbox"))
              full (history node)
              suffix (drop (count (:clocked-replay-inputs cut)) (:clocked-replay-inputs full))]
          (is (host/worker-outcome-capture-matches? system window))
          (is (not (host/worker-outcome-capture-matches? blocked-system window)))
          (is (= :matched-installed-synchronous-source (:correspondence binding)))
          (is (= (* 2 (count ids)) (count steps) (count suffix)))
          (is (= (:clocked-replay-inputs cut) (vec (take (count (:clocked-replay-inputs cut)) (:clocked-replay-inputs full)))))
          (is (= :observed (:status full)))
          (is (every? #(= :execute (get-in % [:clock :decision])) suffix))
          (is (= (mapv :tx-id steps) (mapv #(get-in % [:transaction :tx-id]) suffix)))
          (is (= ids (set (keys terminal)) (set (map :intent-id steps))))
          (doseq [[lease ack] (partition 2 steps)]
            (let [row (terminal (:intent-id lease))
                  receipt (:local-dispatch-receipt ack)]
              (is (= [:lease-acquisition :dispatch-acknowledgment] (mapv :maintenance [lease ack])))
              (is (= (:intent-id lease) (:intent-id ack) (:intent-id receipt)))
              (is (= :dispatch-accepted (:gesso.live.outbox/status row)))
              (is (= (:lease-id receipt) (:gesso.live.outbox/lease-id row)))
              (is (= (:receipt-id receipt) (:gesso.live.outbox/dispatch-receipt-id row)))
              (is (= "qualified-successor" (:worker-id receipt) (:gesso.live.outbox/lease-owner row)))
              (doseq [step [lease ack]]
                (is (= (lifecycle/lifecycle-reference worker) (get-in step [:worker-origin :lifecycle-ref])))
                (is (= 1 (get-in step [:worker-origin :cycle-number])))
                (is (= [{:committed true}] (xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id step)]))))))
          (is (= protected (dissoc after "gesso_live_outbox")))
          (is (= retired (lifecycle/status old-worker)))
          (is (= :worker-capture-host-retired (:reason (refusal #(host/capture-worker-outcomes! blocked-system 1 (constantly nil))))))
          (is (= full (history node))))
        (finally (boot/stop! owner))))))

(deftest pending-work-waits-for-qualified-successor
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (pending-worker-handoff! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- interrupted-activation! [options hold-writer?]
  (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
        predecessor (boot/start! (assoc options :worker-options {:worker-id "interrupted-predecessor" :poll-ms 60000}))
        old-system (:system predecessor)
        old-worker (get old-system managed/handle-key)
        history coverage/observe-local-processed-retained-clocked-inputs!
        [before cut] (try
                       (#'recovery/await-worker-state! old-worker #(and (= :idle (:status %)) (= 1 (:cycles %))))
                       (is (= 1 (get-in ((completion/exercise! old-system
                                          {:helper helper :reader {"fixture-principal" "reader"}
                                           :denied (assoc helper "fixture-gate" "no")}))
                                         [:positive :journal-count])))
                       [(retained-rows predecessor) (history (:xtdb/connectable old-system))]
                       (finally (boot/stop! predecessor)))
        pending (get before "gesso_live_outbox")
        options (assoc options :worker-options {:worker-id "activation-retry" :poll-ms 50})
        {:keys [report receipt]} (boot/prepare-candidate! options)
        assessment {:candidate-report report :binding {:artifact-binding {:receipt receipt}}
                    :requirements (requirements/describe!) :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        issue! #(#'admission/issue! scope (constantly assessment) fixture-qualification options)
        consume! #(#'admission/consume! scope %)
        activate! #(#'admission/activate! scope %)
        owner* (atom nil) reached (atom 0)
        entered (promise) release (promise) writer* (atom nil)
        cleanup* (atom nil)
        late-ops [[:put-docs :requests {:xt/id "late-cleanup-writer"}]]
        invoke-var #'xtdb/invoke-admitted-xtdb-api!
        original-invoke @invoke-var
        hold-writer! (fn [node]
                       (with-redefs-fn
                         {invoke-var (fn [api operation target entry tx-ops opts]
                                       (when (and (identical? node target) (= late-ops tx-ops))
                                         (deliver entered true)
                                         (when-not (true? (deref release 90000 false))
                                           (throw (ex-info "Fixture writer release timed out" {}))))
                                       (original-invoke api operation target entry tx-ops opts))}
                         (fn [] (reset! writer* (future (refusal (fn [] (xtdb/execute-tx! node late-ops)))))
                              (when-not (true? (deref entered 10000 false))
                                (throw (ex-info "Fixture writer did not enter" {}))))))
        fault (ex-info "Interrupted before shared activation opens" {:reason :fixture-interruption})
        create-activation activation/new-owner]
    (is (= :observed (:status cut)))
    (is (seq pending))
    (is (every? #(and (= :pending (:gesso.live.outbox/status %))
                      (nil? (:gesso.live.outbox/lease-id %))) pending))
    (is (= 1 (:cycles (lifecycle/status old-worker))))
    (let [handle (issue!)
          ;; Interrupt the real shared-fence transition after Ring preparation.
          owner (with-redefs [activation/new-owner
                              (fn []
                                (assoc (create-activation) :activate!
                                       (fn [{:keys [node token]}]
                                         (swap! reached inc)
                                         (let [system (:system @owner*)
                                               worker (get system managed/handle-key)]
                                           (is (identical? node (:xtdb/connectable system)))
                                           (is (= :open (:phase (xtdb/owned-submission-policy-state node token))))
                                           (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-assets/runtime.js"}))))
                                           (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                                           (is (zero? (:cycles (lifecycle/status worker))))
                                           (is (= before (retained-rows @owner*)))
                                           (is (= cut (history node))))
                                         (when hold-writer? (hold-writer! node))
                                         (throw fault))))]
                  (consume! handle))
          system (:system owner) node (:xtdb/connectable system)
          worker (get system managed/handle-key)
          token (xtdb/current-submission-policy-token node)
          adapter (xtdb/adapter-connectable! node)]
      (reset! owner* owner)
      (try
        (with-open [client (java.net.http.HttpClient/newHttpClient)]
          (is (= 503 (#'private/status! client system)))
          (let [failure (try (activate! owner) nil (catch Throwable e e))]
            (if hold-writer?
              (let [cleanup! (:cleanup/stop! (ex-data failure))
                    attempts (atom 0)
                    competing-handle (issue!)]
                (reset! cleanup* cleanup!)
                (is (= :gesso.live.outbox/host-cleanup-blocked (:error/type (ex-data failure))))
                (is (identical? fault (ex-cause failure)))
                (is (= [:owned-submission-drain-timeout]
                       (mapv #(-> % ex-data :reason) (.getSuppressed failure))))
                (is (fn? cleanup!))
                (is (= :stopped (:status (lifecycle/status worker))))
                (is (zero? (:cycles (lifecycle/status worker))))
                (is (live/closed? (:gesso.live/system system)))
                (is (thrown? java.io.IOException (#'private/status! client system)))
                (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-assets/runtime.js"}))))
                (is (= {:phase :fenced :in-flight 1} (xtdb/owned-submission-policy-state node token)))
                (is (= :owned-submission-fenced (:reason (refusal #(xtdb/execute-tx! node late-ops)))))
                (is (= before (retained-rows owner)))
                (is (= cut (history node)))
                (is (= :private-activation-owner-not-current (:reason (refusal #(activate! owner)))))
                (is (= :owned-submission-drain-timeout (:reason (refusal cleanup!))))
                ;; The original private owner still holds the store even though
                ;; HTTP, Live and the worker have retired. An independently
                ;; issued successor must not reach provider acquisition.
                (let [competing (with-redefs [xtn/start-node (fn [& _]
                                                              (swap! attempts inc)
                                                              (throw (ex-info "Unexpected provider acquisition" {})))]
                                  (try (boot/stop! (consume! competing-handle)) nil
                                       (catch clojure.lang.ExceptionInfo e e)))]
                  (is (= :gesso.live.outbox/checked-startup-failed (:error/type (ex-data competing))))
                  (is (= :drained (:rollback/status (ex-data competing))))
                  (is (some #{:local-provider-owner-outstanding}
                            (keep #(-> % ex-data :reason) (take-while some? (iterate ex-cause competing)))))
                  (is (zero? @attempts))
                  (is (= :unissued-admission (:reason (refusal #(consume! competing-handle))))))
                (is (identical? token (xtdb/current-submission-policy-token node)))
                (is (= {:phase :fenced :in-flight 1} (xtdb/owned-submission-policy-state node token)))
                (deliver release true)
                (is (= :submission-policy-refused (:reason (deref @writer* 20000 ::writer-timeout))))
                (cleanup!))
              (is (identical? fault failure))))
          (is (= 1 @reached))
          (is (= :stopped (:status (lifecycle/status worker))))
          (is (zero? (:cycles (lifecycle/status worker))))
          (is (live/closed? (:gesso.live/system system)))
          (is ((:drained? (get system host/listener-key))))
          (is (thrown? java.io.IOException (#'private/status! client system)))
          (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-assets/runtime.js"}))))
          (is (not (xtdb/submission-policy-current? node token)))
          (is (nil? (xtdb/current-submission-policy-token node)))
          (is (thrown? Exception (xtdb/q-from node "SELECT 1")))
          (is (= :invalid-adapter-connectable
                 (:reason (refusal #(xtdb/execute-tx! adapter [[:put-docs :requests {:xt/id "late"}]])))))
          (is (= :private-activation-owner-not-current (:reason (refusal #(activate! owner)))))
          (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
          (is (= :retired-lifecycle (:reason (refusal #(lifecycle/restart-after-acquisition! worker {:worker-id "late"})))))
          (let [successor (consume! (issue!))
                next-system (:system successor) next-node (:xtdb/connectable next-system)
                next-worker (get next-system managed/handle-key)]
            (try
              (is (= before (retained-rows successor)))
              (is (= cut (history next-node)))
              (is (not (identical? token (xtdb/current-submission-policy-token next-node))))
              (is (= 503 (#'private/status! client next-system)))
              (is (zero? (:cycles (lifecycle/status next-worker))))
              (is (true? (activate! successor)))
              (is (= 200 (#'private/status! client next-system)))
              (when hold-writer?
                ;; A retained predecessor continuation may be invoked again;
                ;; it cannot retire the distinct active successor.
                (@cleanup*)
                (is (= 200 (#'private/status! client next-system)))
                (is (= :open (:phase (xtdb/owned-submission-policy-state
                                       next-node (xtdb/current-submission-policy-token next-node))))))
              (#'recovery/await-worker-state! next-worker #(and (= :idle (:status %))
                                                               (= (count pending) (:total-dispatch-accepted %))))
              (let [after (retained-rows successor)
                    rows (get after "gesso_live_outbox")
                    full (history next-node)]
                (is (= (dissoc before "gesso_live_outbox") (dissoc after "gesso_live_outbox")))
                (is (= (set (map :xt/id pending)) (set (map :xt/id rows))))
                (is (every? #(and (= :dispatch-accepted (:gesso.live.outbox/status %))
                                  (= "activation-retry" (:gesso.live.outbox/lease-owner %))) rows))
                (is (= (:clocked-replay-inputs cut) (vec (take (count (:clocked-replay-inputs cut)) (:clocked-replay-inputs full)))))
                (is (= :observed (:status full)))
                (is (= (* 2 (count pending)) (- (count (:clocked-replay-inputs full)) (count (:clocked-replay-inputs cut)))))
                (is (every? #(= :execute (get-in % [:clock :decision]))
                            (drop (count (:clocked-replay-inputs cut)) (:clocked-replay-inputs full))))
                (is (= :invalid-adapter-connectable
                       (:reason (refusal #(xtdb/execute-tx! adapter [[:put-docs :requests {:xt/id "late"}]])))))
                (is (= :private-activation-owner-not-current (:reason (refusal #(activate! owner)))))
                (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-assets/runtime.js"}))))
                (is (zero? (:cycles (lifecycle/status worker))))
                (is (= after (retained-rows successor)))
                (is (= full (history next-node))))
              (finally (boot/stop! successor)))))
        (finally
          (deliver release true)
          (when @writer* (deref @writer* 20000 ::writer-timeout))
          (boot/stop! owner))))))

(deftest interrupted-admitted-activation-retires-and-retries
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (interrupted-activation! options false))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest interrupted-admitted-cleanup-fences-successor-until-drained
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (interrupted-activation! options true))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- independent-completion! [options]
  (let [options (assoc-in options [:worker-options :poll-ms] 50)
        {:keys [report receipt]} (boot/prepare-candidate! options)
        assessment {:candidate-report report :binding {:artifact-binding {:receipt receipt}}
                    :requirements (requirements/describe!) :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        current (atom assessment) qualified? (atom true)
        owner (#'admission/consume! scope
               (#'admission/issue! scope (fn [] @current)
                #(when @qualified? (fixture-qualification %)) options))
        system (:system owner) worker (get system managed/handle-key)
        helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
        headers {:helper helper :reader {"fixture-principal" "reader"}
                 :denied (assoc helper "fixture-gate" "no")}
        complete! #(#'admission/complete! scope owner headers)
        before (retained-rows owner)]
    (try
      (is (false? (host/private-owner-active? system)))
      (is (= :unissued-admitted-installation
             (:reason (refusal #(#'admission/complete! scope (boot/read-private-installation! owner) headers)))))
      (is (= :wrong-admission-scope (:reason (refusal #(admission/complete-admitted! owner headers)))))
      (is (= :unissued-admitted-installation
             (:reason (refusal #(#'admission/complete! scope (with-meta owner {:copy true}) headers)))))
      (is (= :completion-owner-not-active (:reason (refusal complete!))))
      (is (= before (retained-rows owner)))
      (is (zero? (:cycles (lifecycle/status worker))))
      (is (true? (#'admission/activate! scope owner)))
      (is (host/private-owner-active? system))
      (is (false? (host/private-owner-active? (with-meta system {:copy true}))))
      (reset! qualified? false)
      (is (= :qualification-incomplete (:reason (refusal complete!))))
      (reset! qualified? true)
      (swap! current assoc :missing #{[:packet 60]})
      (is (= :candidate-changed-at-completion (:reason (refusal complete!))))
      (reset! current assessment)
      (is (= before (retained-rows owner)))
      ;; A change during the physical active-owner observation must refuse
      ;; before issuing any protected command.
      (let [observe boot/read-active-private-installation!]
        (with-redefs [boot/read-active-private-installation!
                      (fn [o] (let [observed (observe o)]
                                (swap! current assoc :missing #{[:packet 60]})
                                observed))]
          (is (= :candidate-changed-at-completion (:reason (refusal complete!))))))
      (reset! current assessment)
      (is (= before (retained-rows owner)))
      ;; The real fragment route can return the correct HTML without a
      ;; selected read witness. This must not qualify the completion gate.
      (let [observe frontier/observe-selected-projection]
        (with-redefs [frontier/observe-selected-projection
                      (fn [ctx render!] (dissoc (observe ctx render!) :basis))]
          (is (= :completion-reader-progression-mismatch
                 (:reason (refusal complete!))))))
      (is (= before (retained-rows owner)))
      (let [result (complete!)
            after (retained-rows owner)]
        (is (= :selected-completion-matched (:status result)))
        (is (= scope (:scope result)))
        (is (= (:binding assessment) (:binding result)))
        (is (= (str (lifecycle/lifecycle-reference worker)) (get-in result [:generation :worker-ref])))
        (is (= 200 (get-in result [:generation :http-status])))
        (is (= true (get-in result [:generation :completed-cycle?])))
        (is (= {:http-status 200 :fragment-status 200 :projection {:status :claimed :helper "helper-1"}
                :journal-count 1 :assignment-count 1} (get-in result [:completion :positive])))
        (is (= {:http-status 403 :observed-boundary :boundary/http-admission
                :protected-rows-unchanged? true :retained-history-unchanged? true}
               (get-in result [:completion :negative])))
        (is (= :not-issued (:operational-completion result) (:certificate result)))
        (is (= :none (:release-authority result)))
        (is (= 1 (count (get after "gesso_commands")) (count (get after "request_assignments"))))
        (is (= :nonfresh-completion-store (:reason (refusal complete!))))
        (is (= (dissoc after "gesso_live_outbox") (dissoc (retained-rows owner) "gesso_live_outbox"))))
      (finally (boot/stop! owner)))
    (is (false? (host/private-owner-active? system)))
    (is (= :completion-owner-not-active (:reason (refusal complete!))))))

(deftest independent-completion-requires-current-activated-owner
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (independent-completion! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(defn- try-public-release! [root bound attempt options evidence]
  ;; Do not replace the production issuer or skip the first refusing phase.
  (let [phase (volatile! :candidate)
        entered (atom [])
        enter! (fn [id] (vreset! phase id) (swap! entered conj id))]
    (try
      (enter! :candidate)
      (let [handle (admission/admit-operational! root bound attempt options evidence)]
        (enter! :installation)
        (let [owner (admission/install-admitted! handle)]
          (try
            (enter! :activation)
            (admission/activate-admitted! owner)
            (enter! :completion)
            {:entered @entered :completion (admission/complete-admitted! owner {})}
            (finally (boot/stop! owner)))))
      (catch clojure.lang.ExceptionInfo e
        {:entered @entered :refused-at @phase :error (ex-data e)}))))

(deftest public-release-preserves-earliest-real-refusal
  (#'combined/with-current-candidate!
   (fn [root bound input options]
     (let [attempt (run/evaluate-collected-attempt! bound root input)
           floor (requirements/describe!)
           origin (.getCanonicalPath (io/file root))
           selected (into {}
                          (for [[id packet] (:packets floor)
                                :let [job (first (sort (:selected-observation-jobs packet)))]
                                :when job]
                            [[:packet id] {:origin origin
                                           :observation (first (get-in input [:operational-markers
                                                                             (str (namespace job) "-" (name job))]))}]))
           offered (merge (submitted) selected)
           starts (atom 0)]
       (is (seq selected))
       (is (= (:required-evidence floor) (set (keys offered))))
       ;; The stopped basket is synthetic. It is deliberately sufficient for
       ;; selected matching, not for the independent production qualifier.
       (with-redefs [host/install-private! (fn [& _] (swap! starts inc)
                                             (throw (AssertionError. "Unexpected host acquisition")))]
         (let [full (try-public-release! root bound attempt options offered)
               report (get-in full [:error :assessment])
               duties (:source-duties floor)
               consumers (:source-duty-consumers floor)]
           (is (= (set (keys duties)) (set (keys consumers))))
           (doseq [[id locators] consumers]
             (is (seq locators) (str id))
             (doseq [locator locators]
               (is (var? (requiring-resolve locator)) (str locator))))
           (doseq [[id original] duties]
             (let [edge [:source-duty id]
                   missing (try-public-release! root bound attempt options (dissoc offered edge))
                   assessment (get-in missing [:error :assessment])]
               (is (= [:candidate] (:entered missing)))
               (is (= :candidate (:refused-at missing)))
               (is (= ::admission/admission-refused (get-in missing [:error :error/type])))
               (is (= :candidate-incomplete (get-in missing [:error :reason])))
               (is (= #{edge} (:missing assessment) (get-in assessment [:blockers :missing-original-duties])))
               (is (= :none (:release-authority assessment)))
               (is (= :not-issued (:candidate-admission assessment) (:certificate assessment)))
               (is (= {:requirement original :selected-consumers (get consumers id)
                       :submission :missing :qualification :open}
                      (get-in assessment [:source-duty-dispositions id])))
               (is (= (assoc-in (:source-duty-dispositions report) [id :submission] :missing)
                      (:source-duty-dispositions assessment)))
               (is (= (:binding report) (:binding assessment)))
               (is (= floor (:requirements assessment)))))
           ;; The original five premises are independently mandatory, even
           ;; when every historical job has a matching collected marker.
           (let [premises (:writer-premises floor)
                 marker (first (get-in input [:operational-markers "operational-job-writer-isolation-lifecycle"]))]
             (is (= (set (map first (writer/specifications))) (set (keys premises))))
             (doseq [[id proposition dependencies] (writer/specifications)]
               (let [edge [:writer-premise id]
                     original (get premises id)
                     missing (try-public-release! root bound attempt options (dissoc offered edge))
                     assessment (get-in missing [:error :assessment])]
                 (is (= [proposition] (:proposition original)))
                 (is (= dependencies (:dependencies original)))
                 (is (= [:candidate] (:entered missing)))
                 (is (= :candidate-incomplete (get-in missing [:error :reason])))
                 (is (= #{edge} (:missing assessment)))
                 (is (= :missing (get-in assessment [:writer-premise-dispositions id :submission])))
                 (is (= :none (:release-authority assessment)))))
             (is (map? marker))
             (let [historical (try-public-release! root bound attempt options
                                (merge offered (into {} (for [id (keys premises)]
                                                          [[:writer-premise id] {:origin origin :observation marker}]))))
                   assessment (get-in historical [:error :assessment])]
               (is (= [:candidate] (:entered historical)))
               (is (= :candidate-incomplete (get-in historical [:error :reason])))
               (is (= (zipmap (map #(vector :writer-premise %) (keys premises))
                              (repeat :historical-writer-fixture-not-deployment-evidence))
                      (get-in assessment [:blockers :evidence-subject-mismatches])))
               (is (every? #(= :open (:qualification %)) (vals (:writer-premise-dispositions assessment))))
               (is (= :none (:release-authority assessment))))
             (is (= premises (into {} (map (fn [[id row]] [id (:requirement row)]))
                                             (:writer-premise-dispositions report))))
             (is (every? #(= {:submission :reference-only :live-scope-match :not-performed
                              :premise-acceptance :not-performed :qualification :open}
                             (dissoc % :requirement))
                         (vals (:writer-premise-dispositions report)))))
           (doseq [result [full]]
             (is (= [:candidate] (:entered result)))
             (is (= :candidate (:refused-at result)))
             (is (= ::admission/admission-refused (get-in result [:error :error/type])))
             (is (= :none (get-in result [:error :assessment :release-authority])))
             (is (= :not-issued (get-in result [:error :assessment :candidate-admission])))
             (is (= :not-issued (get-in result [:error :assessment :certificate]))))
           (is (= :managed-collection-required (get-in full [:error :reason])))
           (is (= {:profile :operational-release-qualification-required} (:candidate-blockers report)))
           (is (= {:qualification :independent-evidence-not-verified} (:blockers report)))
           (is (= floor (:requirements report)))
           (is (= (:binding bound) (:binding report)))
           (is (= (into {} (for [[id original] duties]
                             [id {:requirement original :selected-consumers (get consumers id)
                                  :submission :reference-only :qualification :open}]))
                  (:source-duty-dispositions report)))
           (is (= 45 (count (:unverified report))))
           (is (= (:required-evidence floor) (:unverified report)))
           (is (= (into {} (map (fn [id] [id (if (contains? selected id)
                                               :current-selected-observation :reference-only)]))
                        (:required-evidence floor))
                  (:observation-dispositions report)))
           (is (= :independent-supported-constructor-and-rule-use-site-inventory
                  (get-in report [:requirements :source-duties :supported-public-constructors :missing])))
           ;; A refused assessment cannot be repurposed as a credential for
           ;; any subsequent public phase, even when all slots were offered.
           (is (= :unissued-admission (:reason (refusal #(admission/install-admitted! report)))))
           (is (= :unissued-admitted-installation (:reason (refusal #(admission/activate-admitted! report)))))
           (is (= :unissued-admitted-installation (:reason (refusal #(admission/complete-admitted! report {})))))
           (is (zero? @starts))))))))
