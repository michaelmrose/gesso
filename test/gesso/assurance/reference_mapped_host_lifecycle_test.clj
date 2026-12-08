(ns gesso.assurance.reference-mapped-host-lifecycle-test
  (:require [clojure.java.io :as io]
            [com.biffweb.xtdb :as biff]
            [xtdb.api :as raw]
            [xtdb.node :as xtn]
            [gesso.live.outbox.history-coverage :as audit]
            [gesso.live.outbox.initialization :as init]
            [gesso.live.outbox.read-frontier :as frontier]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-installed-writer-classification :as installed]
            [gesso.assurance.reference-writer-isolation :as isolation]
            [gesso.assurance.operational-job-observation :as job-observation]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-application-inventory :as app-inventory]
            [gesso.assurance.operational-release-applicability :as applicability]
            [gesso.assurance.operational-constructor-source :as constructor-source]
            [gesso.assurance.operational-claim-writers :as claim-writers]
            [gesso.assurance.operational-reservation-writers :as reservation-writers]
            [gesso.assurance.operational-reservation-initializer :as reservation-initializer]
            [gesso.assurance.operational-rule-readers :as rule-readers]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.assurance.reference-writer-classification :as writer-classification]
            [gesso.assurance.reference-xtdb-provider-contract :as provider-contract]
            [gesso.assurance.reference-xtdb-provider-trust :as provider-trust]
            [gesso.assurance.reference-mapped-outcome :as outcome]
            [gesso.live.outbox.writer-policy :as policy]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.claim-race-fixture :refer [mapping]]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.physical-correspondence :as correspondence]
            [gesso.model.inductive-plan :as induction])
  (:import [java.net InetAddress ServerSocket]
           [xtdb.api Xtdb]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(def ^:private required-writer-premises
  #{::isolation/database-owner-binding ::isolation/in-process-writer-exclusion
    ::isolation/external-writer-exclusion ::isolation/storage-and-log-writer-exclusion
    ::isolation/lifecycle-isolation})

(defn- check-premise-selection! [node admission isolated declaration release-scope accepted]
  (let [handle (:handle isolated)
        by-id (into {} (map (juxt #(get-in % [:assumption :id]) identity)) (:obligations isolated))
        declare! #(isolation/declare! node admission handle %)
        match! #(isolation/match-current-release-scope! node admission handle %)
        owner ::isolation/database-owner-binding]
    (is (= required-writer-premises (set (keys by-id))))
    (is (= (count required-writer-premises) (count (:obligations isolated))))
    (doseq [[id obligation] by-id]
      (let [fingerprint (:premise-fingerprint obligation)
            remove-id #(filterv (fn [p] (not= id (:id p))) %)
            replace-id #(mapv (fn [p] (if (= id (:id p)) (assoc p :proposition [:fixture/weakened]) p)) %)
            omitted (declare! (update declaration :premises remove-id))
            substituted (declare! (update declaration :premises replace-id))
            unmatched (match! (update release-scope :premise-fingerprints disj fingerprint))]
        (is (= (cond (= id owner) #{}
                     (= id ::isolation/lifecycle-isolation) (disj required-writer-premises id)
                     :else #{owner})
               (get-in obligation [:assumption :dependencies])) (str id))
        (is (= :open (:discharge-state obligation)) (str id))
        (is (contains? (:trusted-assumptions accepted) fingerprint) (str id))
        (doseq [[result expected] [[omitted :incorrect-isolation-premise-selection]
                                   [substituted :premise-mismatch]
                                   [unmatched :writer-isolation-release-scope-mismatch]]]
          (is (= :not-established (:status result)) (str id))
          (is (= expected (:reason result)) (str id))
          (is (= :none (:authority result)))
          (is (= :not-issued (:certificate result)))
          (is (nil? (:trusted-assumptions result))))))
    (is (= :incorrect-isolation-premise-selection
           (:reason (declare! (assoc declaration :acceptance :decline-open-premises)))))
    (is (= accepted (declare! declaration)))
    (is (= :current-release-scope-matched (:status (match! release-scope))))))

(defn- with-entered-refusal [f]
  ;; Pause after entry counting, before genuine mapped admission.
  (let [boundary #'xtdb/invoke-admitted-xtdb-api!
        original @boundary
        ops [[:put-docs :requests {:xt/id "unadmitted-drain-test"}]]
        entered (promise) proceed (promise)
        call (atom nil)
        launch! (fn [node]
                  (reset! call (future (reason #(xtdb/execute-tx! node ops))))
                  (is (= true (deref entered 10000 ::timeout))))]
    (with-redefs-fn {boundary (fn [api operation node entry tx-ops opts]
                                (when (= ops tx-ops)
                                  (deliver entered true)
                                  (when-not (true? (deref proceed 20000 false))
                                    (throw (ex-info "Test drain wait timed out" {}))))
                                (original api operation node entry tx-ops opts))}
      (fn []
        (try (f launch! proceed call ops)
             (finally (deliver proceed true)
                      (when @call (deref @call 20000 ::timeout))))))))

(deftest assembled-host-owns-mapped-activation-and-request-adapter
  (let [root (Files/createTempDirectory "gesso-mapped-host-root-" (make-array FileAttribute 0))
        source-id "assembled-mapped-root"
        source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admission (induction/build-inductive-mapped-admission! source)
        declarations (claim/outcome-declarations)
        fingerprint (:catalog-fingerprint (induction/describe-mapped-admission admission))
        cases (:cases (outcome/derive-cases! source declarations))
        classify! (fn [node a] (installed/derive! node a source declarations fingerprint cases))
        request-row {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
                     :request/location-id "l1"}
        member (fn [helper] {:xt/id helper :active true :revision 0 :created-at "t0" :updated-at "t0"})
        seed [[:put-docs :requests request-row] [:put-docs :memberships (member "helper-1") (member "helper-2")]]
        policy-events (atom [])
        contexts (atom [])
        lifecycle-observed (atom {})
        code-controls? (atom false)
        drain-request (atom nil)
        operations {:request/claim (fixture/trusted-operation :request/claim {:published-change-topics #{:request :request-assignment}})}
        surface [:main (fixture/rendered-operation-button (fixture/render-context operations) :request/claim "/operations/request/claim")]
        config {:xtdb-config {:log [:local {:path (str root "/log")}]
                              :storage [:local {:path (str root "/storage")}]}
                :source-id source-id :rules-context {} :live-options {}
                :stop-timeout-ms 500
                :provider-trust {:provider provider-contract/reviewed-provider
                                 :acceptance :trust-open-premises
                                 :premise-ids #{::provider-contract/decoded-assertions ::provider-contract/ordered-transaction-basis
                                                ::provider-contract/put-replacement ::provider-contract/commit-abort
                                                ::provider-contract/worker-clock ::provider-contract/pinned-read
                                                ::provider-contract/retained-history ::provider-contract/valid-time-boundaries}}
                :writer-isolation {:deployment-id :fixture/configured-owner
                                   :database-id :fixture/configured-database
                                   :isolation-boundary :fixture/configured-boundary
                                   :acceptance :trust-open-premises
                                   :premise-ids #{::isolation/database-owner-binding ::isolation/in-process-writer-exclusion
                                                  ::isolation/external-writer-exclusion ::isolation/storage-and-log-writer-exclusion
                                                  ::isolation/lifecycle-isolation}}
                :worker-options {:worker-id "mapped-host-root" :poll-ms 60000}
                :assembled-publication mapping
                :mapped-writer-policy {:admission admission :initializer seed
                                       :observe! #(swap! policy-events conj (:kind %))}}
        handler (fn [ctx]
                  (when (= "/drain-probe" (:uri ctx))
                    (let [{:keys [entered proceed]} @drain-request]
                      (deliver entered true)
                      (when-not (true? (deref proceed 30000 false))
                        (throw (ex-info "Request drain probe timed out" {})))))
                  (swap! contexts conj ctx)
                  (is (= [request-row] (xtdb/q-from ctx "SELECT * FROM requests")))
                  (g/html-response surface))]
    (try
      (fixture/with-surfaced-application
        {:operations operations :route-capabilities (fixture/route-capabilities operations)
         :rendered-surfaces {:board surface}}
        (fn [{:keys [assembly report]}]
          (is (some? assembly) (pr-str report))
          (when-not assembly (throw (ex-info "Fixture assembly failed" {})))
          (let [descriptor (:manifest (publication/profile! assembly mapping))
                inspect! (fn [started]
                           (let [node (:xtdb/connectable started)
                                 worker (get started managed/handle-key)
                                 ring-handler (:biff.ring/handler started)
                                 token (xtdb/current-submission-policy-token node)
                                 initial (correspondence/initialization-observation node admission)
                                 {:keys [observation capture]} (publication/capture-framed-submissions!
                                                                admission node #(ring-handler {:uri "/" :xtdb/connectable (Object.)
                                                                                               publication/preparation-key (Object.)}))
                                 ctx (peek @contexts)
                                 adapter (:xtdb/connectable ctx)
                                 observed (publication/read-framed-submission-observation! admission observation)
                                 history (coverage/observe-local-processed-retained-clocked-inputs! node)
                                 qualified (classify! node admission)
                                 isolated (isolation/prepare! node admission source declarations fingerprint cases
                                                              {:deployment-id :fixture/owner :database-id :fixture/database
                                                               :isolation-boundary :fixture/deployment})
                                 isolation-handle (:handle isolated)
                                 declaration {:scope (:scope isolated) :acceptance :trust-open-premises
                                              :premises (mapv :assumption (:obligations isolated))}
                                 accepted (isolation/declare! node admission isolation-handle declaration)
                                 release-scope {:scope (:scope isolated)
                                                :premise-fingerprints (set (map :premise-fingerprint (:obligations isolated)))}
                                 match-release! #(isolation/match-current-release-scope! node admission isolation-handle %)
                                 combined (host/adopt-implementation-trust! started source declarations)
                                 configured (:writer-isolation combined)
                                 provider (:provider-trust combined)
                                 binding (:original-clm-r2-binding combined)
                                 description (induction/describe-mapped-admission admission)
                                 join! (fn [i p] (#'host/compose-implementation-trust! description (:activation-root combined) i p))]
                             (is (= :conditional-configured-implementation-argument (:status combined)))
                             (is (= (:remaining-conditions binding) (:remaining-conditions combined)))
                             (is (= 39 (count (:remaining-conditions combined))))
                             (is (= (:original-open-obligations description) (:original-open-obligation-ids-by-operation binding)))
                             (is (= {:writer-isolation (:trusted-assumptions configured) :provider-trust (:trusted-assumptions provider)}
                                    (:trusted-assumptions-by-contract combined)))
                             (is (= :not-established (:universal-refinement combined) (:continuous-mediation combined)))
                             (is (= :not-performed (:proof-discharge combined)))
                             (is (= :open (:original-obligation-status combined)))
                             (is (= :related-not-entailing (:condition-link-semantics combined)))
                             (is (= :unissued-combined-trust-host
                                    (reason #(host/adopt-implementation-trust! (assoc started :forged true) source declarations))))
                             (is (= :unissued-combined-trust-host
                                    (reason #(host/adopt-implementation-trust! ctx source declarations))))
                             (with-redefs [host/adopt-provider-trust! (constantly provider)]
                               (is (= :combined-trust-boundary-replaced
                                      (reason #(host/adopt-implementation-trust! started source declarations)))))
                             (doseq [[i p] [[(assoc-in configured [:scope :catalog-fingerprint] "foreign") provider]
                                            [(assoc-in configured [:scope :activation-root :source-id] "foreign") provider]
                                            [(update configured :trusted-assumptions disj (first (:trusted-assumptions configured))) provider]
                                            [configured (assoc-in provider [:scope :remaining-conditions] #{})]
                                            [configured (assoc-in provider [:origin-report :contract :original-inventory :original-binding :original-open-obligation-ids-by-operation] {})]]]
                               (is (= :combined-trust-subject-or-premise-mismatch (reason #(join! i p)))))
                             (is (= :conditional-declared-provider-trust (:status provider)) (pr-str (dissoc provider :origin-report)))
                             (is (= :configured-local-host (:deployment-adoption provider)))
                             (is (= :open-owned-generation-at-adoption (:lifecycle-evidence provider)))
                             (is (= provider-contract/reviewed-provider (get-in provider [:scope :contract-scope :provider])))
                             (is (= 8 (count (:trusted-assumptions provider))))
                             (is (= :not-established (:provider-correspondence provider) (:loaded-provider-identity provider)
                                    (:deployment-isolation provider) (:writer-coverage provider)))
                             (is (= :not-performed (:proof-discharge provider)))
                             (is (= :unissued-provider-trust-host
                                    (reason #(host/adopt-provider-trust! (assoc started :forged true) source declarations))))
                             (is (= :unissued-provider-trust-host
                                    (reason #(host/adopt-provider-trust! ctx source declarations))))
                             (with-redefs [provider-trust/prepare! (constantly {})]
                               (is (= :provider-trust-host-boundary-replaced
                                      (reason #(host/adopt-provider-trust! started source declarations)))))
                             (is (= :conditional-declared-writer-isolation (:status configured)) (pr-str configured))
                             (is (= :configured-local-host (:deployment-adoption configured)))
                             (is (= :fixture/configured-owner (get-in configured [:scope :deployment-id])))
                             (is (= :fixture/configured-database (get-in configured [:scope :database-id])))
                             (is (= :fixture/configured-boundary (get-in configured [:scope :isolation-boundary])))
                             (is (= 5 (count (:trusted-assumptions configured))))
                             (is (= (get-in isolated [:scope :in-process-code])
                                    (get-in configured [:scope :in-process-code])))
                             (is (= :not-established (get-in configured [:scope :in-process-code :writer-exclusion])))
                             (when (compare-and-set! code-controls? false true)
                               (let [original (System/getProperty "java.class.path")
                                     extra (Files/createTempFile "writer-code-input-" ".jar" (make-array FileAttribute 0))]
                                 (try
                                   (System/setProperty "java.class.path" (str original java.io.File/pathSeparator extra))
                                   (is (= :writer-code-boundary-changed
                                          (reason #(host/adopt-writer-isolation! started source declarations))))
                                   (is (= :writer-code-boundary-changed (:reason (match-release! release-scope))))
                                   (is (= :writer-code-boundary-changed
                                          (:reason (isolation/declare! node admission isolation-handle declaration))))
                                   (finally
                                     (System/setProperty "java.class.path" original)
                                     (Files/deleteIfExists extra))))
                               (with-redefs [raw/execute-tx (constantly nil)]
                                 (is (= :writer-code-root-replaced (:reason (match-release! release-scope))))
                                 (is (= :writer-code-root-replaced
                                        (:reason (isolation/declare! node admission isolation-handle declaration)))))
                               (is (= :current-release-scope-matched (:status (match-release! release-scope)))))
                             (is (= :not-established (:writer-coverage configured) (:continuous-mediation configured)
                                    (:provider-correspondence configured)))
                             (is (= :not-performed (:proof-discharge configured)))
                             (is (= :unissued-writer-isolation-host
                                    (reason #(host/adopt-writer-isolation! (assoc started :forged true) source declarations))))
                             (is (= :unissued-writer-isolation-host
                                    (reason #(host/adopt-writer-isolation! ctx source declarations))))
                             (is (= :unissued-storage-trust-host
                                    (reason #(host/adopt-storage-trust! started nil))))
                             (with-redefs [isolation/prepare! (constantly {})]
                               (is (= :writer-isolation-host-boundary-replaced
                                      (reason #(host/adopt-writer-isolation! started source declarations)))))
                             (is (= :open-isolation-requirements (:status isolated)) (pr-str (dissoc isolated :handle)))
                             (is (= :conditional-declared-writer-isolation (:status accepted)) (pr-str accepted))
                             (let [matched (match-release! release-scope)]
                               (is (= :current-release-scope-matched (:status matched)))
                               (is (= (:scope isolated) (:scope matched)))
                               (is (= (:obligations isolated) (:obligations matched)))
                               (is (= (:premise-fingerprints release-scope) (:premise-fingerprints matched)))
                               (is (= :none (:authority matched) (:release-authority matched)))
                               (is (= :not-performed (:qualification matched) (:premise-acceptance matched)
                                      (:proof-discharge matched)))
                               (is (= :not-issued (:certificate matched))))
                             (doseq [other [(assoc-in release-scope [:scope :database-id] :fixture/other)
                                            (update-in release-scope [:scope :protected-store-tables] disj :gesso_live_outbox)
                                            (update-in release-scope [:scope] dissoc :reviewed-sources)
                                            (update-in release-scope [:scope] dissoc :in-process-code)
                                            (update release-scope :premise-fingerprints disj (first (:premise-fingerprints release-scope)))
                                            accepted]]
                               (is (= :writer-isolation-release-scope-mismatch (:reason (match-release! other)))))
                             (is (= :unissued-writer-isolation-scope
                                    (:reason (isolation/match-current-release-scope! node admission (Object.) release-scope))))
                             (is (= :unissued-writer-isolation-scope
                                    (:reason (isolation/match-current-release-scope! (Object.) admission isolation-handle release-scope))))
                             (is (= 5 (count (:trusted-assumptions accepted))))
                             (check-premise-selection! node admission isolated declaration release-scope accepted)
                             (is (= :explicit-declaration-only (:premise-acceptance accepted)))
                             (is (= :not-established (:writer-coverage accepted) (:continuous-mediation accepted)
                                    (:provider-correspondence accepted) (:deployment-authentication accepted)))
                             (is (= :not-performed (:proof-discharge accepted)))
                             (is (every? #(= :open (:discharge-state %)) (:obligations accepted)))
                             (is (= :unissued-writer-isolation-scope
                                    (:reason (isolation/declare! (Object.) admission isolation-handle declaration))))
                             (is (= :unissued-writer-isolation-scope
                                    (:reason (isolation/declare! node admission (Object.) declaration))))
                             (is (= :incorrect-isolation-premise-selection
                                    (:reason (isolation/declare! node admission isolation-handle (update declaration :premises pop)))))
                             (is (= :incorrect-isolation-premise-selection
                                    (:reason (isolation/declare! node admission isolation-handle
                                                                (assoc-in declaration [:scope :database-id] :fixture/other)))))
                             (is (= :conditional-current-installed-writer-classification (:status qualified)) (pr-str qualified))
                             (is (= :complete (:declared-alternative-coverage qualified)))
                             ;; Inspect the actual provider's bound listener, not just
                             ;; the declared config. The Clojure API needs pgwire.
                             (is (pos? (.getServerPort ^Xtdb node)))
                             (is (= -1 (.getFlightSqlPort ^Xtdb node)))
                             (is (.isLoopbackAddress
                                  (.getInetAddress ^ServerSocket
                                                   (get-in node [:system :xtdb.pgwire/server
                                                                 :read-write :accept-socket]))))
                             (is (= :open (:owned-policy-phase qualified)))
                             (is (= :open-owned-generation-at-qualification (:lifecycle-evidence qualified)))
                             (is (= :not-established (:continuous-mediation qualified)))
                             (is (= :open (:phase (xtdb/owned-submission-policy-state node token))))
                             (with-redefs [xtdb/owned-submission-policy-state (constantly {:phase :open :in-flight 0})]
                               (is (= :installed-classification-boundary-replaced (:reason (classify! node admission)))))
                             (is (= 8 (count (:alternative-identities qualified))))
                             (let [{:keys [mediated unmediated-paths required-open-premises] :as account} (:ingress-account qualified)]
                               (is (= :deployment-isolation-required (:status account)))
                               (is (= :reviewed-ingress-not-exhaustive (:inventory-scope account)))
                               (is (= #{:requests :request_assignments :memberships :gesso_commands
                                        :gesso_initializations :gesso_publication_manifests
                                        :gesso_transition_evidence :gesso_live_outbox} (:protected-store-tables account)))
                               (doseq [report [isolated accepted configured]]
                                 (is (= (:protected-tables qualified) (get-in report [:scope :protected-tables])))
                                 (is (= (:protected-store-tables account) (get-in report [:scope :protected-store-tables])))
                                 (is (= (writer-classification/checked-reviewed-sources!)
                                        (:reviewed-sources qualified)
                                        (get-in report [:scope :reviewed-sources])))
                                 (is (every? #(= (:scope report) (get-in % [:assumption :subject :interface]))
                                             (:obligations report))))
                               (is (= :incorrect-isolation-premise-selection
                                      (:reason (isolation/declare! node admission isolation-handle
                                                                  (update declaration :scope dissoc :protected-store-tables)))))
                               (is (= :incorrect-isolation-premise-selection
                                      (:reason (isolation/declare! node admission isolation-handle
                                                                  (update-in declaration [:scope :protected-store-tables] disj :gesso_live_outbox)))))
                               (let [path "gesso/live/outbox/host.clj"
                                     digest @#'writer-classification/source-digest]
                                 (is (= :incorrect-isolation-premise-selection
                                        (:reason (isolation/declare! node admission isolation-handle
                                                                    (update-in declaration [:scope :reviewed-sources] dissoc path)))))
                                 (with-redefs [writer-classification/source-digest
                                               (fn [p] (if (= p path) "stale" (digest p)))]
                                   (is (= :unreviewed-writer-policy-source
                                          (:reason (isolation/declare! node admission isolation-handle declaration))))
                                   (is (= :unreviewed-writer-policy-source (:reason (match-release! release-scope)))))
                                 (with-redefs [writer-classification/checked-reviewed-sources! (constantly {})]
                                   (is (= :writer-isolation-boundary-replaced
                                          (:reason (isolation/declare! node admission isolation-handle declaration)))))
                                 (is (= :conditional-declared-writer-isolation
                                        (:status (isolation/declare! node admission isolation-handle declaration)))))
                               (is (= 4 (count (:alternatives mediated)) (count (:read-only-alternatives mediated))))
                               (is (= (:reviewed-policy-branches qualified) (:policy-branches mediated)))
                               (is (= #{:requests :memberships} (get-in mediated [:initializer :seed-write-tables])))
                               (is (= #{:requests :memberships :gesso_initializations} (get-in mediated [:initializer :write-tables])))
                               (is (= #{:requests :request_assignments :memberships :gesso_commands
                                        :gesso_live_outbox :gesso_transition_evidence} (get-in mediated [:initializer :empty-table-guards])))
                               (is (= (get-in config [:writer-isolation :premise-ids]) required-open-premises))
                               (is (= #{:raw-provider :alternate-connectable :biff-execute :biff-submit}
                                      (into #{} (keep (fn [[k v]] (when (= :known-owner-bypass (:status v)) k))) unmediated-paths)))
                               (is (every? required-open-premises (map :premise (vals unmediated-paths))))
                               (is (= :not-established (:closure account)))
                               (is (= :none (:authority account))))
                             (is (= :not-established (:writer-coverage qualified) (:universal-refinement qualified)))
                             (is (= :not-performed (:proof-discharge qualified)))
                             (is (= (select-keys initial [:source-id :manifest-tx-id :initialization-tx-id :system-time :initialization-fingerprint])
                                    (:activation-root qualified)))
                             (is (= :missing-current-mapped-activation (:reason (classify! node (induction/build-inductive-mapped-admission! source)))))
                             (is (= :not-established (:status (installed/derive! node admission source declarations "foreign" cases))))
                             (with-redefs [policy/activated-policy-root (constantly nil)]
                               (is (= :installed-classification-boundary-replaced (:reason (classify! node admission)))))
                             (is (= 200 (get-in capture [:result :status])))
                             (is (= :matched-local-policy-window (:policy-window capture)))
                             (is (some? token))
                             (is (not (identical? node adapter)))
                             (is (xtdb/same-connectable? node adapter))
                             (is (identical? adapter (:biff.xtdb/node ctx)))
                             (is (not (contains? ctx publication/preparation-key)))
                             (is (identical? (:gesso.live/system started) (:gesso.live/system ctx)))
                             (is (some? worker))
                             (is (= source-id (:source-id (lifecycle/status worker))))
                             (is (= :matched (:manifest-envelope initial) (:initialization-envelope initial)))
                             (is (= initial (get-in observed [:activation-root :observation])))
                             (is (= {:initializer seed :descriptor descriptor} (get-in observed [:activation-root :root])))
                             (is (= [{:xt/id source-id :profile-version 1 :descriptor descriptor}]
                                    (xtdb/q node "SELECT * FROM gesso_publication_manifests")))
                             (is (= :observed (:status history)))
                             (let [inputs (:clocked-replay-inputs history)]
                               (is (= 3 (count inputs)))
                               (is (= (:transaction-ids history)
                                      (mapv #(get-in % [:transaction :tx-id]) inputs)))
                               (is (= (claim/schema-ops) (get-in (first inputs) [:transaction :ops])))
                               (is (every? #(= :execute (get-in % [:clock :decision])) inputs))
                               (is (= [(:manifest-tx-id initial) (:initialization-tx-id initial)]
                                      (mapv #(get-in % [:transaction :tx-id]) (rest inputs)))))
                             (is (= :submission-policy-refused
                                    (reason #(xtdb/execute-tx! adapter [[:put-docs :requests (assoc request-row :status :claimed)]]))))
                             (is (= [request-row] (xtdb/q adapter "SELECT * FROM requests")))
                             {:node node :worker worker :live (:gesso.live/system started) :handler ring-handler
                              :configured-scope (:scope configured) :configured-assumptions (:trusted-assumptions configured)
                              :provider-scope (:scope provider) :provider-assumptions (:trusted-assumptions provider)
                              :scope-match (match-release! release-scope)
                              :adapter adapter :token token :isolation-handle isolation-handle :declaration declaration :release-scope release-scope :initial initial :observation observation :history history}))
                run! (fn [previous]
                       (let [started (host/start! assembly handler config)]
                         (try
                           (let [{:keys [node adapter token] :as result} (inspect! started)]
                             (when previous
                               (is (not (identical? node (:node previous))))
                               (is (= :unissued-writer-isolation-scope
                                      (:reason (isolation/declare! node admission (:isolation-handle previous) (:declaration previous)))))
                               (is (= :unissued-writer-isolation-scope
                                      (:reason (isolation/match-current-release-scope! node admission (:isolation-handle previous) (:release-scope previous)))))
                               (is (= :incorrect-isolation-premise-selection
                                      (:reason (isolation/declare! node admission (:isolation-handle result) (:declaration previous)))))
                               (is (= :writer-isolation-release-scope-mismatch
                                      (:reason (isolation/match-current-release-scope! node admission (:isolation-handle result) (:release-scope previous)))))
                               (is (= :conditional-declared-writer-isolation
                                      (:status (isolation/declare! node admission (:isolation-handle result) (:declaration result))))))
                             ;; The first retirement interval precedes the native writer
                             ;; fence. The captured request can still read the same store;
                             ;; a provider-local diagnostic is not a live host credential.
                             (let [entered (promise) proceed (promise)
                                   _ (reset! drain-request {:entered entered :proceed proceed})
                                   response (future ((:handler result) {:uri "/drain-probe"}))]
                               (try
                                 (is (= true (deref entered 10000 ::timeout)))
                                 (is (= :request-drain-timed-out (reason #(host/stop! started))))
                                 (is (= 503 (:status ((:handler result) {:uri "/"}))))
                                 (is (false? (live/closed? (:live result))))
                                 (is (identical? token (xtdb/current-submission-policy-token node)))
                                 (is (= :open (:phase (xtdb/owned-submission-policy-state node token))))
                                 (is (= :writer-isolation-host-retired
                                        (reason #(host/adopt-writer-isolation! started source declarations))))
                                 (is (= :provider-trust-host-retired
                                        (reason #(host/adopt-provider-trust! started source declarations))))
                                 (is (= :combined-trust-host-retired
                                        (reason #(host/adopt-implementation-trust! started source declarations))))
                                 (let [match (isolation/match-current-release-scope!
                                              node admission (:isolation-handle result) (:release-scope result))]
                                   (is (= :current-release-scope-matched (:status match)))
                                   (is (= required-writer-premises
                                          (set (map #(get-in % [:assumption :id]) (:obligations match)))))
                                   (is (every? #(= :open (:discharge-state %)) (:obligations match)))
                                   (is (= :not-performed (:qualification match) (:proof-discharge match)))
                                   (is (= :none (:release-authority match) (:authority match)))
                                   (swap! lifecycle-observed assoc :request-drain-scope
                                          (select-keys match [:status :qualification :release-authority])))
                                 (finally
                                   (deliver proceed true)
                                   (is (= 200 (:status (deref response 10000 {}))))
                                   (reset! drain-request nil))))
                             (with-entered-refusal
                               (fn [launch! proceed call ops]
                                 (launch! adapter)
                                 (is (= :owned-submission-drain-timeout (reason #(host/stop! started))))
                                 (is (identical? token (xtdb/current-submission-policy-token node)))
                                 (is (= {:phase :fenced :in-flight 1} (xtdb/owned-submission-policy-state node token)))
                                 (is (= :installed-owned-policy-not-open (:reason (classify! node admission))))
                                 (is (= :combined-trust-host-retired
                                        (reason #(host/adopt-implementation-trust! started source declarations))))
                                 (is (= :provider-trust-host-retired
                                        (reason #(host/adopt-provider-trust! started source declarations))))
                                 (is (= :writer-isolation-host-retired
                                        (reason #(host/adopt-writer-isolation! started source declarations))))
                                 (is (= :writer-isolation-generation-not-open
                                        (:reason (isolation/declare! node admission (:isolation-handle result) (:declaration result)))))
                                 (is (= :writer-isolation-generation-not-open
                                        (:reason (isolation/match-current-release-scope! node admission (:isolation-handle result) (:release-scope result)))))
                                 (is (= [{:x 1}] (xtdb/q node "SELECT 1 AS x")))
                                 (is (= :owned-submission-fenced (reason #(xtdb/execute-tx! adapter ops))))
                                 (is (= 503 (:status ((:biff.ring/handler started) {:uri "/"}))))
                                 (deliver proceed true)
                                 (is (= :submission-policy-refused (deref @call 20000 ::timeout)))))
                             result)
                           (finally (host/stop! started)))))
                _ (let [calls (atom 0)]
                    (doseq [[opts expected]
                            [[{:server {:host "*"}} :mapped-provider-requires-loopback-pgwire]
                             [{:server {:host (InetAddress/getByName "0.0.0.0")}} :mapped-provider-requires-loopback-pgwire]
                             [{:xtdb.pgwire/server {:host "*"}} :mapped-provider-requires-loopback-pgwire]
                             [{:server nil} :mapped-provider-requires-loopback-pgwire]
                             [{:server {:port -1}} :mapped-provider-requires-loopback-pgwire]
                             [{:flight-sql {:port 0}} :mapped-provider-flight-sql-unsupported]]]
                      (let [error (with-redefs [xtn/start-node (fn [& _]
                                                               (swap! calls inc)
                                                               (throw (ex-info "Unexpected provider acquisition" {})))]
                                    (try (host/start! assembly handler (update config :xtdb-config merge opts))
                                         nil
                                         (catch Throwable e e)))
                            reasons (keep #(-> % ex-data :reason)
                                          (take-while some? (iterate ex-cause error)))]
                        (is (some #{expected} reasons) (pr-str [opts reasons]))))
                    (is (zero? @calls)))
                _ (let [calls (atom 0)]
                    (with-redefs [xtn/start-node (fn [& _]
                                                   (swap! calls inc)
                                                   (throw (ex-info "Unexpected provider acquisition" {})))]
                      (doseq [id required-writer-premises]
                        (is (= :invalid-writer-isolation
                               (reason #(host/start! assembly handler
                                                     (update-in config [:writer-isolation :premise-ids] disj id)))) (str id)))
                      (is (= :invalid-writer-isolation
                             (reason #(host/start! assembly handler
                                                   (assoc-in config [:writer-isolation :acceptance] :decline-open-premises))))))
                    (is (zero? @calls)))
                first-run (run! nil)]
            (is (= [:manifest :initializer] @policy-events))
            (is (= :stopped (:status (lifecycle/status (:worker first-run)))))
            (is (live/closed? (:live first-run)))
            (is (= 503 (:status ((:handler first-run) {:uri "/"}))))
            (is (= :invalid-adapter-connectable (reason #(xtdb/q (:adapter first-run) "SELECT 1"))))
            (is (nil? (correspondence/initialization-observation (:node first-run) admission)))
            (is (= :not-established (:status (classify! (:node first-run) admission))))
            (is (nil? (xtdb/owned-submission-policy-state (:node first-run) (:token first-run))))
            (is (= :writer-isolation-generation-not-open
                   (:reason (isolation/declare! (:node first-run) admission (:isolation-handle first-run) (:declaration first-run)))))
            (is (= :writer-isolation-generation-not-open
                   (:reason (isolation/match-current-release-scope! (:node first-run) admission (:isolation-handle first-run) (:release-scope first-run)))))
            (with-entered-refusal
              (fn [launch! proceed call ops]
                (let [opened (atom nil)
                      original-register xtdb/register-owned-submission-policy!
                      failure (with-redefs [xtdb/register-owned-submission-policy!
                                            (fn [node admit?]
                                              (reset! opened node)
                                              (original-register node admit?))
                                            live/create (fn [& _]
                                                          (launch! @opened)
                                                          (throw (ex-info "Test startup failure" {})))]
                                (try (host/start! assembly handler config) nil
                                     (catch clojure.lang.ExceptionInfo e (ex-data e))))
                      cleanup (:cleanup/handle failure)]
                  (try
                    (is (= :gesso.live.outbox/checked-startup-failed (:error/type failure)))
                    (is (= :blocked (:rollback/status failure)))
                    (is (= host/xtdb-module-id (:rollback/blocked-module-id failure)))
                    (is (= [{:x 1}] (xtdb/q @opened "SELECT 1 AS x")))
                    (is (= :owned-submission-fenced (reason #(xtdb/execute-tx! @opened ops))))
                    (finally
                      (deliver proceed true)
                      (is (= :submission-policy-refused (deref @call 20000 ::timeout)))
                      (when cleanup
                        (is (= :drained (:status (managed/retry-startup-cleanup! cleanup)))))))
                  (is (nil? (xtdb/current-submission-policy-token @opened)))
                  (is (thrown? Exception (xtdb/q @opened "SELECT 1 AS x"))))))
            ;; A startup-selected trust declaration cannot survive a changed
            ;; observed classpath introduced by the pre-traffic callback.
            (let [original (System/getProperty "java.class.path")
                  extra (Files/createTempFile "writer-code-startup-" ".jar" (make-array FileAttribute 0))
                  callback (atom false)]
              (try
                (is (= :writer-code-boundary-changed
                       (reason #(let [owner (host/start! assembly handler
                                                        (assoc config :pre-traffic-check!
                                                               (fn [system]
                                                                 (reset! callback true)
                                                                 (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
                                                                 (System/setProperty "java.class.path" (str original java.io.File/pathSeparator extra))
                                                                 true)))]
                                  (host/stop! owner)))))
                (is @callback)
                (finally
                  (System/setProperty "java.class.path" original)
                  (Files/deleteIfExists extra))))
            (let [second-run (run! first-run)]
              (is (= [:manifest :initializer] @policy-events))
              (is (not (identical? (:token first-run) (:token second-run))))
              (is (not= (:provider-scope first-run) (:provider-scope second-run)))
              (is (= (:provider-assumptions first-run) (:provider-assumptions second-run)))
              (is (not= (:configured-scope first-run) (:configured-scope second-run)))
              (is (not= (:configured-assumptions first-run) (:configured-assumptions second-run)))
              (is (= (:history first-run) (:history second-run)))
              (is (= (:initial first-run) (:initial second-run)))
              (is (= (:initial first-run)
                     (get-in (publication/read-framed-submission-observation! admission (:observation first-run))
                             [:activation-root :observation])))
              (is (= :invalid-adapter-connectable (reason #(xtdb/q (:adapter second-run) "SELECT 1"))))
              (let [retired (fn [run] (:reason (isolation/match-current-release-scope!
                                               (:node run) admission (:isolation-handle run) (:release-scope run))))
                    matches (mapv :scope-match [first-run second-run])
                    selected-keys [:status :qualification :release-authority :premise-acceptance
                                   :proof-discharge :authority :certificate]
                    report {:fresh (select-keys (first matches) selected-keys)
                            :retained (select-keys (second matches) selected-keys)
                            :fresh-retired (retired first-run) :retained-retired (retired second-run)
                            :distinct-scope-refs? (not= (get-in (first matches) [:scope :scope-ref])
                                                        (get-in (second matches) [:scope :scope-ref]))
                            :distinct-premise-fingerprints? (not= (:premise-fingerprints (first matches))
                                                                (:premise-fingerprints (second matches)))
                            :retained-history-matched? (= (:history first-run) (:history second-run))
                            :release-authority :none}]
                (is (= :writer-isolation-generation-not-open (:fresh-retired report) (:retained-retired report)))
                (is (true? (:distinct-scope-refs? report)))
                (is (true? (:distinct-premise-fingerprints? report)))
                (swap! lifecycle-observed merge report)))
            ;; Final disposable generation: deliberately misuse owner-only
            ;; capabilities. Do not contaminate the positive restart checks.
            (let [original (System/getProperty "java.class.path")
                  extra (Files/createTempFile "writer-code-activation-" ".jar" (make-array FileAttribute 0))
                  change? (atom true)
                  checks (atom 0)
                  started (host/install-private!
                           assembly handler
                           (assoc config
                                  :pre-traffic-check! (fn [system]
                                                        (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
                                                        true)
                                  :private-activation-check!
                                  (fn [_]
                                    (swap! checks inc)
                                    (when @change?
                                      (System/setProperty "java.class.path" (str original java.io.File/pathSeparator extra)))
                                    true)))]
              (try
                (let [node (:xtdb/connectable started)
                      worker (get started managed/handle-key)
                      handler (:biff.ring/handler started)
                      before (coverage/observe-local-processed-retained-clocked-inputs! node)]
                  (is (= :observed (:status before)))
                  (is (= 503 (:status (handler {:uri "/"}))))
                  (is (= :writer-code-boundary-changed
                         (reason #(host/activate-private-for-probe! started (constantly true)))))
                  (is (= 1 @checks))
                  (is (false? (host/private-owner-active? started)))
                  (is (= 503 (:status (handler {:uri "/"}))))
                  (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                  (is (zero? (:cycles (lifecycle/status worker))))
                  (is (= before (coverage/observe-local-processed-retained-clocked-inputs! node)))
                  (is (= :writer-code-boundary-changed
                         (reason #(host/adopt-writer-isolation! started source declarations))))
                  (System/setProperty "java.class.path" original)
                  (reset! change? false)
                  (is (true? (host/activate-private-for-probe! started (constantly true))))
                  (is (= 2 @checks))
                  (is (host/private-owner-active? started))
                  (is (= 200 (:status (handler {:uri "/"}))))
                  (is (= before (coverage/observe-local-processed-retained-clocked-inputs! node))))
                (let [node (:xtdb/connectable started)
                      {:keys [adapter]} (inspect! started)
                      checked (induction/check-mapped-initialization! admission seed)
                      initializer (init/transaction source-id seed #{:requests :request_assignments :memberships} checked)
                      read! #(frontier/q-from! node "SELECT * FROM requests")
                      markers! #(frontier/q-from! node "SELECT * FROM gesso_initializations")
                      markers (markers!)
                      put (fn [n] [[:put-docs :requests (assoc request-row :revision n)]])]
                  (is (= [(init/marker source-id checked)] markers))
                  (doseq [ops [seed initializer (put 9)] provider [node adapter]]
                    (is (= :submission-policy-refused (reason #(xtdb/execute-tx! provider ops)))))
                  (is (thrown? Exception (raw/execute-tx adapter (put 9))))
                  (is (= [request-row] (read!)))
                  (is (= markers (markers!)))
                  (is (empty? (:steps (audit/audit! node admission 16))))
                  (is (some? (raw/execute-tx node (put 1))))
                  (is (= [(assoc request-row :revision 1)] (read!)))
                  (with-open [conn (.getConnection ^javax.sql.DataSource node)]
                    (is (nil? (xtdb/current-submission-policy-token conn)))
                    (is (some? (:tx-result (xtdb/execute-tx! conn (put 2)))))
                    (is (= [(assoc request-row :revision 2)] (read!))))
                  ;; SQL avoids Biff document validation, not mapped admission.
                  (is (some? (:tx-id (biff/execute-tx {:biff.xtdb/node node}
                                                     [["UPDATE requests SET revision = 3 WHERE _id = 'r1'"]]))))
                  (is (= [(assoc request-row :revision 3)] (read!)))
                  (is (some? (:tx-id (biff/submit-tx {:biff.xtdb/node node}
                                                    [["UPDATE requests SET revision = 0 WHERE _id = 'r1'"]]))))
                  (is (= [request-row] (read!)))
                  (is (= markers (markers!)))
                  (is (= [:manifest :initializer] @policy-events))
                  (let [observed (audit/audit! node admission 16)
                        classification (classify! node admission)]
                    (is (= :unclassified-steps (:status observed)))
                    (is (= (repeat 4 :unclassified) (map :classification (:steps observed))))
                    (is (= :none (:authority observed)))
                    (is (= :not-established (:writer-coverage classification)
                           (:continuous-mediation classification) (:universal-refinement classification)))
                    (is (= :not-performed (:proof-discharge classification)))
                    (is (= :deployment-isolation-required (get-in classification [:ingress-account :status])))
                    (is (= :known-owner-bypass (get-in classification [:ingress-account :unmediated-paths :raw-provider :status])))
                    (is (= :not-established (get-in classification [:ingress-account :closure])))
                    (swap! lifecycle-observed assoc :bypass-history (:status observed)
                           :unclassified-count (count (filter #(= :unclassified (:classification %)) (:steps observed))))))
                (finally
                  (System/setProperty "java.class.path" original)
                  (Files/deleteIfExists extra)
                  (host/stop! started)))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))
    (let [id :operational-job/writer-isolation-lifecycle
          context (job-observation/current-context)]
      (when (= id (:job-id context))
        (let [binding (:binding context)
              report {:scope :reviewed-immutable-submission-v1
                      :run-fingerprint (:run-fingerprint binding)
                      :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-immutable-submission-v1))}
              frame-report {:scope :reviewed-atomic-frame-v1
                            :run-fingerprint (:run-fingerprint binding)
                            :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-atomic-frame-v1))}
              lifecycle-report {:scope :reviewed-host-lifecycle-v1
                                :run-fingerprint (:run-fingerprint binding)
                                :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-host-lifecycle-v1))}
              origins (providers/observe! binding :host)
              provider-report {:origins origins :tests (reader-job/observe-selected-tests! providers/required-tests)}
              inventory-before (app-inventory/observe! binding)
              inventory-report (assoc inventory-before :tests (reader-job/observe-selected-tests! app-inventory/required-tests))
              release-report {:scope :reviewed-release-decisions-v1
                              :run-fingerprint (:run-fingerprint binding)
                              :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-release-decisions-v1))}
              issuer-cut (applicability/observe! (System/getProperty "user.dir") binding)
              mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
              admission (induction/build-inductive-mapped-admission! mapped)
              proof (applicability/proof-cut (induction/require-current-mapped-admission! admission mapped))
              applicability-report {:scope :reviewed-release-applicability-v1 :source issuer-cut
                                    :conditional-induction proof
                                    :tests (reader-job/observe-selected-tests! applicability/required-tests)}
              release-lifecycle-report {:scope :reviewed-release-lifecycle-v1
                                        :run-fingerprint (:run-fingerprint binding)
                                        :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-release-lifecycle-v1))}
              completion-report {:scope :reviewed-release-completion-v1
                                 :run-fingerprint (:run-fingerprint binding)
                                 :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-release-completion-v1))}
              constructor-before (constructor-source/observe! binding)
              constructor-report (assoc constructor-before :tests
                                        (reader-job/observe-selected-tests! constructor-source/required-tests))
              writers-before (claim-writers/observe! binding)
              writers-report (assoc writers-before :tests
                                    (reader-job/observe-selected-tests! claim-writers/required-tests))
              reservation-before (reservation-writers/observe! binding)
              reservation-report (assoc reservation-before :tests
                                         (reader-job/observe-selected-tests! reservation-writers/required-tests))
              initializer-before (reservation-initializer/observe! binding)
              initializer-report (assoc initializer-before :tests
                                         (reader-job/observe-selected-tests! reservation-initializer/required-tests))]
          (when-not (floors/complete-report? :reviewed-immutable-submission-v1 report binding)
            (throw (ex-info "Incomplete immutable submission observations." {})))
          (when-not (floors/complete-report? :reviewed-atomic-frame-v1 frame-report binding)
            (throw (ex-info "Incomplete atomic frame observations." {})))
          (when-not (floors/complete-report? :reviewed-host-lifecycle-v1 lifecycle-report binding)
            (throw (ex-info "Incomplete host lifecycle observations." {})))
          (when-not (and (= inventory-before (app-inventory/observe! binding))
                         (app-inventory/complete-report? inventory-report binding))
            (throw (ex-info "Incomplete original application inventory observations." {})))
          (when-not (floors/complete-report? :reviewed-release-decisions-v1 release-report binding)
            (throw (ex-info "Incomplete original release decision observations." {})))
          (when-not (and (= issuer-cut (applicability/observe! (System/getProperty "user.dir") binding))
                         (= proof (applicability/proof-cut (induction/require-current-mapped-admission! admission mapped)))
                         (rule-readers/complete-tests? applicability/required-test-ids (:tests applicability-report)))
            (throw (ex-info "Incomplete release applicability observations." {})))
          (when-not (floors/complete-report? :reviewed-release-lifecycle-v1 release-lifecycle-report binding)
            (throw (ex-info "Incomplete physical release lifecycle observations." {})))
          (when-not (floors/complete-report? :reviewed-release-completion-v1 completion-report binding)
            (throw (ex-info "Incomplete release completion observations." {})))
          (when-not (and (= constructor-before (constructor-source/observe! binding))
                         (constructor-source/complete-report? binding constructor-report))
            (throw (ex-info "Incomplete original constructor source observations." {})))
          (when-not (and (= writers-before (claim-writers/observe! binding))
                         (claim-writers/matches? binding writers-report))
            (throw (ex-info "Incomplete original Claim writer observations." {})))
          (when-not (and (= reservation-before (reservation-writers/observe! binding))
                         (reservation-writers/matches? binding reservation-report))
            (throw (ex-info "Incomplete original Reservation writer observations." {})))
          (when-not (and (= initializer-before (reservation-initializer/observe! binding))
                         (reservation-initializer/matches? binding initializer-report))
            (throw (ex-info "Incomplete original Reservation initializer observations." {})))
          (job-observation/emit! id {:lifecycle @lifecycle-observed
                                     :reservation-initializer initializer-report
                                     :reservation-writers reservation-report
                                     :claim-writers writers-report
                                     :constructor-source constructor-report
                                     :release-completion completion-report
                                     :release-lifecycle release-lifecycle-report
                                     :release-applicability applicability-report
                                     :release-decisions release-report
                                     :application-inventory inventory-report :immutable-submission report
                                     :atomic-frame frame-report :host-lifecycle lifecycle-report
                                     :provider-profile (if (and (= origins (providers/observe! binding :host))
                                                                (providers/complete-host-report? binding provider-report))
                                                         provider-report
                                                         (throw (ex-info "Incomplete provider profile." {})))}))))))


(deftest arbitrary-registered-policy-cannot-supply-mapped-activation
  (let [node (Object.)
        admission (Object.)
        admit? (constantly true)
        release (xtdb/register-submission-policy! node admit?)
        token (xtdb/submission-policy-token node admit?)]
    (try
      (correspondence/record-activation! node admit? token admission
                                         {:source-id "forged"} {:initializer [] :descriptor "forged"})
      (is (some? (correspondence/activation-root node admission token)))
      (is (nil? (policy/activated-policy-root node admission token)))
      (is (= :missing-current-mapped-activation
             (:reason (installed/derive! node admission {} {} "foreign" {}))))
      (finally (release)))))
