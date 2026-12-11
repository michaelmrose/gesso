(ns gesso.assurance.reference-mapped-host-recovery-test
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.xml :as xml]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as example-model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.claim-reader-ordering-fixture :as reader-ordering]
            [gesso.assurance.claim-rollback-fixture :as rollback]
            [gesso.assurance.claim-generation-fixture :as generation]
            [gesso.assurance.claim-retirement-fixture :as retirement]
            [gesso.assurance.example.claim-lost-response-fixture :as lost-response]
            [gesso.live.browser.build :as browser-build]
            [gesso.live.browser.adapter :as adapter]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.source :as live-source]
            [gesso.live.browser.entrypoint :as browser-entrypoint]
            [gesso.assurance.reference-mapped-observed-recovery :as observed-recovery]
            [gesso.assurance.reference-mapped-submission :as submission]
            [gesso.assurance.reference-clm-r2-condition-inventory :as condition-inventory]
            [gesso.assurance.reference-writer-isolation :as isolation]
            [gesso.assurance.reference-xtdb-provider-contract :as provider-contract]
            [gesso.assurance.reference-installed-writer-history :as writer-history]
            [gesso.assurance.reference-configured-recovery-inventory :as recovery-inventory]
            [gesso.assurance.reference-recovery-inventory :as inventory]
            [gesso.assurance.reference-recovery-invariant :as invariant]
            [gesso.assurance.reference-recovery-invariant-test :as invariant-test]
            [gesso.assurance.reference-mapped-worker-submission :as worker-submission]
            [gesso.assurance.reference-mapped-worker-envelope :as worker-envelope]
            [gesso.assurance.reference-physical-envelope-argument :as physical-envelope]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.operational-browser-inventory :as browser-inventory]
            [gesso.assurance.operational-concurrent-recovery :as concurrent]
            [gesso.assurance.reference-historical-cut :as cut]
            [gesso.assurance.reference-storage-identity :as storage]
            [gesso.assurance.reference-retained-acquisition :as acquisition]
            [gesso.assurance.reference-temporal :as temporal]
            [gesso.choreo.identity :as identity]
            [gesso.core :as g]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.consistency.xtdb :as live-xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.discovery :as discovery]
            [gesso.live.outbox.claim-race-fixture :refer [mapping]]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.host-probe :as host-probe]
            [gesso.live.outbox.history-coverage :as history-coverage]
            [gesso.live.outbox.initialization :as initialization]
            [gesso.live.core :as live]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.physical-correspondence :as correspondence]
            [gesso.live.outbox.publication-manifest :as manifest]
            [xtdb.node :as xtn]
            [xtdb.api :as xt]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.writer-policy :as writer-policy]
            [gesso.model.certified-plan :as plan]
            [gesso.model.command :as command]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.inductive-plan :as induction]
            [gesso.model.mapped-frame :as frame]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream BufferedReader InputStreamReader]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.util Arrays HexFormat]
           [java.security MessageDigest]))

(defn- settlement! [response]
  (when-not (= 200 (:status response))
    (throw (ex-info "Expected command settlement" {:status (:status response)})))
  (let [marker (xml/parse (ByteArrayInputStream. (.getBytes ^String (:body response) StandardCharsets/UTF_8)))]
    (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))))

(defn- await-empty-cycle! [worker]
  (let [deadline (+ (System/nanoTime) 10000000000)]
    (loop []
      (let [s (lifecycle/status worker)]
        (cond
          (and (= :idle (:status s)) (= 1 (:cycles s)) (zero? (:total-processed s))) s
          (or (= :failed (:status s)) (> (System/nanoTime) deadline))
          (throw (ex-info "Initial worker cycle did not settle" {:status (:status s) :cycles (:cycles s)}))
          :else (do (Thread/sleep 10) (recur)))))))

(defn- await-maintenance-cycle! [worker]
  (let [deadline (+ (System/nanoTime) 90000000000)]
    (loop []
      (let [s (lifecycle/status worker)]
        (cond
          (and (= :idle (:status s)) (<= 2 (:cycles s))) s
          (or (= :failed (:status s)) (> (System/nanoTime) deadline))
          (throw (ex-info "Worker maintenance cycle did not settle" {:status (:status s) :cycles (:cycles s)}))
          :else (do (Thread/sleep 50) (recur)))))))

(defn- await-worker-state! [worker ready?]
  (let [deadline (+ (System/nanoTime) 90000000000)]
    (loop []
      (let [s (lifecycle/status worker)]
        (cond
          (ready? s) s
          (or (= :failed (:status s)) (> (System/nanoTime) deadline))
          (throw (ex-info "Expected worker state not reached" {:snapshot s}))
          :else (do (Thread/sleep 50) (recur)))))))

(defn- recover-between-intents! [started root]
  ;; Interrupt the second discovery, after the first physical acknowledgment.
  ;; Do not replace the scheduler, acquisition, delivery, or provider boundary.
  (let [discover! discovery/discover-eligible!
        failure (atom false)]
    (with-redefs [discovery/discover-eligible!
                  (fn [node opts]
                    (if (and (:after opts) (compare-and-set! failure false true))
                      (throw (ex-info "Fixture continuation discovery failure" {}))
                      (discover! node opts)))]
      (let [failed (await-worker-state! root #(= :failed (:status %)))]
        (is @failure)
        (is (= :acquisition (get-in failed [:failure :phase])))
        (is (= 1 (count (get-in failed [:failure :completed]))))
        (is (= :failed (:outcome (lifecycle/stop! root 10000))))))
    (let [{:keys [handle recovery-mode reconciliation]}
          (managed/recover-module! started :acquisition-rescan
                                   {:worker-id "assembled-successor" :poll-ms 60000})
          done (await-worker-state! handle #(and (= :idle (:status %))
                                                 (pos? (:cycles %))))]
      (is (= :acquisition-rescan recovery-mode))
      (is (= [:matching-acknowledgment-recorded]
             (mapv :status (:completed-observations reconciliation))))
      (is (= 1 (:total-processed done) (:total-dispatch-accepted done)))
      {:successor handle :done done})))

(defn- selected-rows [node tables]
  (into {} (map (fn [table]
                  [table (set (live-xtdb/q node (str "SELECT *, _system_from FROM " (name table))))])) tables))

(defn- trust-problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- expected-recovery-subject [admit]
  (let [description (induction/describe-mapped-admission admit)
        abstract (induction/recheck-mapped-induction! admit)]
    (assoc (select-keys description [:catalog-fingerprint :induction-fingerprint])
           :abstract-induction-fingerprint (:fingerprint abstract)
           :abstract-induction-identity (:identity abstract)
           :catalog-id (:id (claim/catalog))
           :selected-operations
           (mapv (fn [[helper branch]]
                   (let [id (claim/alternative-id helper branch)
                         mapping (plan/check-target-mapping! (claim/source helper branch) claim/target-map)]
                     {:alternative-id id :command-operation :request/claim
                      :subject-fingerprint (:subject-fingerprint mapping)
                      :transition-fingerprint (:transition-fingerprint mapping)
                      :mapping-fingerprint (:fingerprint mapping)}))
                 [["helper-1" :accept] ["helper-2" :accept] ["helper-2" :refuse]]))))

(defn- check-recovery-judgment! [result scope original admit]
  (invariant-test/check-judgment! result scope original)
  (is (= observed-recovery/judgment-profile (:judgment-profile result)))
  (is (= scope (:judgment-scope result)))
  (is (= (expected-recovery-subject admit) (:judgment-subject result)))
  (let [abstract (:abstract-induction result)
        original (induction/recheck-mapped-induction! admit)]
    (is (= :matched-original-issued-induction (:abstract-induction-binding result)))
    (is (= original abstract))
    (is (= :source-bound-conditional-abstract-safety (:verdict abstract)))
    (is (= :closed-declared-abstract-machine-only (:scope abstract)))
    (is (= :not-performed (:assumption-discharge abstract)))
    (is (= :all-original-obligations-remain-open
           (get-in abstract [:classification :original-obligations :status])))
    (is (= (:original-open-obligations (induction/describe-mapped-admission admit))
           (get-in abstract [:classification :original-obligations :by-operation])))
    (is (seq (get-in abstract [:classification :open :assumptions])))
    (is (= (get-in abstract [:classification :certificate :open-premises])
           (get-in abstract [:classification :open :certificate-premises])))
    (is (= :not-established (:implementation-correspondence abstract)
           (:production-certification abstract)))
    (is (= :none (:authority abstract) (:transaction-authority abstract))))
  (let [trajectory (:original-recovery result)]
    (is (= :matched-issued-origin-and-retained-sample (:local-acquisition-binding trajectory)))
    (is (= :matched-local-activated-retained-root (:activation-root-binding trajectory)))
    (is (= :matched-local-observed-retained-steps (:submission-recovery-linkage trajectory)))
    (is (= [:committed :aborted :committed] (:selected-commitments trajectory)))
    (is (= (:selected-tx-ids original) (:selected-tx-ids trajectory)))
    (is (= :matched-issued-command-bindings (:command-origin-correspondence trajectory)))
    (is (= (:selected-command-origins original) (:selected-command-origins trajectory)))
    (is (= :same-observed-execution (:abort-recovery-execution trajectory)))
    (is (= :not-established (:command-authentication trajectory)))
    (is (= (:activated-recovery-profile original) (:activated-recovery-profile trajectory)))
    (is (= (:manifest-tx-id original) (:manifest-tx-id trajectory)))
    (is (= (:initialization-tx-id original) (:initialization-tx-id trajectory)))
    (is (= :not-established (:submission-provenance trajectory) (:provider-refinement trajectory)))
    (is (= (:worker-observation-provenance original) (:worker-observation-provenance trajectory)))
    (is (= (:worker-correspondence original) (:worker-correspondence trajectory)))
    (when-let [worker (:worker-correspondence trajectory)]
      (is (= :matched-local-issued-host-capture (:worker-observation-provenance worker)))
      (is (= :matched-issued-worker-retained-transactions (:maintenance-correspondence worker)))
      (is (= (:selected-tx-ids trajectory) (:selected-tx-ids worker)))
      (is (= (get-in scope [:historical-cut :payload-fingerprint]) (:retained-payload-fingerprint worker)))
      (is (= :not-established (:worker-authentication worker) (:dispatch-authentication worker)
             (:provider-refinement worker) (:complete-writer-coverage worker)))
      (is (= :none (:authority worker)))
      (is (= :not-issued (:certificate worker)))))
  (let [command (:command-authentication-premises result)
        original (:original-recovery result)
        interface (:scope command)
        [principal attribution] (:obligations command)]
    (is (= observed-recovery/command-authentication-profile (:profile command)))
    (is (= (:judgment-subject result) (:judgment-subject interface)))
    (is (= (:historical-cut scope) (:historical-cut interface)))
    (is (= (:publication-source-id scope) (:publication-source-id interface)))
    (is (= (:selected-tx-ids original) (:selected-tx-ids interface)))
    (is (= (:selected-commitments original) (:selected-commitments interface)))
    (is (= :matched-issued-command-bindings (:origin-correspondence interface)))
    (is (= (:selected-command-origins original) (:selected-command-origins command)))
    (is (= (mapv #'observed-recovery/command-origin-identity (:selected-command-origins original))
           (:selected-command-origins interface)))
    (is (= (:abort-recovery-execution original) (:abort-recovery-execution interface)))
    (is (= (:abort-recovery-execution original) (:abort-recovery-execution command)))
    (is (string? (:command-observation-ref interface)))
    (is (= [:reference-command/principal-resolution :reference-command/command-attribution]
           (mapv #(get-in % [:assumption :id]) (:obligations command))))
    (is (= #{} (get-in principal [:assumption :dependencies])))
    (is (= #{:reference-command/principal-resolution} (get-in attribution [:assumption :dependencies])))
    (is (every? #(= :open (:discharge-state %)) (:obligations command)))
    (is (every? #(= interface (get-in % [:assumption :subject :interface])) (:obligations command)))
    (is (= (:open-premise-fingerprints command) (set (map :premise-fingerprint (:obligations command)))))
    (is (not-any? (:trusted-assumptions result) (:open-premise-fingerprints command)))
    (is (= :not-performed (:premise-acceptance command)))
    (is (= :not-established (:command-authentication command)))
    (is (= :none (:authority command)))
    (is (= :not-issued (:certificate command))))
  (let [worker (:worker-authentication-premises result)
        interface (:scope worker)
        selected (:intervening-maintenance original)
        observed (get-in original [:worker-correspondence :selected-maintenance])
        command (:command-authentication-premises result)
        [identity attribution dispatch] (:obligations worker)]
    (is (= observed-recovery/worker-authentication-profile (:profile worker)))
    (is (= (:judgment-subject result) (:judgment-subject interface)))
    (is (= (:historical-cut scope) (:historical-cut interface)))
    (is (= (:publication-source-id scope) (:publication-source-id interface)))
    (is (= (get-in command [:scope :command-observation-ref]) (:recovery-cut-ref interface)))
    (is (= (:selected-tx-ids original) (:selected-tx-ids interface)))
    (is (= (:selected-commitments original) (:selected-commitments interface)))
    (is (= (mapv #(update % :intent-id str) selected) (:selected-maintenance interface)))
    (is (= (filterv #(= :dispatch-acknowledgment (:maintenance %)) (:selected-maintenance interface))
           (:selected-acknowledgments interface)))
    (is (= (mapv :tx-id observed) (mapv :tx-id (:observed-maintenance interface))))
    (is (= (mapv #(str (get-in % [:worker-origin :lifecycle-ref])) observed)
           (mapv #(get-in % [:worker-origin :lifecycle-ref]) (:observed-maintenance interface))))
    (is (= (mapv #(str (:system-time %)) observed) (mapv :system-time (:observed-maintenance interface))))
    (is (= (or (get-in original [:worker-correspondence :dispatch-receipt-correspondence])
               :not-established)
           (:dispatch-receipt-correspondence interface)))
    (is (= (mapv (fn [step]
                   (when-let [receipt (:local-dispatch-receipt step)]
                     (-> receipt (update :intent-id str) (update :lease-id str) (update :receipt-id str))))
                 observed)
           (mapv :local-dispatch-receipt (:observed-maintenance interface))))
    (is (= (or (get-in original [:worker-correspondence :source-acceptance-correspondence])
               :not-established)
           (:source-acceptance-correspondence interface)))
    (is (= (mapv (fn [step]
                   (when-let [acceptance (:local-source-acceptance step)]
                     (-> acceptance (update :intent-id str) (update :lease-id str) (update :receipt-id str)
                         (update :source-instance-id #(if (uuid? %) [:uuid (str %)] %)))))
                 observed)
           (mapv :local-source-acceptance (:observed-maintenance interface))))
    (is (= (or (:worker-observation-provenance original) :not-established)
           (:worker-observation-provenance interface)))
    (is (= (:open-premise-fingerprints worker) (set (map :premise-fingerprint (:obligations worker)))))
    (is (not-any? (:trusted-assumptions result) (:open-premise-fingerprints worker)))
    (is (not-any? (:open-premise-fingerprints command) (:open-premise-fingerprints worker)))
    (is (every? #(= :open (:discharge-state %)) (:obligations worker)))
    (is (every? #(= interface (get-in % [:assumption :subject :interface])) (:obligations worker)))
    (is (= :not-performed (:premise-acceptance worker)))
    (is (= :none (:authority worker)))
    (is (= :not-issued (:certificate worker)))
    (if (seq selected)
      (do (is (= [:reference-worker/worker-identity :reference-worker/maintenance-attribution
                  :reference-worker/dispatch-acceptance]
                 (mapv #(get-in % [:assumption :id]) (:obligations worker))))
          (is (= #{} (get-in identity [:assumption :dependencies])))
          (is (= #{:reference-worker/worker-identity} (get-in attribution [:assumption :dependencies])))
          (is (= #{:reference-worker/maintenance-attribution} (get-in dispatch [:assumption :dependencies])))
          (is (= :not-established (:worker-authentication worker) (:dispatch-authentication worker))))
      (do (is (empty? (:obligations worker)))
          (is (= :not-applicable (:worker-authentication worker) (:dispatch-authentication worker))))))
  (let [physical (:physical-refinement-premises result)
        interface (:scope physical)
        obligations (:obligations physical)
        ids (mapv #(get-in % [:assumption :id]) obligations)
        fingerprints (:open-premise-fingerprints physical)]
    (is (= observed-recovery/physical-refinement-profile (:profile physical)))
    (is (= :selected-historical-cut-only (:scope-kind interface)))
    (is (= (:judgment-subject result) (:judgment-subject interface)))
    (is (= (:historical-cut scope) (:historical-cut interface)))
    (is (= (:publication-source-id scope) (:publication-source-id interface)))
    (is (= (get-in result [:command-authentication-premises :scope :command-observation-ref])
           (:recovery-cut-ref interface)))
    (is (= (select-keys original [:manifest-tx-id :initialization-tx-id :selected-tx-ids :selected-commitments])
           (select-keys interface [:manifest-tx-id :initialization-tx-id :selected-tx-ids :selected-commitments])))
    (is (= [(second (:selected-tx-ids original))] (:selected-aborted-tx-ids interface)))
    (is (= (mapv #(update % :intent-id str) (:intervening-maintenance original))
           (:selected-maintenance interface)))
    (is (= (cond-> [:reference-physical/source-log :reference-physical/ledger-outcome
                   :reference-physical/snapshot-continuity :reference-physical/guarded-atomic-write
                   :reference-physical/submission-attribution :reference-physical/abort-atomicity
                   :reference-physical/aborted-attempt-attribution]
             (seq (:intervening-maintenance original)) (conj :reference-physical/worker-clock)
             true (conj :reference-physical/writer-coverage :reference-physical/authoritative-projection
                        :reference-physical/invariant-expression-semantics)) ids))
    (is (= (set (drop-last 3 ids))
           (get-in (nth obligations (- (count obligations) 3)) [:assumption :dependencies])))
    (is (= #{:reference-physical/snapshot-continuity} (get-in (nth obligations (- (count obligations) 2)) [:assumption :dependencies])))
    (is (= #{} (get-in (peek obligations) [:assumption :dependencies])))
    (is (= fingerprints (set (map :premise-fingerprint obligations))))
    (is (every? #(= interface (get-in % [:assumption :subject :interface])) obligations))
    (is (every? #(= :open (:discharge-state %)) obligations))
    (is (not-any? (:trusted-assumptions result) fingerprints))
    (is (not-any? (get-in result [:command-authentication-premises :open-premise-fingerprints]) fingerprints))
    (is (not-any? (get-in result [:worker-authentication-premises :open-premise-fingerprints]) fingerprints))
    (is (= :not-performed (:premise-acceptance physical)))
    (is (= :not-established (:provider-refinement physical) (:complete-writer-coverage physical)
           (:universal-refinement physical)))
    (is (= :none (:authority physical)))
    (is (= :not-issued (:certificate physical))))
  (let [inventory (:obligation-inventory result)
        index (:premises-by-fingerprint inventory)
        groups (:premise-families inventory)
        order (:dependency-order inventory)
        positions (zipmap order (range))
        abstract (:abstract-induction result)
        expected {:storage (:obligations result)
                  :command (get-in result [:command-authentication-premises :obligations])
                  :worker (get-in result [:worker-authentication-premises :obligations])
                  :physical (get-in result [:physical-refinement-premises :obligations])}]
    (is (= inventory/profile (:profile inventory)))
    (is (= (into {} (map (fn [[family ds]] [family (set (map :premise-fingerprint ds))])) expected) groups))
    (is (= (set (keys index)) (set order) (:all-described-open-premise-fingerprints inventory)))
    (is (= (count index) (count order) (reduce + (map count (vals expected)))))
    (is (= (:trusted-assumptions result) (:deployment-declared-premise-fingerprints inventory)))
    (is (= (reduce disj (set (keys index)) (:trusted-assumptions result)) (:unaccepted-premise-fingerprints inventory)))
    (is (= (:deployment-acceptance result) (:deployment-acceptance inventory)))
    (is (= (:fingerprint abstract) (get-in inventory [:abstract :report-fingerprint])))
    (is (= (:classification abstract) (select-keys (:abstract inventory) (keys (:classification abstract)))))
    (doseq [[fp {:keys [family dependency-fingerprints acceptance discharge-state]}] index]
      (is (contains? (get groups family) fp))
      (is (every? #(< (positions %) (positions fp)) dependency-fingerprints))
      (is (= (if (= :storage family) :explicit-declaration-only :not-performed) acceptance))
      (is (= :open discharge-state)))
    (is (= :not-established (:cross-family-implications inventory) (:universal-refinement inventory)))
    (is (= :not-performed (:proof-discharge inventory)))
    (is (= :none (:authority inventory)))
    (is (= :not-issued (:certificate inventory)))
    (let [transfer (:physical-invariant-transfer result)
          by-id (into {} (map (juxt (comp :id :assumption) :premise-fingerprint)) (:physical expected))
          binding {:faithful-pinned-provider-readbacks (by-id :reference-physical/snapshot-continuity)
                   :faithful-authoritative-state-projection (by-id :reference-physical/authoritative-projection)
                   :faithful-invariant-expression-semantics (by-id :reference-physical/invariant-expression-semantics)}
          required (into (set (vals binding)) (map by-id) [:reference-physical/source-log :reference-physical/ledger-outcome])]
      (is (= inventory/transfer-profile (:profile transfer)))
      (is (= :bound (:status transfer)) (pr-str transfer))
      (is (= binding (:condition-premise-fingerprints transfer)))
      (is (= required (:required-open-premise-fingerprints transfer)))
      (is (= (filterv required order) (:dependency-order transfer)))
      (is (= (get-in result [:selected-invariant-evidence :recovery-cut-ref]) (:recovery-cut-ref transfer)))
      (is (= (:fingerprint abstract) (:abstract-report-fingerprint transfer)))
      (is (= (:declared-invariant-ids abstract) (:invariant-ids transfer)))
      (is (every? (:unaccepted-premise-fingerprints inventory) required))
      (is (= :not-performed (:proof-discharge transfer) (:premise-acceptance transfer)))
      (is (= :not-established (:sufficiency transfer) (:universal-refinement transfer)))
      (is (= :none (:authority transfer)))
      (is (= :not-issued (:certificate transfer)))))
  (is (= (set (map :premise-fingerprint (:obligations result)))
         (:open-premise-fingerprints result) (:trusted-assumptions result)))
  (is (every? #(= :open (:discharge-state %)) (:obligations result)))
  (is (= :not-performed (:proof-discharge result)))
  (is (= :none (:authority result)))
  (is (= :not-issued (:certificate result))))

(defn- check-reopened-recovery!
  [assembly handler config tables admit mapped-source outcome-declarations
   policy-events {:keys [node worker ring-handler token sample rows observation steps initial comparison events retained-handle cut-handle foreign-comparisons worker-capture worker-authority-contract]}]
  (is (= :stopped (:status (lifecycle/status worker))))
  (is (= 503 (:status (ring-handler {:uri "/"}))))
  (is (nil? (correspondence/initialization-observation node admit)))
  (let [started (host/start! assembly handler config)
        reopened (:xtdb/connectable started)
        new-worker (get started managed/handle-key)
        adopted-handle (volatile! nil)]
    (try
      (is (not (host/worker-outcome-capture-matches? started worker-capture)))
      (let [subject (get-in worker-authority-contract [:scope :worker-subject])]
        (doseq [foreign foreign-comparisons]
          (is (= worker-authority-contract
                 (observed-recovery/describe-worker-authority-contract! foreign admit subject)))
          (let [r (host/qualify-worker-authority! started foreign subject)]
            (is (= :worker-authority-original-installation-mismatch (:reason r)))
            (is (not-any? #(contains? r %) [:installation-binding :source-installation-binding])))))
      (let [binding (host/read-command-authority-binding! started)
            original-binding (get-in comparison [:selected-command-origins 0 :http-route :authority-binding])]
        (is (= (:policy original-binding) (:policy binding)))
        (is (not= (:installation-ref original-binding) (:installation-ref binding)))
        (doseq [foreign foreign-comparisons]
          (is (= :command-authority-original-installation-mismatch
                 (trust-problem #(host/qualify-command-authority! started foreign))))
          (is (= :command-authority-original-installation-mismatch
                 (trust-problem #(host/adopt-command-authority! started foreign))))))
      ;; Identical history and policy do not transfer a target capability.
      (doseq [foreign foreign-comparisons]
        (is (= :storage-trust-target-mismatch
               (trust-problem #(host/adopt-storage-trust! started foreign)))))
      (is (not (identical? node reopened)))
      (let [new-token (live-xtdb/current-submission-policy-token reopened)]
        (is (some? new-token))
        (is (not (identical? token new-token))))
      (is (= :idle (:status (await-empty-cycle! new-worker))))
      (is (= events @policy-events))
      (is (= initial (correspondence/initialization-observation reopened admit)))
      (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! reopened)))
      (is (= rows (selected-rows reopened tables)))
      (let [r (observed-recovery/compare-activated-worker-interleaved!
               reopened tables admit mapped-source outcome-declarations steps observation)
            fresh (publication/capture-framed-submissions! admit reopened (constantly :read-only))
            bad (observed-recovery/compare-activated-worker-interleaved!
                 reopened tables admit mapped-source outcome-declarations steps (:observation fresh))]
        (is (= :matched (:status r)) (pr-str r))
        (is (= (dissoc comparison :worker-correspondence)
               (cond-> r (:worker-correspondence comparison)
                 (assoc :worker-observation-provenance (:worker-observation-provenance comparison)))))
        ;; Content equality across reopening (or a byte copy) does not
        ;; transfer either locally issued capability.
        (let [new-handle (:acquisition (acquisition/capture! reopened))
              local! #(observed-recovery/compare-local-activated!
                       reopened tables admit mapped-source outcome-declarations steps %1 %2 true)]
          (is (some? new-handle))
          (let [required (observed-recovery/read-local-recovery-cut! admit observation cut-handle)]
            (is (= :exact-content (:cut-correspondence (cut/compare-prefix-cut! required reopened new-handle))))
            (is (nil? (observed-recovery/read-local-recovery-cut! admit (:observation fresh) cut-handle)))
            (let [policy (get-in config [:storage-trust :policy])
                  prepare! #(observed-recovery/prepare-conditional-recovery!
                             admit observation cut-handle reopened %1 %2)
                  prepared (prepare! new-handle policy)
                  handle (:conditional-recovery prepared)
                  scope (observed-recovery/read-conditional-recovery-scope! handle)
                  premises (mapv :assumption (:obligations (storage/describe-obligations scope)))
                  select! #(observed-recovery/select-conditional-recovery-premises! %1 %2)
                  selected (select! handle premises)
                  other (:conditional-recovery (prepare! new-handle policy))
                  trusted (observed-recovery/declare-conditional-recovery-trust!
                           handle {:deployment-id (get-in config [:storage-trust :deployment-id])
                                   :identity-policy (:identity-policy policy)
                                   :acceptance :trust-open-premises :premises premises})
                  adopted (host/adopt-storage-trust! started handle)]
              (vreset! adopted-handle handle)
              (let [subject (get-in worker-authority-contract [:scope :worker-subject])
                    r (host/qualify-worker-authority! started handle subject)]
                (is (= worker-authority-contract
                       (observed-recovery/describe-worker-authority-contract! handle admit subject)))
                (is (= :worker-authority-original-installation-mismatch (:reason r)))
                (is (not-any? #(contains? r %) [:installation-binding :source-installation-binding])))
              ;; A fresh target comparison does not change the original command installation.
              (is (= :command-authority-original-installation-mismatch
                     (trust-problem #(host/qualify-command-authority! started handle))))
              (is (= :prepared (:status prepared)))
              (is (= :conditional (:status adopted)))
              (is (= (:relation policy) (:relation adopted)))
              (is (= :conditional-on-declared-trust (:historical-assurance adopted)))
              (is (= (assoc trusted :deployment-adoption :configured-local-host) adopted))
              (check-recovery-judgment! adopted scope comparison admit)
              (is (not (contains? selected :judgment-profile)))
              (is (not (contains? trusted :deployment-adoption)))
              (with-redefs [observed-recovery/compare-local-activated! (constantly comparison)]
                (let [r (host/adopt-storage-trust! started handle)]
                  (is (= :conditional-recovery-boundary-replaced (:reason r)))
                  (is (not (contains? r :judgment-profile)))))
              (is (= (:obligations selected) (:obligations adopted)))
              (is (every? #(= :open (:discharge-state %)) (:obligations adopted)))
              (is (= :not-established (:observation-storage-identity adopted)
                     (:authorized-historical-lineage adopted)))
              (is (= :none (:authority adopted)))
              (is (= :not-issued (:certificate adopted)))
              (is (= required (:historical-cut scope)))
              (is (= (:source-id (first steps)) (:publication-source-id scope)))
              (is (= :conditional (:status selected)))
              (is (= :conditional-on-open-premises (:historical-assurance selected)))
              (is (= :exact-content (:cut-correspondence selected)))
              (is (= :not-performed (:premise-acceptance selected)))
              (is (= premises (mapv :assumption (:obligations selected))))
              (is (every? #(= :open (:discharge-state %)) (:obligations selected)))
              (is (= :none (:authority selected)))
              (is (= :not-issued (:certificate selected)))
              (is (= :not-established (:observation-storage-identity selected)
                     (:authorized-historical-lineage selected)))
              (is (= :subject-mismatch (:reason (select! other premises))))
              (is (= :incorrect-premise-set (:reason (select! handle (pop premises)))))
              (is (= :unissued-conditional-recovery (:reason (select! prepared premises))))
              (is (= :unissued-retained-acquisition (:reason (prepare! retained-handle policy))))
              (is (= :invalid-lifecycle-policy (:reason (prepare! new-handle (assoc policy :historical-cut required)))))
              (with-redefs [storage/describe-selected-premises (constantly selected)]
                (is (= :conditional-recovery-boundary-replaced (:reason (select! handle premises)))))
              (with-redefs [cut/compare-prefix-cut! (constantly {:status :matched})]
                (is (= :conditional-recovery-boundary-replaced (:reason (prepare! new-handle policy)))))))
          (is (nil? (acquisition/read-acquisition! reopened retained-handle)))
          (doseq [[obs handle reason] [[observation retained-handle :submission-origin-mismatch]
                                       [observation new-handle :submission-origin-mismatch]
                                       [(:observation fresh) retained-handle :unissued-retained-acquisition]]]
            (let [local (local! obs handle)]
              (is (= :unsupported (:status local)))
              (is (= reason (:reason local)))
              (is (not (contains? local :local-acquisition-binding))))))
        (is (= :not-established (:observation-storage-identity r)))
        (is (= :not-established (:worker-observation-provenance r)))
        (is (= :matched-local-policy-window (get-in fresh [:capture :policy-window])))
        (is (= initial (get-in (publication/read-framed-submission-observation! admit (:observation fresh))
                               [:activation-root :observation])))
        (is (not= :matched (:status bad)))
        (is (not-any? #(contains? bad %) [:activation-root-binding :submission-recovery-linkage :intervening-maintenance])))
      (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! reopened)))
      (is (= rows (selected-rows reopened tables)))
      (is (= events @policy-events))
      (finally (host/stop! started)))
    (is (some? @adopted-handle))
    (is (= :storage-trust-host-retired
           (trust-problem #(host/adopt-storage-trust! started @adopted-handle))))
    @adopted-handle))

(defn- copy-closed-store! [root copy-root]
  ;; Copy bytes, not links: the two hosts must not share physical files.
  (let [source (.toFile root)
        files (vec (rest (file-seq source)))]
    (is (not (Files/isSameFile root copy-root)))
    (is (some #(.isFile %) files))
    (doseq [f files
            :let [path (.toPath f)
                  target (.resolve copy-root (.relativize root path))]]
      (when (Files/isSymbolicLink path)
        (throw (ex-info "Unexpected symlink in closed store fixture" {})))
      (if (.isDirectory f)
        (Files/createDirectories target (make-array FileAttribute 0))
        (do (io/make-parents (.toFile target))
            (io/copy f (.toFile target)))))
    (is (every? (fn [f]
                  (not (Files/isSameFile (.toPath f)
                                         (.resolve copy-root (.relativize root (.toPath f))))))
                files))))

(defn- check-substituted-store!
  [root assembly handler config tables admit mapped-source outcome-declarations policy-events original]
  (let [copy-root (Files/createTempDirectory "gesso-claim-recovery-copy-" (make-array FileAttribute 0))]
    (try
      (copy-closed-store! root copy-root)
      (let [copy-config (assoc config :xtdb-config
                               {:log [:local {:path (str copy-root "/log")}]
                                :storage [:local {:path (str copy-root "/storage")}]})]
        (is (not= (:xtdb-config config) (:xtdb-config copy-config)))
        ;; The exact historical comparison also succeeds for an independent
        ;; copy. It cannot identify which physical store supplied the bytes.
        (check-reopened-recovery! assembly handler copy-config tables admit mapped-source
                                  outcome-declarations policy-events original))
      (finally (doseq [f (reverse (file-seq (.toFile copy-root)))] (io/delete-file f true))))))

(defn- check-original-general-register! [conditions]
  (let [expected (into #{} (mapcat :conditions)
                       (vals @#'condition-inventory/review-groups))]
    (is (= 39 (count expected)))
    (is (= expected conditions))))

(defn- check-conditional-extension! [started node admit mapped-source observation cut-handle earlier target original]
  (let [required (observed-recovery/read-local-recovery-cut! admit observation cut-handle)
        extended (:historical-cut (cut/derive-cut! node target))
        other-admission (induction/build-inductive-mapped-admission! mapped-source)
        expected-subject (expected-recovery-subject admit)
        prepare! (fn [relation acquisition]
                   (observed-recovery/prepare-conditional-recovery!
                    admit observation cut-handle node acquisition
                    {:comparison-id :fixture/recovery :relation relation
                     :identity-policy :fixture/custody :origin-boundary :fixture/origin
                     :acquisition-boundary :fixture/acquisition :identity-boundary :fixture/controller}))
        selections (into {}
                         (for [relation storage/relations
                               [kind acquisition] [[:exact-content earlier] [:prefix-content target]]
                               :let [prepared (prepare! relation acquisition)
                                     handle (:conditional-recovery prepared)
                                     scope (observed-recovery/read-conditional-recovery-scope! handle)
                                     premises (mapv :assumption (:obligations (storage/describe-obligations scope)))
                                     selected (observed-recovery/select-conditional-recovery-premises! handle premises)
                                     declaration {:deployment-id :fixture/deployment
                                                  :identity-policy (:identity-policy scope)
                                                  :acceptance :trust-open-premises :premises premises}
                                     trusted (observed-recovery/declare-conditional-recovery-trust! handle declaration)]]
                           (do
                             (is (= :prepared (:status prepared)))
                             (is (= required (:historical-cut scope)))
                             (is (= relation (:relation selected)))
                             (is (= kind (:cut-correspondence selected)))
                             (is (= :conditional (:status selected)))
                             (is (= :conditional-on-open-premises (:historical-assurance selected)))
                             (is (= :not-performed (:premise-acceptance selected)))
                             (is (= :complete-for-declared-premises (:dependency-closure selected)))
                             (is (every? #(= :open (:discharge-state %)) (:obligations selected)))
                             (is (= :none (:authority selected)))
                             (is (= :not-issued (:certificate selected)))
                             (is (= :not-established (:observation-storage-identity selected)
                                    (:authorized-historical-lineage selected)))
                             (is (= :conditional (:status trusted)))
                             (is (= :conditional-on-declared-trust (:historical-assurance trusted)))
                             (check-recovery-judgment! trusted scope original admit)
                             (is (= trusted (observed-recovery/declare-conditional-recovery-trust!
                                             handle admit expected-subject declaration)))
                             (doseq [[candidate subject reason]
                                     [[other-admission expected-subject :recovery-admission-mismatch]
                                      [(induction/describe-mapped-admission admit) expected-subject :recovery-admission-mismatch]
                                      [admit (assoc expected-subject :catalog-id :fixture/other) :recovery-subject-mismatch]
                                      [admit (assoc expected-subject :induction-fingerprint "other") :recovery-subject-mismatch]
                                      [admit (assoc expected-subject :abstract-induction-fingerprint "other") :recovery-subject-mismatch]
                                      [admit (assoc-in expected-subject [:abstract-induction-identity :certificate-fingerprint] "other") :recovery-subject-mismatch]
                                      [admit (assoc-in expected-subject [:abstract-induction-identity :dependency-fingerprint] "other") :recovery-subject-mismatch]
                                      [admit (update expected-subject :selected-operations #(vec (reverse %))) :recovery-subject-mismatch]
                                      [admit (assoc-in expected-subject [:selected-operations 0 :transition-fingerprint] "other") :recovery-subject-mismatch]]]
                               (let [failure (observed-recovery/declare-conditional-recovery-trust!
                                              handle candidate subject declaration)]
                                 (is (= :unsupported (:status failure)))
                                 (is (= reason (:reason failure)))
                                 (is (not-any? #(contains? failure %)
                                               [:judgment-subject :judgment-profile :trusted-assumptions :original-recovery
                                                :abstract-induction :abstract-induction-binding :command-authentication-premises
                                                :worker-authentication-premises :physical-refinement-premises :obligation-inventory :selected-invariant-evidence]))))
                             (is (not (contains? trusted :deployment-adoption)))
                             (is (not (contains? selected :judgment-profile)))
                             (is (= :explicit-declaration-only (:premise-acceptance trusted)))
                             (is (= :not-established (get-in trusted [:deployment-acceptance :authentication])))
                             (is (= (:obligations selected) (:obligations trusted)))
                             (is (= (set (map :premise-fingerprint (:obligations selected))) (:trusted-assumptions trusted)))
                             (is (= kind (:cut-correspondence trusted)))
                             (is (= :none (:authority trusted)))
                             (is (= :not-issued (:certificate trusted)))
                             (is (= :not-established (:observation-storage-identity trusted)
                                    (:authorized-historical-lineage trusted)))
                             (is (= :unissued-conditional-recovery
                                    (:reason (observed-recovery/declare-conditional-recovery-trust! prepared declaration))))
                             (with-redefs [induction/recheck-mapped-induction!
                                           (constantly (:abstract-induction trusted))]
                               (let [failure (observed-recovery/declare-conditional-recovery-trust! handle declaration)]
                                 (is (= :conditional-recovery-boundary-replaced (:reason failure)))
                                 (is (not (contains? failure :abstract-induction)))))
                             (with-redefs [assumption/describe-assumption (constantly nil)]
                               (let [failure (observed-recovery/declare-conditional-recovery-trust! handle declaration)]
                                 (is (= :conditional-recovery-boundary-replaced (:reason failure)))
                                 (is (not (contains? failure :command-authentication-premises)))
                                 (is (not (contains? failure :worker-authentication-premises)))
                                 (is (not (contains? failure :physical-refinement-premises)))))
                             (with-redefs [invariant/audit-issued-selection! (constantly (:selected-invariant-evidence trusted))]
                               (let [failure (observed-recovery/declare-conditional-recovery-trust! handle declaration)]
                                 (is (= :conditional-recovery-boundary-replaced (:reason failure)))
                                 (is (not (contains? failure :selected-invariant-evidence)))))
                             (with-redefs [inventory/describe-transfer-binding (constantly (:physical-invariant-transfer trusted))]
                               (let [failure (observed-recovery/declare-conditional-recovery-trust! handle declaration)]
                                 (is (= :conditional-recovery-boundary-replaced (:reason failure)))
                                 (is (not (contains? failure :physical-invariant-transfer)))))
                             (with-redefs [storage/describe-deployment-acceptance (constantly trusted)]
                               (is (= :conditional-recovery-boundary-replaced
                                      (:reason (observed-recovery/declare-conditional-recovery-trust! handle declaration)))))
                             (if (= :authorized-historical-lineage relation)
                               (let [adopted (host/adopt-storage-trust! started handle)]
                                 (is (= (assoc trusted :deployment-adoption :configured-local-host) adopted))
                                 (is (= :unissued-storage-trust-host
                                        (trust-problem #(host/adopt-storage-trust! (into {} started) handle))))
                                 (is (= :storage-trust-target-mismatch
                                        (trust-problem #(host/adopt-storage-trust! started prepared))))
                                 (with-redefs [observed-recovery/conditional-recovery-target-matches? (constantly true)]
                                   (is (= :storage-trust-boundary-replaced
                                          (trust-problem #(host/adopt-storage-trust! started handle))))))
                               (is (= :storage-trust-policy-mismatch
                                      (trust-problem #(host/adopt-storage-trust! started handle)))))
                             [[relation kind] {:handle handle :premises premises :declaration declaration}])))]
    (let [policy {:deployment-id :fixture/deployment :request-gate-policy :fixture/request-gate
                  :principal-session-policy :fixture/principal-session}
          handle (get-in selections [[:authorized-historical-lineage :exact-content] :handle])
          contract (observed-recovery/describe-command-authority-contract! handle admit policy)
          premises (mapv :assumption (:obligations contract))]
      (is (= :open-command-authority-contract (:status contract)))
      (is (= :matched-original-issued-cut (:subject-provenance contract)))
      (is (= :matched-issued-command-bindings (get-in contract [:scope :command-subject :origin-correspondence])))
      (is (= :not-established (:configured-authority contract) (:command-authentication contract)))
      (is (= :command-authority-admission-mismatch
             (:reason (observed-recovery/describe-command-authority-contract! handle other-admission policy))))
      (doseq [[_ selection] selections]
        (is (= contract (observed-recovery/describe-command-authority-contract! (:handle selection) admit policy)))
        (let [selected (observed-recovery/select-command-authority-contract! (:handle selection) admit policy premises)]
          (is (= :selected-open-command-authority-contract (:status selected)))
          (is (= :matched-original-issued-cut (:subject-provenance selected)))
          (is (= (:obligations contract) (:obligations selected)))
          (is (= :not-performed (:premise-acceptance selected) (:proof-discharge selected)))
          (is (not (contains? selected :trusted-assumptions))))))
    (let [handle (get-in selections [[:authorized-historical-lineage :exact-content] :handle])
          original (observed-recovery/declare-conditional-recovery-trust!
                    handle (get-in selections [[:authorized-historical-lineage :exact-content] :declaration]))
          subject (get-in original [:worker-authentication-premises :scope])
          report (observed-recovery/describe-worker-authority-contract! handle admit subject)]
      (is (= :open-worker-authority-contract (:status report)))
      (is (= :adjacent (get-in report [:scope :history-kind])))
      (is (empty? (:obligations report)))
      (is (= :worker-authority-not-applicable
             (:reason (host/qualify-worker-authority! started handle subject))))
      (is (empty? (:open-premise-fingerprints report)))
      (is (not (contains? report :installation-binding)))
      (is (= :not-applicable (:worker-authentication report) (:dispatch-authentication report)))
      (is (= :not-established (:durable-delivery report) (:browser-receipt report))))
    (is (not (identical? admit other-admission)))
    (is (= (induction/describe-mapped-admission admit)
           (induction/describe-mapped-admission other-admission)))
    ;; Both physical cuts include the committed schema declaration before
    ;; the original five and nine application transactions.
    (is (= 6 (count (:transaction-ids required))))
    (is (= 10 (count (:transaction-ids extended))))
    (is (= (:transaction-ids required) (subvec (:transaction-ids extended) 0 6)))
    (is (not= (:payload-fingerprint required) (:payload-fingerprint extended)))
    (is (= :prefix-content (:cut-correspondence (cut/compare-prefix-cut! required node target))))
    (doseq [[[relation kind] {:keys [handle]}] selections
            [[other-relation other-kind] other] selections
            :when (not= [relation kind] [other-relation other-kind])]
      (let [r (observed-recovery/select-conditional-recovery-premises! handle (:premises other))
            trusted (observed-recovery/declare-conditional-recovery-trust! handle (:declaration other))]
        (doseq [result [r trusted]]
          (is (= :unsupported (:status result)))
          (is (= (if (= relation other-relation) :subject-mismatch :incorrect-premise-set) (:reason result)))
          (is (not (contains? result :historical-assurance)))
          (is (not (contains? result :trusted-assumptions)))
          (is (not (contains? result :judgment-profile)))
          (is (not (contains? result :abstract-induction))))))
    (get-in selections [[:authorized-historical-lineage :prefix-content] :handle])))

(defn- check-selected-invocation-boundary! [node capture selected]
  (let [events (:events capture)
        pairs (mapv vec (partition 2 events))
        returned (mapv second pairs)
        aborted (second returned)
        rows (mapv (fn [{:keys [tx-id]}]
                     (live-xtdb/q node ["SELECT _id, committed, system_time, error FROM xt.txs WHERE _id = ?" tx-id]))
                   selected)
        ledger (mapv first rows)
        anomaly (get-in capture [:xtdb-anomalies (:call-id aborted)])
        retained-error (ex-data (:error (second ledger)))]
    (is (= 6 (count events)))
    (is (= [:returned :threw :returned] (mapv :phase returned)))
    (is (= 3 (count (set (map (comp :call-id first) pairs)))))
    (is (every? (fn [[start finish]] (= (:call-id start) (:call-id finish))) pairs))
    (is (= [1 1 1] (mapv count rows)))
    (is (= (mapv :tx-id selected) (mapv :xt/id ledger)))
    (is (= [true false true] (mapv :committed ledger)))
    (is (= (mapv :system-time selected) (mapv #(.toInstant ^java.time.ZonedDateTime (:system-time %)) ledger)))
    (doseq [i [0 2]]
      (let [key (:tx-result (nth returned i)) tx (nth selected i)]
        (is (instance? xtdb.api.TransactionKey key))
        (is (= (:tx-id tx) (.getTxId ^xtdb.api.TransactionKey key)))
        (is (= (:system-time tx) (.getSystemTime ^xtdb.api.TransactionKey key)))))
    (is (= #{(:call-id aborted)} (set (keys (:xtdb-anomalies capture)))))
    (is (= #{:call-id :api :phase :exception-class} (set (keys aborted))))
    (is (not (contains? aborted :tx-result)))
    (is (= "xtdb.api.error.Conflict" (:exception-class aborted)))
    (is (= :xtdb/assert-failed (:code anomaly) (:xtdb.error/code retained-error)))
    (is (= :cognitect.anomalies/conflict (:category anomaly)))
    (is (= #{:tx-key} (:transaction-key-fields anomaly)))
    (is (= #{:arg-idx :xtdb.error/code :tx-key :cognitect.anomalies/category :tx-op-idx :sql}
           (:data-keys anomaly) (set (keys retained-error))))
    (is (false? (:other-data-keys? anomaly)))
    (is (nil? (:cause-class anomaly)))
    (let [{:keys [tx-id system-time]} (:transaction-key anomaly)]
      (is (= (:tx-id (second selected)) tx-id))
      ;; The exception's key preserves nanoseconds, unlike the retained row.
      ;; Compare microseconds for this pinned provider, but keep the raw key.
      (is (= (:system-time (second selected))
             (.truncatedTo ^java.time.Instant system-time java.time.temporal.ChronoUnit/MICROS))))
    (let [key (:tx-key retained-error)]
      (is (instance? xtdb.api.TransactionKey key))
      (is (= (:transaction-key anomaly)
             {:tx-id (.getTxId ^xtdb.api.TransactionKey key)
              :system-time (.getSystemTime ^xtdb.api.TransactionKey key)})))
    (is (= 5 (:failed-operation-index anomaly) (:tx-op-idx retained-error)))
    ;; No successful return, no promotion to a receipt or proof of attribution.
    (is (not (contains? anomaly :sql)))
    (is (not (contains? anomaly :arg-idx)))))

(def ^:dynamic *source-owned-claim-qualification-events* nil)

(def ^:dynamic *source-owned-claim-release-events* nil)

(defn- release-event! [event]
  (when *source-owned-claim-release-events*
    (swap! *source-owned-claim-release-events* conj event)))

(defn- qualification-event! [event]
  (when *source-owned-claim-qualification-events*
    (swap! *source-owned-claim-qualification-events* conj event)))

(defn- boot-byte-descriptor [^bytes bytes]
  {:algorithm :sha-256 :size (alength bytes)
   :digest (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes))})

(def ^:dynamic *after-pre-acquisition-source-fault* nil)

(defn- start-with-source-fault!
  [start assembly handler config startup-checks actual observe!]
  (if (= (:source-id config) actual)
    (host-probe/start-observed! start assembly handler config startup-checks observe!)
    ;; Deliberate trusted-code fault AFTER the raw configuration check. Keep
    ;; the independent installed-owner refusal and cleanup experiment, without
    ;; mistaking it for the ordinary selected pre-acquisition boundary.
    (let [acquire @#'host/start-owned!]
      (binding [*after-pre-acquisition-source-fault* actual]
        (with-redefs-fn
        {#'host/start-owned!
         (fn [a h selected activate?]
           (acquire a h
                    (if (and (identical? a assembly) (identical? h handler)
                             (identical? (:pre-traffic-check! selected) (:pre-traffic-check! config))
                             (= (:source-id config) (:source-id selected)))
                      (assoc selected :source-id actual)
                      selected)
                    activate?))}
          #(host-probe/start-observed! start assembly handler config startup-checks observe!))))))

(defn- start-with-activation-probe! [options wrong-source?]
  (let [start host/start!
        observed (atom nil)
        checks (atom 0)
        probe (atom nil)
        expected (:source-id options)
        actual (if wrong-source? (str expected "-wrong") expected)
        prepare boot/prepare-candidate!
        running (with-redefs [boot/prepare-candidate!
                              (fn [input]
                                (let [prepared (prepare input)]
                                  (release-event! {:case (if wrong-source? :miswired :valid)
                                                   :boundary :candidate :report (:report prepared)})
                                  prepared))
                              host/start!
                              (fn [assembly handler config & startup-checks]
                                (start-with-source-fault! start assembly handler config startup-checks actual
                                                (fn [system check!]
                                                  (reset! observed system)
                                                  (swap! checks inc)
                                                  (is (host/installed-binding-matches? system assembly handler))
                                                  (is (not (host/installed-binding-matches? (with-meta system {:copied true}) assembly handler)))
                                                  (let [worker (get system managed/handle-key)]
                                                    ;; The actual scheduled worker must not enter any cycle while
                                                    ;; the installed owner is waiting for this qualification.
                                                    (Thread/sleep 50)
                                                    (let [snapshot (lifecycle/status worker)]
                                                      (is (= :waiting-for-activation (:status snapshot)))
                                                      (is (zero? (:cycles snapshot)))
                                                      (is (false? (:in-cycle? snapshot)))))
                                                  (is (not (host/installed-binding-matches? system assembly (fn [req] (handler req)))))
                                                  (is (not (host/installed-binding-matches? (assoc system :biff.ring/handler (fn [_] {:status 200})) assembly handler)))
                                                  (is (not (host/installed-binding-matches? system (into {} assembly) handler)))
                                                  (doseq [altered [(assoc system :biff.ring/handler (fn [_] {:status 200}))
                                                                   (update system host/listener-key #(assoc % :port -1))]]
                                                    (is (false? (host/installed-binding-matches? altered assembly handler)))
                                                    (is (= :handler-installation-mismatch
                                                           (try (check! altered) nil
                                                                (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
                                                  (let [listener (get system host/listener-key)
                                                        node (:xtdb/connectable system)
                                                        checked (induction/check-mapped-initialization! (:admission options) (:initializer options))
                                                        request {:request-method :get :uri "/claim-observer" :headers {"fixture-principal" "helper-1"}}]
                                                    (let [get-status (:status ((:biff.ring/handler system) request))
                                                          post-status (:status ((:biff.ring/handler system) (assoc request :request-method :post :uri "/operations/request/claim")))]
                                                      (is (= 503 get-status post-status))
                                                      (reset! probe {:ring-get get-status :ring-post post-status}))
                                                    (with-open [client (HttpClient/newHttpClient)]
                                                      (let [builder (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/claim-observer")))
                                                                        (.header "fixture-principal" "helper-1") (.timeout (Duration/ofSeconds 5)))
                                                            response (.send client (.build builder) (HttpResponse$BodyHandlers/ofString))
                                                            asset (.send client (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/claim-assets/runtime.js")))
                                                                                   (.timeout (Duration/ofSeconds 5)) .build)
                                                                         (HttpResponse$BodyHandlers/ofString))]
                                                        (is (= 503 (.statusCode response) (.statusCode asset)))
                                                        (is (= "Gesso host is not accepting requests." (.body response) (.body asset)))
                                                        (swap! probe assoc :http-get (.statusCode response) :http-runtime (.statusCode asset))))
                                                    (let [actual? (initialization/initialized? node actual checked)
                                                          expected? (initialization/initialized? node expected checked)]
                                                      (is actual?)
                                                      (is (= (not wrong-source?) expected?))
                                                      (swap! probe assoc :actual-marker actual? :expected-marker expected?))
                                                    (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
                                                    (is (= [] (live-xtdb/q-from node "SELECT * FROM request_assignments")))
                                                    (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_transition_evidence")))
                                                    (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_live_outbox")))
                                                    (doseq [[_ table & rows] (:initializer options)]
                                                      (is (= (set rows) (set (live-xtdb/q-from node (str "SELECT * FROM " (name table)))))))
                                                    (let [root (writer-policy/activated-policy-root node (:admission options)
                                                                                                   (live-xtdb/current-submission-policy-token node))
                                                          initial (:observation root)]
                                                      (is (= actual (:source-id initial)))
                                                      (is (= :matched (:manifest-envelope initial) (:initialization-envelope initial)))
                                                      (is (< (:manifest-tx-id initial) (:initialization-tx-id initial)))
                                                      (is (= (:initialization-fingerprint checked) (:initialization-fingerprint initial)))
                                                      (when-not wrong-source?
                                                        ;; Matching durable marker alone is insufficient: the
                                                        ;; pre-traffic check needs the exact generation's checked root.
                                                        (doseq [bad [nil (assoc-in root [:observation :manifest-envelope] :unavailable)
                                                                     (assoc-in root [:observation :initialization-tx-id] (:manifest-tx-id initial))]]
                                                          (with-redefs [writer-policy/activated-policy-root (constantly bad)]
                                                            (is (= :initialization-root-mismatch
                                                                   (try (check! system) nil
                                                                        (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))))))
                                                  (check! system))))]
                  (try (boot/start! options)
                       (catch clojure.lang.ExceptionInfo error
                         (if wrong-source? error (throw error)))))]
    (is (= 1 @checks))
    (is (some? @observed))
    (qualification-event! {:case (if wrong-source? :miswired :valid)
                           :boundary :pre-traffic-check :expected-source-id expected :actual-source-id actual
                           :fault-injection (if wrong-source? :after-pre-acquisition-check :none)
                           :source-fingerprint (:source-fingerprint (requirements/describe! (example-model/model-source)))
                           :candidate-artifact (boot-byte-descriptor (Files/readAllBytes (.toPath (io/file (:artifact-path options)))))
                           :probe @probe})
    (if wrong-source?
      (do
        (when (map? running) (boot/stop! running))
        (is (instance? clojure.lang.ExceptionInfo running))
        (is (= :initializer-not-observed (:reason (ex-data running))))
        (let [system @observed listener (get system host/listener-key)]
          (let [ring-status (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))
                drained? ((:drained? listener))
                closed? (live/closed? (:gesso.live/system system))
                worker-status (:status (lifecycle/status (get system managed/handle-key)))]
            (is (= 503 ring-status))
            (is drained?)
            (is closed?)
            (is (= :stopped worker-status))
            (qualification-event! {:case :miswired :boundary :startup-refusal
                                   :fault-injection :after-pre-acquisition-check
                                   :expected-source-id expected :actual-source-id actual
                                   :source-fingerprint (:source-fingerprint (requirements/describe! (example-model/model-source)))
                                   :candidate-artifact (boot-byte-descriptor (Files/readAllBytes (.toPath (io/file (:artifact-path options)))))
                                   :reason (:reason (ex-data running)) :ring-status ring-status
                                   :listener-drained? drained? :live-closed? closed? :worker-status worker-status}))
          (with-open [client (HttpClient/newHttpClient)]
            (is (thrown? java.io.IOException
                         (.send client (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/claim-observer")))
                                          (.timeout (Duration/ofSeconds 5)) .build)
                                (HttpResponse$BodyHandlers/ofString)))))))
      (do (is (identical? @observed (:system running))) running))))

(def ^:dynamic *source-owned-claim-browser-observer* nil)
(def ^:dynamic *source-owned-claim-browser-submit* nil)
(def ^:dynamic *source-owned-claim-compete* nil)
(def ^:dynamic *source-owned-claim-http-identities* nil)

(defn- race-helpers []
  (if (= :http-reversed *source-owned-claim-compete*)
    ["helper-2" "helper-1"]
    ["helper-1" "helper-2"]))
(def ^:dynamic *source-owned-claim-pending* nil)
(def ^:dynamic *source-owned-claim-unresolved-reload* nil)
(def ^:dynamic *source-owned-claim-missing-reload* nil)
(def ^:dynamic *unresolved-reload-facts* nil)
(def ^:dynamic *source-owned-claim-response-loss* false)
(def ^:dynamic *concurrent-recovery* nil)
(def ^:dynamic *source-owned-claim-revoked-recovery* false)
(def ^:dynamic *source-owned-claim-incompatible-wire* false)
(def ^:dynamic *source-owned-claim-rollback* false)
(def ^:dynamic *source-owned-claim-compatible-generation* false)
(def ^:dynamic *source-owned-claim-retirement* false)
(def ^:dynamic *source-owned-claim-advisory* false)
(def ^:dynamic *source-owned-claim-reader-scope-controls* false)
(def ^:dynamic *source-owned-claim-acquisition-observer* nil)
(def ^:dynamic *command-control-facts* nil)
(def ^:dynamic *restart-control-facts* nil)
(def ^:dynamic *recovery-store-observer* nil)
(def ^:dynamic *recovery-store-role* nil)

(defn- recovery-store! [event node role]
  (when *recovery-store-observer*
    (*recovery-store-observer* event node role)))
(def ^:dynamic *source-owned-claim-replay-observer* nil)

(defn- observe-command-facts! [node prior after action invocations commands settlements puts journal-txs]
  (when *command-control-facts*
    (recovery-store! :capture node *recovery-store-role*)
    (let [old (mapv :transaction (:clocked-replay-inputs prior))
          history (mapv :transaction (:clocked-replay-inputs after))]
      (swap! *command-control-facts* merge
             {:commands (mapv #(select-keys % [:command-id :execution-id :operation :arguments]) commands)
              :invocations (set (map #(dissoc % :observed-basis) @invocations))
              :settlements (mapv #(assoc (select-keys % [:command-id :execution-id :resolution :outcome])
                                         :projection (get-in % [:authoritative :projection])) settlements)
              :journals (set (live-xtdb/q-from node "SELECT * FROM gesso_commands"))
              :requests (live-xtdb/q-from node "SELECT * FROM requests")
              :assignments (live-xtdb/q-from node "SELECT * FROM request_assignments")
              :history-statuses [(:status prior) (:status after)]
              :history-prefix? (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs after))))
              :action-matches? (and (every? #(= (select-keys action [:operation :arguments :observed-basis])
                                                (select-keys % [:operation :arguments :observed-basis])) commands)
                                    (= (count commands) (count @invocations))
                                    (every? (fn [c] (some #(= (:observed-basis c) (:observed-basis %))
                                                          (filter #(= (:command-id c) (:command-id %)) @invocations))) commands))
              :transactions (mapv (fn [tx]
                                    {:tx-id (:tx-id tx)
                                     :committed (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)])))
                                     :journals (vec (puts tx :gesso_commands))
                                     :requests (vec (puts tx :requests))
                                     :assignments (vec (puts tx :request_assignments))}) journal-txs)}))))

(defn- await-pending-preparation! [prepared]
  (when-not (= true (deref prepared 15000 ::timeout))
    (throw (ex-info "Claim did not reach the held preparation boundary." {}))))

(defn- observe-race-history! [observe! attempts pause!]
  ;; The HTTP settlements do not imply that asynchronous publication and
  ;; source indexing are quiescent. Retry whole read-only observations only
  ;; for moving or lagging frontiers; never combine partial evidence.
  (loop [remaining attempts]
    (let [sample (observe!)]
      (if (and (> remaining 1)
               (= :unavailable (:status sample))
               (#{:source-processing-incomplete
                  :source-frontier-changed-during-observation
                  :source-log-changed-during-observation} (:reason sample)))
        (do (pause!) (recur (dec remaining)))
        sample))))

(deftest race-history-observation-retries-only-transient-frontiers
  (let [observed {:status :observed :clocked-replay-inputs [:complete]}
        transient (mapv #(hash-map :status :unavailable :reason %)
                        [:source-processing-incomplete
                         :source-frontier-changed-during-observation
                         :source-log-changed-during-observation])
        run! (fn [samples attempts]
               (let [remaining (atom samples) pauses (atom 0)
                     result (observe-race-history!
                             #(let [sample (first @remaining)]
                                (swap! remaining subvec 1) sample)
                             attempts #(swap! pauses inc))]
                 [result @remaining @pauses]))]
    (is (= [observed [] 3] (run! (conj transient observed) 4)))
    (is (= [(second transient) [(nth transient 2) observed] 1]
           (run! (conj transient observed) 2)))
    (doseq [terminal [{:status :unsupported :reason :retained-clocked-input-not-qualified}
                      {:status :unavailable :reason :source-payload-changed-during-observation}
                      {:status :unavailable :reason :source-ingestion-failed}
                      {:status :unavailable :reason :source-log-read-failed}]]
      (is (= [terminal [observed] 0] (run! [terminal observed] 4))))))

(defn- check-boot-race! [node prior before action invocations results]
  (let [[winning-helper losing-helper] (race-helpers)
        [winner loser] (mapv :command results)
        settlements (mapv :settlement results)
        binding (fn [c helper] (resolution/require-binding
                               (assoc (select-keys c [:command-id :operation :arguments])
                                      :principal (identity/principal helper))))
        bindings [(binding winner winning-helper) (binding loser losing-helper)]
        accepted {:outcome :request/claimed :helper winning-helper}
        refused {:outcome :request/not-claimable :reason :already-claimed}
        records [(resolution/command-record (first bindings) accepted "t1")
                 (resolution/command-record (second bindings) refused "t2")]
        request-row (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment-row {:xt/id "primary-r1" :request-id "r1" :helper winning-helper
                        :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        after (observe-race-history! #(coverage/observe-local-processed-retained-clocked-inputs! node)
                                     50 #(Thread/sleep 100))
        old (mapv :transaction (:clocked-replay-inputs prior)) history (mapv :transaction (:clocked-replay-inputs after))
        puts (fn [tx table] (vec (mapcat (fn [[op target & docs]] (when (and (= :put-docs op) (= table target)) docs)) (:ops tx))))
        journal-txs (filterv #(seq (puts % :gesso_commands)) (drop (count old) history))]
    (when *command-control-facts*
      (swap! *command-control-facts* assoc :http-statuses (mapv :http-status results))
      (observe-command-facts! node prior after action invocations [winner loser] settlements puts journal-txs))
    (is (= 2 (count results) (count @invocations)))
    (is (= 2 (count (set (map :command-id [winner loser])))))
    (is (= 2 (count (set (map :execution-id [winner loser])))))
    (doseq [[c b settled result] (map vector [winner loser] bindings settlements results)]
      (is (= (select-keys action [:operation :arguments :observed-basis])
             (select-keys c [:operation :arguments :observed-basis])))
      (is (some #{(assoc b :execution-id (:execution-id c) :observed-basis (:observed-basis c))} @invocations))
      (is (= (:command-id c) (:command-id settled)))
      (is (= (:execution-id (or (:recovery-command result) c)) (:execution-id settled)))
      (is (= {:status :claimed :helper winning-helper} (get-in settled [:authoritative :projection]))))
    (is (= [:confirmed :rejected] (mapv :resolution settlements)))
    (is (= [:request/claimed :request/not-claimable] (mapv :outcome settlements)))
    (is (= (set records) (set (live-xtdb/q-from node "SELECT * FROM gesso_commands"))))
    (is (= [request-row] (live-xtdb/q-from node "SELECT * FROM requests")))
    (is (= [assignment-row] (live-xtdb/q-from node "SELECT * FROM request_assignments")))
    (is (= :observed (:status prior) (:status after))
        (pr-str {:prior (select-keys prior [:status :reason])
                 :after (select-keys after [:status :reason])}))
    (is (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs after)))))
    (is (= 3 (count journal-txs)))
    (is (= [true false true]
           (mapv #(-> (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id %)]) first :committed) journal-txs)))
    (is (= [(first records) (resolution/command-record (second bindings) {:outcome :request/claimed :helper losing-helper} "t1") (second records)]
           (mapv #(first (puts % :gesso_commands)) journal-txs)))
    (is (= [[request-row] [request-row] []] (mapv #(puts % :requests) journal-txs)))
    (is (= [[assignment-row] [(assoc assignment-row :helper losing-helper)] []] (mapv #(puts % :request_assignments) journal-txs)))))

(defn- check-boot-claim-correlation! [node prior before expected-action invocations command settled recovery-command & [retained-before-activation]]
  (let [binding (resolution/require-binding
                 (assoc (select-keys command [:command-id :operation :arguments])
                        :principal (identity/principal "helper-1")))
        expected-invocation (assoc binding :execution-id (:execution-id command)
                                  :observed-basis (:observed-basis command))
        record (resolution/command-record binding {:outcome :request/claimed :helper "helper-1"} "t1")
        request-row (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment-row {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                        :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        after (or retained-before-activation (coverage/observe-local-processed-retained-clocked-inputs! node))
        old (mapv :transaction (:clocked-replay-inputs prior)) history (mapv :transaction (:clocked-replay-inputs after))
        added (drop (count old) history)
        puts (fn [tx table] (mapcat (fn [[op target & docs]] (when (and (= :put-docs op) (= table target)) docs)) (:ops tx)))
        journal-txs (filter #(seq (puts % :gesso_commands)) added)]
    (when *command-control-facts*
      (observe-command-facts! node prior after expected-action invocations [command] [settled] puts journal-txs))
    (is (= (select-keys expected-action [:operation :arguments :observed-basis])
           (select-keys command [:operation :arguments :observed-basis])))
    (is (= [expected-invocation] @invocations))
    (is (= (if recovery-command :already-incorporated :confirmed) (:resolution settled)))
    (is (= (:command-id command) (:command-id settled)))
    (is (= (:execution-id (or recovery-command command)) (:execution-id settled)))
    (is (= :request/claimed (:outcome settled)))
    (is (= {:status :claimed :helper "helper-1"} (get-in settled [:authoritative :projection])))
    (is (= [record] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
    (is (= [request-row] (live-xtdb/q-from node "SELECT * FROM requests")))
    (is (= [assignment-row] (live-xtdb/q-from node "SELECT * FROM request_assignments")))
    (is (= :observed (:status prior) (:status after)))
    (is (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs after)))))
    (is (= 1 (count journal-txs)))
    (when-let [tx (first journal-txs)]
      (is (= [record] (vec (puts tx :gesso_commands))))
      (is (= [request-row] (vec (puts tx :requests))))
      (is (= [assignment-row] (vec (puts tx :request_assignments)))))))

(defn- check-boot-unresolved-cut! [node prior before action invocations command]
  ;; No settlement is available to the browser. Independently check the
  ;; exact committed journal and original physical invocation, not a made-up
  ;; settlement supplied to the ordinary correlation checker.
  (let [binding (resolution/require-binding
                 (assoc (select-keys command [:command-id :operation :arguments])
                        :principal (identity/principal "helper-1")))
        record (resolution/command-record binding {:outcome :request/claimed :helper "helper-1"} "t1")
        request-row (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment-row {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                        :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        sample (coverage/observe-local-processed-retained-clocked-inputs! node)
        old (mapv :transaction (:clocked-replay-inputs prior)) history (mapv :transaction (:clocked-replay-inputs sample))
        puts (fn [tx table] (vec (mapcat (fn [[op target & docs]]
                                          (when (and (= :put-docs op) (= table target)) docs)) (:ops tx))))
        suffix (drop (count old) history)
        txs (filter #(seq (puts % :gesso_commands)) suffix)
        writes (browser-inventory/recovery-write-inventory suffix)]
    (is (= (select-keys action [:operation :arguments :observed-basis])
           (select-keys command [:operation :arguments :observed-basis])))
    (is (= [(assoc binding :execution-id (:execution-id command) :observed-basis (:observed-basis command))] @invocations))
    (is (= [record] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
    (is (= [request-row] (live-xtdb/q-from node "SELECT * FROM requests")))
    (is (= [assignment-row] (live-xtdb/q-from node "SELECT * FROM request_assignments")))
    (is (= :observed (:status prior) (:status sample)))
    (is (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs sample)))))
    (is (= 1 (count txs)))
    (is (= [{:tx-id (:tx-id (first txs))
             :writes {:requests 1 :request_assignments 1
                      :gesso_commands 1 :gesso_transition_evidence 1}}] writes))
    (when-let [tx (first txs)]
      (is (= true (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)])))))
      (is (= [record] (puts tx :gesso_commands)))
      (is (= [request-row] (puts tx :requests)))
      (is (= [assignment-row] (puts tx :request_assignments))))
    {:invocations @invocations
     :requests (live-xtdb/q-from node "SELECT * FROM requests")
     :assignments (live-xtdb/q-from node "SELECT * FROM request_assignments")
     :journals (live-xtdb/q-from node "SELECT * FROM gesso_commands")
     :history-statuses [(:status prior) (:status sample)]
     :history-prefix? (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs sample))))
     :write-inventory writes
     :transactions (mapv (fn [tx] {:tx-id (:tx-id tx)
                                  :committed (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)])))
                                  :journals (puts tx :gesso_commands)
                                  :requests (puts tx :requests)
                                  :assignments (puts tx :request_assignments)}) txs)}))

(defn- check-loser-retained-cut! [node prior sample]
  (let [old (mapv :transaction (:clocked-replay-inputs prior))
        history (mapv :transaction (:clocked-replay-inputs sample))
        writes (browser-inventory/recovery-write-inventory (drop (count old) history))
        claim-writes {:requests 1 :request_assignments 1
                      :gesso_commands 1 :gesso_transition_evidence 1}
        refusal-writes {:gesso_commands 1 :gesso_transition_evidence 1}]
    (is (= :observed (:status prior) (:status sample)))
    (is (= (:clocked-replay-inputs prior) (vec (take (count old) (:clocked-replay-inputs sample)))))
    ;; Count attempted writes in the aborted stale Claim as well.
    (is (= [claim-writes claim-writes refusal-writes] (mapv :writes writes)))
    (is (= [true false true]
           (mapv (fn [{:keys [tx-id]}]
                   (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" tx-id]))))
                 writes)))
    writes))

(defn- browser-lost-refusal-hooks [node prior invocations response-gate submission-mode]
  (let [held (atom nil)
        cut! (fn [] {:history (coverage/observe-local-processed-retained-clocked-inputs! node)
                     :rows (selected-rows node lost-response/protected-tables)
                     :invocations @invocations})]
    {:check-refusal-held! (fn [command]
                            (when-not (= true (deref (:projected response-gate) 20000 ::timeout))
                              (throw (ex-info "Guarded refusal did not reach the response barrier." {})))
                            (is (not (realized? (:release response-gate))))
                            (let [cut (cut!)
                                  record (resolution/command-record
                                          (resolution/require-binding
                                           (assoc (select-keys command [:command-id :operation :arguments])
                                                  :principal (identity/principal "helper-2")))
                                          {:outcome :request/not-claimable :reason :already-claimed} "t2")]
                              (is (= 2 (count (:invocations cut))))
                              (is (= [record] (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?" (:xt/id record)])))
                              (check-loser-retained-cut! node prior (:history cut))
                              (reset! held cut)))
     :release-refusal! #(deliver (:release response-gate) true)
     :observe-refusal-recovery! (fn [observe!]
                                  (when-not @held
                                    (throw (ex-info "Missing held refusal cut." {})))
                                  (reset! submission-mode :reconcile)
                                  (let [frontier-before (frontier/query-options! node)
                                        window (live-xtdb/capture-policy-outcomes! node 8 observe!)]
                                    (when (= :threw (:outcome window)) (throw (:error window)))
                                    (is (= :matched-local-policy-outcome-window (:policy-window window)))
                                    (is (live-xtdb/policy-capture-origin-matches? window node))
                                    (is (empty? (:calls window)))
                                    (is (= frontier-before (frontier/query-options! node)))
                                    (is (= @held (cut!)))
                                    (:result window)))}))

(defn- cancel-held-claim-response! [pending response-gate observe!]
  (let [{:keys [projected release]} response-gate]
    (try
      (when-not (= true (deref projected 20000 ::timeout))
        (throw (ex-info "Committed Claim did not reach the response barrier." {})))
      (let [pending-before? (not (.isDone pending))
            observed (observe!)
            cancel-return (.cancel pending true)
            exceptional? (.isCompletedExceptionally pending)
            cancellation-exception? (instance? java.util.concurrent.CancellationException
                                                 (try (.join pending)
                                                      (catch java.util.concurrent.CancellationException e e)
                                                      (catch java.util.concurrent.CompletionException e (.getCause e))))]
        (is pending-before?)
        (is cancel-return)
        (is exceptional?)
        (is cancellation-exception?)
        (when *command-control-facts*
          (swap! *command-control-facts* assoc :cancellation
                 {:pending-before? pending-before? :cancel-return cancel-return
                  :exceptional? exceptional? :cancellation-exception? cancellation-exception?}))
        observed)
      (finally (deliver release true)))))

(defn- read-claim-advisory! [input]
  (let [reader (BufferedReader. (InputStreamReader. input StandardCharsets/UTF_8))]
    (loop []
      (when-let [line (.readLine reader)]
        (if (= "event: live-update" line)
          (let [data (.readLine reader)]
            (when (and data (str/starts-with? data "data: "))
              (edn/read-string (subs data 6))))
          (recur))))))

(defn- acquisition-response [response]
  (let [request (.request response)]
    {:method (.method request) :path (.getPath (.uri request)) :query (.getRawQuery (.uri request))
     :principal (.orElse (.firstValue (.headers request) "fixture-principal") "")
     :status (.statusCode response)
     :progression-header (.orElse (.firstValue (.headers request) progression-http/request-header-name) nil)
     :content-type (.orElse (.firstValue (.headers response) "content-type") "")
     :cache-control (.orElse (.firstValue (.headers response) "cache-control") "")}))

(defn- check-reader-refresh! [client request reader state requirement & [missed]]
  (let [id "request-list-l1"
        parse (fn [s] (xml/parse (ByteArrayInputStream. (.getBytes ^String s StandardCharsets/UTF_8))))
        root (-> (re-find #"<div\b[^>]*data-gesso-live-fragment=\"request-list-l1\"[^>]*>" (.body reader))
                 (str/replace #">$" "/>") parse :attrs)
        prior (parse (re-find #"<section\b[^>]*id=\"request-list-l1\"[^>]*>.*?</section>" (.body reader)))
        [started effects] (adapter/step state {:event :fragment/refresh-requested :fragment-id id})
        [kind {:keys [fragment-id request-generation requirements]}] (first effects)
        correlation {:fragment-id id :request-generation request-generation :request-id "reader-refresh"}
        [bound bind-effects] (adapter/step started (assoc correlation :event :htmx/before-request))
        [busy busy-effects] (adapter/step bound {:event :fragment/refresh-requested :fragment-id id})
        minimum (apply progression/compose requirements)
        header (progression-http/encode-request-progression minimum)
        send! (fn [principal]
                (.send client (.build (cond-> (request (:hx-get root) principal)
                                        header (.header progression-http/request-header-name header)))
                       (HttpResponse$BodyHandlers/ofString)))
        observations (atom [])
        denial (atom nil)
        original frontier/q-with-basis!
        response (with-redefs [frontier/q-with-basis!
                               (fn [ctx query]
                                 (let [result (original ctx query)]
                                   (when (= "/fragments/request-list" (:uri ctx))
                                     (swap! observations conj {:minimum (live/progression ctx) :result result}))
                                   result))]
                   (let [denied (send! "other")]
                     (is (= 403 (.statusCode denied)))
                     (is (empty? @observations))
                     (reset! denial {:denied (assoc (acquisition-response denied) :body (.body denied))
                                     :denied-reads @observations}))
                   (send! "reader"))
        [{observed :minimum {:keys [basis rows]} :result}] @observations
        replacement (parse (.body response))
        terminal (assoc correlation :event :htmx/after-request)
        [unadopted unadopted-effects] (adapter/step bound terminal)
        [admitted swap-effects] (adapter/step bound (assoc correlation :event :htmx/before-swap))
        [adopted _] (adapter/step admitted (assoc correlation :event :htmx/after-swap))
        [finished finish-effects] (adapter/step adopted terminal)]
    (is (= "/fragments/request-list?scope=l1" (:hx-get root)))
    (is (= "#request-list-l1" (:hx-target root)))
    (is (str/starts-with? (:hx-swap root) "outerHTML"))
    (is (= (reader-observation/expected-fragment id "open" "unassigned") prior))
    (is (= 1 (count effects)))
    (is (= :fragment/refresh kind))
    (is (= id fragment-id))
    (is (= (if requirement #{requirement} #{}) requirements))
    (is (= requirement minimum (progression-http/decode-request-progression header)))
    (is (= [:htmx/allow-request] (mapv first bind-effects)))
    (is (= bound busy))
    (is (not-any? #(= :fragment/refresh (first %)) busy-effects))
    (is (= 200 (.statusCode response)))
    (is (= 1 (count @observations)))
    (is (progression/covers? observed minimum))
    (is (progression/satisfied-by? basis minimum
                                  (keep #(live-xtdb/progression-witness % basis)
                                        (progression/required-bases minimum))))
    (is (= [{:status :claimed :helper "helper-1"}] rows))
    (is (= (reader-observation/expected-fragment id "claimed" "helper-1") replacement))
    (is (not= prior replacement))
    (is (= requirements (get-in unadopted [:fragments id :queued-requirements])))
    (when missed
      ;; The test oracle knows the missed write; the reader does not. The
      ;; headerless acquisition must cover it through the selected-node read.
      (is (nil? header))
      (is (true? (get-in bound [:fragments id :inflight :advisory?])))
      (is (true? (get-in unadopted [:fragments id :queued-advisory?])))
      (is (progression/satisfied-by? basis missed
                                    (keep #(live-xtdb/progression-witness % basis)
                                          (progression/required-bases missed)))))
    (is (empty? unadopted-effects))
    (is (some #(= :htmx/allow-swap (first %)) swap-effects))
    (is (true? (get-in adopted [:fragments id :inflight :adopted?])))
    (is (nil? (get-in finished [:fragments id :inflight])))
    (is (empty? (get-in finished [:fragments id :queued-requirements])))
    (is (false? (get-in finished [:fragments id :queued-advisory?])))
    (is (empty? finish-effects))
    (merge @denial {:response (acquisition-response response) :reads @observations :prior prior :replacement replacement
                    ;; Include the alternative transport completion without adoption.
                    :coordination (into {} (map (fn [[phase snapshot]]
                                                  [phase (adapter/fragment-state snapshot id)]))
                                        [[:bound bound] [:without-swap unadopted]
                                         [:adopted adopted] [:finished finished]])})))

(declare reader-interest await-reader-retirement!)

(defn- check-late-reader-interest! [client request get! reader initial system worker command submit-http!
                                   source-fingerprint]
  (let [source (:source (:gesso.live/system system))
        disconnected? (= :disconnect-before-publication *source-owned-claim-advisory*)
        path (second (re-find #"sse-connect=\"([^\"]+)\"" (.body reader)))
        open! #(.send client (.build (request path "reader")) (HttpResponse$BodyHandlers/ofInputStream))
        interruption (when disconnected?
                       (let [response (open!)
                             connected (with-open [input (.body response)]
                                         (is (= 200 (.statusCode response)))
                                         (reader-interest source))]
                         {:original-stream (acquisition-response response)
                          :connected connected :retired (await-reader-retirement! source)}))
        before (live-source/stats source)]
    (is (= "/streams/request-list?scope=l1" path))
    (is (= [{:status :open}] (:rows initial)))
    (is (zero? (:active-consumer-count before)))
    ;; No reader interest exists until the write and its dispatch are finished.
    (let [result (submit-http! "helper-1" command)
          done (await-worker-state! worker #(pos? (:total-dispatch-accepted %)))
          dispatched (filterv #(= :dispatch-accepted (:status %))
                              (get-in done [:last-cycle :results]))
          missed (apply progression/compose (map :progression dispatched))
          after (live-source/stats source)
          committed (get-in result [:settlement :authoritative :basis])]
      (is (seq dispatched))
      (is (some? missed))
      (is (some? committed))
      (is (neg? (live-xtdb/compare-bases (:basis initial) committed)))
      (is (not (progression/satisfied-by? (:basis initial) missed)))
      (is (zero? (:active-consumer-count after)))
      (is (< (:fanout-count before) (:fanout-count after)))
      (is (= (:attempted-count before) (:attempted-count after)))
      (is (zero? (:pending-count after)))
      (let [denied (get! path "other")
            denied-interest (reader-interest source)
            response (open!)
            recovered (with-open [input (.body response)]
                        (is (= 403 (.statusCode denied)))
                        (is (= 200 (.statusCode response)))
                        (is (= 1 (:subscription-count (live-source/stats source))))
                        ;; A successful stream open is headerless, not replay
                        ;; of the missed event or automatic acquisition intent.
                        (let [interest (reader-interest source)
                              [state effects] (adapter/step (adapter/initial-state)
                                                {:event :live/advisory-observed
                                                 :fragment-id "request-list-l1"})]
                          (is (empty? effects))
                          (is (true? (get-in state [:fragments "request-list-l1" :queued-advisory?])))
                          (is (empty? (get-in state [:fragments "request-list-l1" :queued-requirements])))
                          (is (nil? (get-in state [:fragments "request-list-l1" :inflight])))
                          {:interest interest
                           :fragment (check-reader-refresh! client request reader state nil
                                       (progression/compose missed (progression/requirement committed)))}))
            retired (when disconnected? (await-reader-retirement! source))]
        (when disconnected?
          (when-let [observe! *source-owned-claim-acquisition-observer*]
            (observe! {:source-fingerprint source-fingerprint :settlement (:settlement result)
                       :initial initial :interruption interruption
                       :publication (mapv #(select-keys % [:subscription-count :active-consumer-count
                                                           :indexed-scope-count :pending-count
                                                           :fanout-count :attempted-count :accepted-count]) [before after])
                       :dispatches dispatched :denied-stream (acquisition-response denied)
                       :denied-interest denied-interest :reopened-stream (acquisition-response response)
                       :reopened-interest (:interest recovered) :retired retired
                       :fragment (:fragment recovered)}))))
      result)))

(defn- reader-interest [source]
  (select-keys (live-source/stats source) [:subscription-count :active-consumer-count :indexed-scope-count]))

(defn- check-installed-reader-scope! [client request get! reader system]
  (let [source (:source (:gesso.live/system system))
        fragment-path (second (re-find #"hx-get=\"([^\"]+)\"" (.body reader)))
        stream-path (second (re-find #"sse-connect=\"([^\"]+)\"" (.body reader)))
        original frontier/q-with-basis!
        calls (atom [])
        reads (atom [])
        interest (reader-interest source)
        path-only (fn [path] (first (str/split path #"\?" 2)))]
    (is (= "/fragments/request-list?scope=l1" fragment-path))
    (is (= "/streams/request-list?scope=l1" stream-path))
    (is (every? zero? (vals interest)))
    (with-redefs [frontier/q-with-basis!
                  (fn [ctx query]
                    (let [selected? (#{(path-only fragment-path) (path-only stream-path)} (:uri ctx))]
                      (when selected? (swap! calls conj (:uri ctx)))
                      (let [result (original ctx query)]
                        (when selected? (swap! reads conj result))
                        result)))]
      (doseq [suffix ["" "?scope=l2" "?scope=" "?scope=l1&scope=l2"
                      "?scope=l1&scope=l1" "?scope=%6c1"]]
        (let [fragment (get! (str (path-only fragment-path) suffix) "reader")
              stream (.send client (.build (request (str (path-only stream-path) suffix) "reader"))
                            (HttpResponse$BodyHandlers/ofInputStream))]
          (with-open [input (.body stream)]
            (is (= 400 (.statusCode fragment)) suffix)
            (is (= "Fragment request not admitted." (.body fragment)) suffix)
            (is (= 403 (.statusCode stream)) suffix)
            (is (= interest (reader-interest source)) suffix))))
      (is (= 403 (.statusCode (get! fragment-path "other"))))
      (let [denied (.send client (.build (request stream-path "other"))
                          (HttpResponse$BodyHandlers/ofInputStream))]
        (with-open [input (.body denied)]
          (is (= 403 (.statusCode denied)))))
      (is (empty? @calls))
      (is (empty? @reads))
      (is (= interest (reader-interest source)))
      (let [valid (get! fragment-path "reader")
            observed (xml/parse (ByteArrayInputStream. (.getBytes (.body valid) StandardCharsets/UTF_8)))]
        (is (= 200 (.statusCode valid)))
        (is (= "no-store" (.orElse (.firstValue (.headers valid) "cache-control") "")))
        (is (= (reader-observation/expected-fragment "request-list-l1" "open" "unassigned") observed))
        (is (= [(path-only fragment-path)] @calls))
        (is (= 1 (count @reads)))
        (is (= [{:status :open}] (:rows (first @reads))))
        (is (some? (:basis (first @reads))))
        (is (= interest (reader-interest source)))))))

(defn- await-reader-retirement! [source]
  (let [deadline (+ (System/nanoTime) 10000000000)]
    (loop []
      (let [interest (reader-interest source)]
        (if (every? zero? (vals interest))
          interest
          (do (when (> (System/nanoTime) deadline)
                (throw (ex-info "Reader disconnect did not release interest" {:interest interest})))
              (Thread/sleep 25)
              (recur)))))))

(defn- check-reader-reconnect! [client request reader source worker node input requirement revoked?]
  ;; Observe terminal acknowledgment before disconnect, not DOM adoption.
  (let [done (await-worker-state! worker #(pos? (:total-dispatch-accepted %)))
        accepted (:total-dispatch-accepted done)
        dispatched (filterv #(= :dispatch-accepted (:status %)) (get-in done [:last-cycle :results]))
        outbox #(set (live-xtdb/q-from node "SELECT * FROM gesso_live_outbox"))
        rows (outbox)
        connected (reader-interest source)
        _ (.close input)
        retired (await-reader-retirement! source)
        path "/streams/request-list?scope=l1"
        denied (.send client (.build (request path "other")) (HttpResponse$BodyHandlers/ofString))
        after-denial (reader-interest source)
        dispatch-stats #(select-keys (live-source/stats source) [:fanout-count :attempted-count :accepted-count])
        before-reconnect (dispatch-stats)
        revoked (try
                  (reset! revoked? true)
                  (let [stream (.send client (.build (request path "reader")) (HttpResponse$BodyHandlers/ofString))
                        reads (atom [])
                        original frontier/q-with-basis!
                        fragment (with-redefs [frontier/q-with-basis!
                                              (fn [ctx query]
                                                (swap! reads conj (:uri ctx))
                                                (original ctx query))]
                                   (.send client (.build (request "/fragments/request-list?scope=l1" "reader"))
                                          (HttpResponse$BodyHandlers/ofString)))]
                    {:stream (acquisition-response stream)
                     :fragment (assoc (acquisition-response fragment) :body (.body fragment))
                     :reads @reads :interest (reader-interest source)})
                  (finally (reset! revoked? false)))
        response (.send client (.build (request path "reader")) (HttpResponse$BodyHandlers/ofInputStream))
        recovered (with-open [reconnected (.body response)]
                    (is (= 200 (.statusCode response)))
                    (let [interest (reader-interest source)
                          ;; Reconnect is headerless; do not replay the old notice.
                          [state effects] (adapter/step (adapter/initial-state)
                                                       {:event :live/advisory-observed :fragment-id "request-list-l1"})]
                      (is (empty? effects))
                      (is (empty? (get-in state [:fragments "request-list-l1" :queued-requirements])))
                      (is (true? (get-in state [:fragments "request-list-l1" :queued-advisory?])))
                      {:interest interest :fragment (check-reader-refresh! client request reader state nil requirement)}))
        final-interest (await-reader-retirement! source)]
    (is (seq dispatched))
    (is (= 403 (.statusCode denied)))
    (is (= connected (:interest recovered)))
    (is (= retired after-denial final-interest (:interest revoked)))
    (is (= 403 (get-in revoked [:stream :status]) (get-in revoked [:fragment :status])))
    (is (= [] (:reads revoked)))
    (is (= before-reconnect (dispatch-stats)))
    (is (= accepted (:total-dispatch-accepted (lifecycle/status worker))))
    (is (= rows (outbox)))
    {:worker-counts [accepted (:total-dispatch-accepted (lifecycle/status worker))]
     :dispatches dispatched :outbox-before rows :outbox-after (outbox)
     :interests [connected retired after-denial (:interest recovered) final-interest]
     :denied-stream (acquisition-response denied) :reopened-stream (acquisition-response response)
     :revoked revoked :dispatch-stats [before-reconnect (dispatch-stats)]
     :fragment (:fragment recovered)}))

(defn- check-reader-revoked-refresh! [client request state requirement revoked?]
  (let [id "request-list-l1"
        [started effects] (adapter/step state {:event :fragment/refresh-requested :fragment-id id})
        [kind {:keys [request-generation requirements]}] (first effects)
        correlation {:fragment-id id :request-generation request-generation :request-id "revoked-refresh"}
        [bound bind-effects] (adapter/step started (assoc correlation :event :htmx/before-request))
        header (progression-http/encode-request-progression (apply progression/compose requirements))
        send! (fn [] (.send client (.build (-> (request "/fragments/request-list?scope=l1" "reader")
                                               (.header progression-http/request-header-name header)))
                            (HttpResponse$BodyHandlers/ofString)))
        observed (atom [])
        original frontier/q-with-basis!]
    (is (= :fragment/refresh kind))
    (is (= #{requirement} requirements))
    (is (= [:htmx/allow-request] (mapv first bind-effects)))
    (with-redefs [frontier/q-with-basis! (fn [ctx query]
                                         (let [result (original ctx query)]
                                           (when (= "/fragments/request-list" (:uri ctx))
                                             (swap! observed conj result)
                                             ;; Revoke after the protected read, before serialization/handoff.
                                             (reset! revoked? true))
                                           result))]
      (let [response (send!)
            [finished failure-effects] (adapter/step bound (assoc correlation :event :http/failed :reason :http-status))]
        (is (= 1 (count @observed)))
        (is (= [{:status :claimed :helper "helper-1"}] (:rows (first @observed))))
        (is @revoked?)
        (is (= 403 (.statusCode response)))
        (is (= "Fragment request not admitted." (.body response)))
        (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") "")))
        (is (= [:fragment/request-failed] (mapv first failure-effects)))
        (is (nil? (get-in finished [:fragments id :inflight])))
        (is (= #{requirement} (get-in finished [:fragments id :queued-requirements])))
        (is (empty? (:continuity finished)))
        (is (= 403 (.statusCode (send!))))
        (is (= 1 (count @observed)))))))

(defn- check-reader-advisory! [client request get! reader initial system worker command submit-http! revoked? source-fingerprint]
  (let [path "/streams/request-list?scope=l1"
        source (:source (:gesso.live/system system))
        subscriptions #(:subscription-count (live-source/stats source))
        before (subscriptions)
        unauthorized (get! path "other")
        after-denial (subscriptions)
        response (.send client (.build (request path "reader")) (HttpResponse$BodyHandlers/ofInputStream))]
    (with-open [input (.body response)]
      (is (= 403 (.statusCode unauthorized)))
      (is (= 200 (.statusCode response)))
      (is (= 1 (:subscription-count (live-source/stats (:source (:gesso.live/system system))))))
      (let [after-open (subscriptions)
            pending (future (read-claim-advisory! input))]
        (try
          (let [older (when (= :ordered-refresh *source-owned-claim-advisory*)
                        (reader-ordering/prepare! client request reader))
                before-refresh (atom [])
                original frontier/q-with-basis!
                [result payload]
                (with-redefs [frontier/q-with-basis!
                              (fn [ctx query]
                                (let [read (original ctx query)]
                                  (when (= "/fragments/request-list" (:uri ctx))
                                    (swap! before-refresh conj read))
                                  read))]
                  [(submit-http! "helper-1" command) (deref pending 25000 ::timeout)])]
            (when-not (map? payload)
              (throw (ex-info "Reader did not receive the Claim advisory." {:payload payload})))
            (is (= {:topic :example/request-list :id "l1"}
                   (select-keys (:invalidation payload) [:topic :id])))
            (is (some? (:progression payload)))
            (is (= (:progression payload) (get-in payload [:invalidation :progression])))
            (let [requirement (progression/wire->requirement (:progression payload))
                  [state effects] (adapter/step (adapter/initial-state)
                                                {:event :live/advisory-observed
                                                 :fragment-id "request-list-l1" :requirement requirement})]
              (is (empty? effects))
              (is (nil? (get-in state [:fragments "request-list-l1" :inflight])))
              (is (= #{requirement} (get-in state [:fragments "request-list-l1" :queued-requirements])))
              (case *source-owned-claim-advisory*
                :refresh (let [commit (get-in result [:settlement :authoritative :basis])
                               advisory {:initial-reads initial :fragment-reads @before-refresh
                                         :effects effects
                                         :inflight (get-in state [:fragments "request-list-l1" :inflight])
                                         :queued-refresh? (get-in state [:fragments "request-list-l1" :queued-refresh?])
                                         :queued-requirements (get-in state [:fragments "request-list-l1" :queued-requirements])}
                               _ (is (= 1 (count initial)))
                               _ (is (= [{:status :open}] (:rows (first initial))))
                               _ (is (live-xtdb/basis-advances? (:basis (first initial)) commit))
                               _ (is (empty? @before-refresh))
                               fragment (check-reader-refresh! client request reader state requirement)]
                           (when *source-owned-claim-acquisition-observer*
                             (*source-owned-claim-acquisition-observer*
                              {:source-fingerprint source-fingerprint :settlement (:settlement result)
                               :stream {:response (acquisition-response response) :payload payload
                                        :denied (acquisition-response unauthorized)
                                        :subscriptions-before before :subscriptions-after-denial after-denial
                                        :subscriptions-after after-open}
                               :advisory advisory :fragment fragment})))
                :revoked-refresh (check-reader-revoked-refresh! client request state requirement revoked?)
                :ordered-refresh (reader-ordering/check! client request older requirement)
                :reconnect (let [reconnect (check-reader-reconnect! client request reader source worker
                                                                   (:xtdb/connectable system) input requirement revoked?)]
                             (when *source-owned-claim-acquisition-observer*
                               (*source-owned-claim-acquisition-observer*
                                {:source-fingerprint source-fingerprint :settlement (:settlement result)
                                 :stream {:response (acquisition-response response) :payload payload
                                          :denied (acquisition-response unauthorized)
                                          :subscriptions-before before :subscriptions-after-denial after-denial
                                          :subscriptions-after after-open}
                                 :reconnect reconnect})))
                nil))
            ;; The retained HTML is a fixture observation, not a live DOM.
            (is (.contains (.body reader) "data-field=\"status\">open<"))
            (is (.contains (.body reader) "data-field=\"helper\">unassigned<"))
            (is (= :claimed (get-in result [:settlement :authoritative :projection :status])))
            (let [done (await-worker-state! worker #(pos? (:total-dispatch-accepted %)))]
              (is (pos? (:total-dispatch-accepted done))))
            result)
          (finally (future-cancel pending)))))))

(def ^:dynamic *fail-after-claim-installation* false)

(defn- fail-after-claim-installation! [options]
  (let [start host/start!
        captured (atom nil)
        failure (ex-info "Injected post-installation failure" {:reason :fixture-activation-failure})
        tables (into #{:gesso_commands :request_assignments :gesso_transition_evidence
                       :gesso_live_outbox :gesso_initializations :gesso_publication_manifests} (map second) (:initializer options))
        result (with-redefs [host/start!
                             (fn [assembly delegate config & startup-checks]
                               (host-probe/start-observed! start assembly delegate config startup-checks
                                               (fn [system check!]
                                                 (is (true? (check! system)))
                                                 (let [node (:xtdb/connectable system)
                                                       token (live-xtdb/current-submission-policy-token node)
                                                       worker (get system managed/handle-key)
                                                       listener (get system host/listener-key)
                                                       root (writer-policy/activated-policy-root node (:admission options) token)]
                                                   (reset! captured {:system system :node node :token token
                                                                     :root root :rows (selected-rows node tables)
                                                                     :assembly assembly :delegate delegate :config config
                                                                     :tables tables})
                                                   (is (some? root))
                                                   (is (= :open (:phase (live-xtdb/owned-submission-policy-state node token))))
                                                   (is (= :waiting-for-activation (:status (await-worker-state! worker #(= :waiting-for-activation (:status %))))))
                                                   (is (zero? (:cycles (lifecycle/status worker))))
                                                   (is (= 503 (:status ((:biff.ring/handler system)
                                                                       {:request-method :post :uri "/operations/request/claim"}))))
                                                   (with-open [client (HttpClient/newHttpClient)]
                                                     (is (= 503 (.statusCode (.send client
                                                                                   (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/claim-observer")))
                                                                                       (.timeout (Duration/ofSeconds 5)) .build)
                                                                                   (HttpResponse$BodyHandlers/ofString))))))
                                                   (throw failure)))))]
                 (try (boot/start! options)
                      (catch clojure.lang.ExceptionInfo error error)))]
    (when (map? result) (boot/stop! result))
    (is (identical? failure result))
    (when-not (identical? failure result)
      (throw (ex-info "Expected injected failure" {} (when (instance? Throwable result) result))))
    (let [{:keys [system node token rows] :as failed} @captured
          listener (get system host/listener-key)
          worker (get system managed/handle-key)
          stopped (lifecycle/status worker)]
      (is (every? empty? (vals (select-keys rows [:gesso_commands :request_assignments :gesso_transition_evidence :gesso_live_outbox]))))
      (is (= :stopped (:status stopped)))
      (is (zero? (:cycles stopped)))
      (is ((:drained? listener)))
      (is (live/closed? (:gesso.live/system system)))
      (is (nil? (live-xtdb/owned-submission-policy-state node token)))
      (is (nil? (live-xtdb/current-submission-policy-token node)))
      (is (nil? (writer-policy/activated-policy-root node (:admission options) token)))
      (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-observer"}))))
      (with-open [client (HttpClient/newHttpClient)]
        (is (thrown? java.io.IOException
                     (.send client (-> (HttpRequest/newBuilder (URI/create (str (:base-url listener) "/claim-observer")))
                                       (.timeout (Duration/ofSeconds 5)) .build)
                            (HttpResponse$BodyHandlers/ofString)))))
      failed)))

(defn- check-retained-root-substitutions! [failed]
  (let [{:keys [assembly delegate config root rows tables]} failed
        {:keys [initializer descriptor]} (:root root)
        {:keys [source-id]} (:observation root)
        admission (get-in config [:mapped-writer-policy :admission])
        checked (induction/check-mapped-initialization! admission initializer)
        changed (assoc-in initializer [0 2 :created-at] "substituted")
        changed-checked (induction/check-mapped-initialization! admission changed)
        refuse! (fn [candidate expected]
                  (let [checks (atom 0)
                        result (live-xtdb/capture-tx-api-calls!
                                #(host/start! assembly delegate
                                              (assoc candidate :pre-traffic-check!
                                                     (fn [_] (swap! checks inc) true))))]
                    (when (= :returned (:outcome result))
                      (host/stop! (:result result)))
                    (is (= :threw (:outcome result)))
                    (is (= :gesso.live.outbox/checked-startup-failed (:error/type (ex-data (:error result)))))
                    (is (= :drained (:rollback/status (ex-data (:error result)))))
                    (is (= expected (:reason (ex-data (ex-cause (:error result))))))
                    (is (= [] (:events result)))
                    (is (zero? @checks))))]
    ;; The alternate seed is a valid constructor, but not the retained one.
    (is (= (:state checked) (:state changed-checked)))
    (is (not= (:initialization-fingerprint checked) (:initialization-fingerprint changed-checked)))
    (refuse! (assoc-in config [:mapped-writer-policy :initializer] changed)
             :initialization-evidence-mismatch)
    (with-open [node (xtn/start-node (:xtdb-config config))]
      (is (= rows (selected-rows node tables))))
    ;; Foreign stores can contain the exact current rows without the required
    ;; guarded transaction history. This is a content test, not store identity.
    (doseq [[mode expected] [[:manifest :manifest-envelope-mismatch]
                             [:initializer :initialization-envelope-mismatch]]]
      (fixture/with-temp-dir
       (fn [dir]
         (let [store {:log [:local {:path (fixture/child-path dir "log")}]
                      :storage [:local {:path (fixture/child-path dir "storage")}]}
               observe (fn [node] {:rows (selected-rows node tables)
                                   :frontier (frontier/query-options! node)
                                   :ledger (set (frontier/q-from! node "SELECT _id, committed, system_time FROM xt.txs"))})
               before (with-open [node (xtn/start-node store)]
                        ;; Supply the independent expected schema, not a
                        ;; legitimate host startup or initialization history.
                        (let [tx (xt/execute-tx node (claim/schema-ops))]
                          (is (= [{:committed true}]
                                 (xt/q node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)]))))
                        (if (= :manifest mode)
                          (xt/execute-tx node [[:put-docs :gesso_publication_manifests
                                               {:xt/id source-id :profile-version 1 :descriptor descriptor}]])
                          (manifest/require-compatible! node source-id descriptor))
                        (if (= :initializer mode)
                          (xt/execute-tx node (conj initializer [:put-docs :gesso_initializations
                                                                 (initialization/marker source-id checked)]))
                          (initialization/initialize! node source-id initializer (:tables checked) checked))
                        (is (= (into {} (map (fn [[k v]] [k (set (map #(dissoc % :xt/system-from) v))])) rows)
                               (into {} (map (fn [[k v]] [k (set (map #(dissoc % :xt/system-from) v))])) (selected-rows node tables))))
                        (observe node))]
           (refuse! (assoc config :xtdb-config store) expected)
           (with-open [node (xtn/start-node store)]
             (is (= before (observe node))))))))))

(defn- check-activation-retry! [failed running]
  (let [{:keys [system node token root rows tables]} failed
        new-node (get-in running [:system :xtdb/connectable])
        new-token (live-xtdb/current-submission-policy-token new-node)
        new-root (get-in running [:installation :initialization-root])]
    (is (not (identical? node new-node)))
    (is (some? new-token))
    (is (not (identical? token new-token)))
    (is (= :open (:phase (live-xtdb/owned-submission-policy-state new-node new-token))))
    (is (= rows (selected-rows new-node tables)))
    (let [fields [:source-id :catalog-fingerprint :case-fingerprint :initialization-fingerprint
                  :manifest-tx-id :initialization-tx-id :system-time]]
      (is (= (select-keys (:observation root) fields) (select-keys new-root fields))))
    (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-observer"}))))
    (is (= :stopped (:status (lifecycle/status (get system managed/handle-key)))))
    (is (nil? (live-xtdb/current-submission-policy-token node)))))

(defn- check-broken-candidate! [options]
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "broken-candidate.js")
           starts (atom 0)]
       (Files/copy (.toPath (io/file (:artifact-path options))) (.toPath (io/file path))
                   (make-array java.nio.file.CopyOption 0))
       (browser-build/record-generated-artifact!
        (browser-entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
       (spit path "/* deliberately altered candidate bytes */" :append true)
       (let [error (with-redefs [host/start! (fn [& _] (swap! starts inc) (throw (ex-info "Unexpected startup" {})))]
                     (try (boot/start! (assoc options :artifact-path path)) nil
                          (catch clojure.lang.ExceptionInfo e (ex-data e))))]
         (is (= :candidate/browser-artifact (:candidate-requirement error)))
         (is (= :generated-artifact-content-mismatch (:error/kind error)))
         (is (zero? @starts))
         (release-event! {:case :broken-artifact :boundary :candidate
                          :report (:candidate-report error) :reason (:error/kind error)
                          :provider-starts @starts}))))))

(defn- check-concurrent-recovery! [node worker post-wire! command attempt submission-mode
                                    committed rows invocations source-fingerprint gate]
  ;; The discovery and projection barriers delay real paths; neither replaces
  ;; the admission, journal read, worker transaction or settlement machinery.
  (let [{:keys [worker-ready worker-release replay-ready replay-release facts]} gate]
    (try
      (when-not (= true (deref worker-ready 20000 ::timeout))
        (throw (ex-info "Worker did not discover pending Claim intents" {})))
      (recovery-store! :capture node *recovery-store-role*)
      (let [pending (live-xtdb/q-from node "SELECT * FROM gesso_live_outbox")
            worker-held? (not (realized? worker-release))
            _ (reset! submission-mode :reconcile)
            response (post-wire! "yes" "helper-1" (protocol/command->wire attempt) true true)]
        (try
          (when-not (= true (deref replay-ready 15000 ::timeout))
            (throw (ex-info "Recovery did not enter replay projection" {})))
          (let [recovery-held? (and (not (.isDone response)) (not (realized? replay-release)))]
            (deliver worker-release true)
            (let [done (await-worker-state! worker #(and (= :idle (:status %))
                                                        (= (count pending) (:total-dispatch-accepted %))))
                  response-pending? (not (.isDone response))
                  _ (deliver replay-release true)
                  reply (.get response 20 java.util.concurrent.TimeUnit/SECONDS)
                  settlement (settlement! {:status (.statusCode reply) :body (.body reply)})
                  observed (coverage/observe-local-processed-retained-clocked-inputs! node)
                  old (mapv :transaction (:clocked-replay-inputs committed)) current (mapv :transaction (:clocked-replay-inputs observed))
                  history (mapv (fn [tx]
                                  (assoc tx :committed (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" (:tx-id tx)])))))
                                (drop (count old) current))
                  sample {:source-fingerprint source-fingerprint :original command :attempt attempt
                          :settlement settlement :before rows :after (selected-rows node lost-response/protected-tables)
                          :pending pending
                          :origin-intents (vec (mapcat (fn [[op table & docs]]
                                                        (when (and (= :put-docs op) (= :gesso_live_outbox table)) docs))
                                                      (:ops (peek old))))
                          :terminal (live-xtdb/q-from node "SELECT * FROM gesso_live_outbox")
                          :history-prefix? (and (= :observed (:status committed) (:status observed))
                                                (= (:clocked-replay-inputs committed) (vec (take (count old) (:clocked-replay-inputs observed)))))
                          :history history :results (get-in done [:last-cycle :results])
                          :invocations (count @invocations)
                          :overlap {:worker-held? worker-held? :recovery-held? recovery-held?
                                    :response-pending-after-worker? response-pending?}}]
              (is (= (concurrent/required-report) (concurrent/compare! sample)))
              (recovery-store! :capture node *recovery-store-role*)
              (reset! facts sample)
              {:command command :recovery-command attempt :settlement settlement}))
          (finally (deliver replay-release true))))
      (finally (deliver worker-release true) (deliver replay-release true)))))

(defn- check-source-owned-boot! [options winner before invocations pending-gate submission-mode response-gate projection-observations]
  (when (and (= :http-reversed *source-owned-claim-compete*) *source-owned-claim-response-loss*)
    (throw (ex-info "Reversed race does not support the response-loss fixture." {})))
  (when *source-owned-claim-release-events* (check-broken-candidate! options))
  (let [root (Files/createTempDirectory "gesso-miswired-claim-" (make-array FileAttribute 0))]
    (try
      (start-with-activation-probe! (assoc options :xtdb-config
                                           {:log [:local {:path (str root "/log")}]
                                            :storage [:local {:path (str root "/storage")}]}) true)
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true)))))
  (let [failed (when *fail-after-claim-installation* (fail-after-claim-installation! options))
        _ (when failed (check-retained-root-substitutions! failed))
        running (start-with-activation-probe! options false)
        system (:system running)
        node (:xtdb/connectable system)
        install (:installation running)
        worker (get system managed/handle-key)
        base (get-in system [host/listener-key :base-url])]
    (try
      (recovery-store! :open node *recovery-store-role*)
      (is (= :idle (:status (await-empty-cycle! worker))))
      (when failed (check-activation-retry! failed running))
      (is (= (:source-fingerprint (requirements/describe! (example-model/model-source)))
             (:source-fingerprint install)))
      (is (= :checked-before-request-admission (:activation install)))
      (is (= :matched-current-owned-generation (:writer install)))
      (is (= :matched-durable-marker (:initializer install)))
      (let [root (:initialization-root install)]
        (is (= :selected-initialization-root (:scope root)))
        (is (= :not-evaluated (:subsequent-history root)))
        (is (= :matched (:manifest-envelope root) (:initialization-envelope root)))
        (is (= :none (:authority root)))
        (is (= :not-issued (:certificate root))))
      (is (= :matched-installed-delegate-and-listener (:handler install)))
      (is (= :matched (get-in install [:effect-bindings :status])))
      (is (= {:scope :selected-claim-provider-config :phase :installed-config
              :status :matched :physical-provider-correspondence :not-established
              :authority :none :certificate :not-issued}
             (get-in install [:effect-bindings :provider-config])))
      (is (= :matched (get-in install [:effect-bindings :deployment-config :status])))
      (is (= :excluded (get-in install [:effect-bindings :deployment-config :generated-publication-rules])))
      (let [rules (get-in install [:effect-bindings :publication-rules])]
        (is (= :matched (:status rules)))
        (is (= :matched-compiled-callbacks (:effective-rules rules)))
        (is (= :matched-synthetic-requirement (:progression rules)))
        (is (= (* 4 (count (:known-topics rules))) (:positive-probes rules)))
        (is (seq (:known-topics rules)))
        (is (= :not-observed (:physical-dispatch rules))))
      (is (= {:scope :selected-claim-worker-root :phase :installed-config
              :status :matched :mismatched #{} :physical-dispatch :not-observed
              :authority :none :certificate :not-issued}
             (get-in install [:effect-bindings :worker-bindings])))
      (is (= :selected-mapped-policy (get-in install [:effect-bindings :initializer-scope])))
      (is (= {:executor :matched :principal :matched :reader :matched :dispatch :matched :initializer :matched}
             (get-in install [:effect-bindings :bindings])))
      (is (= (:source-id options) (:source-id install)))
      (is (= :matched-durable-manifest (:publication install)))
      (is (= :pre-traffic-static-delegate (:asset-observation install)))
      (is (= :none (:authority install)))
      (is (= :not-issued (:certificate install)))
      (when *command-control-facts*
        (swap! *command-control-facts* assoc :source-fingerprint (:source-fingerprint install)
               :before (live-xtdb/q-from node "SELECT * FROM requests")))
      (release-event! {:case :valid :boundary :installation :report install})
      (is (= [before] (live-xtdb/q-from node "SELECT * FROM requests")))
      (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
      (is (= [] (live-xtdb/q-from node "SELECT * FROM request_assignments")))
      (is (= [{:method :post :path "/operations/request/claim" :route-id :request/claim}]
             (mapv #(select-keys % [:method :path :route-id])
                   (get-in install [:operation-summary :request/claim :routes]))))
      (is (identical? (:executor options) (get-in running [:assembly :operation-acquisition-assembly
                                                         :execution-assembly :server :operations :request/claim :execute!])))
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (fn [path principal] (-> (HttpRequest/newBuilder (URI/create (str base path)))
                                               (.timeout (Duration/ofSeconds 30))
                                               (.header "fixture-principal" principal)))
              get! (fn [path principal] (.send client (.build (request path principal)) (HttpResponse$BodyHandlers/ofString)))
              [page-helper _] (race-helpers)
              helper (get! "/claim-observer" page-helper)
              initial (atom [])
              reader (if (#{:late-interest :disconnect-before-publication :refresh} *source-owned-claim-advisory*)
                       (let [original frontier/q-with-basis!]
                         (with-redefs [frontier/q-with-basis!
                                       (fn [ctx query]
                                         (let [result (original ctx query)]
                                           (when (= "/claim-observer" (:uri ctx))
                                             (swap! initial conj result))
                                           result))]
                           (get! "/claim-observer" "reader")))
                       (get! "/claim-observer" "reader"))
              denied (get! "/claim-observer" "other")
              js (.send client (.build (request "/claim-assets/runtime.js" "reader")) (HttpResponse$BodyHandlers/ofByteArray))
              body (.body helper)
              attrs (-> (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" body)
                        (.getBytes StandardCharsets/UTF_8) ByteArrayInputStream. xml/parse :attrs)
              action (edn/read-string (:data-gesso-live-optimistic attrs))
              command (protocol/command (merge (select-keys action [:operation :arguments :observed-basis])
                                         {:command-id (if *source-owned-claim-missing-reload*
                                                       (identity/command-id "boot-missing-command") (:command-id winner))
                                          :execution-id (identity/execution-id "boot-claim")}
                                         (:winner *source-owned-claim-http-identities*)))
              post-wire! (fn [gate principal wire & [async? recovery-only? options]]
                      (let [csrf (get options :csrf "boot-csrf")
                            req (.build (cond-> (-> (request (:hx-post attrs) principal)
                                           (.header "fixture-gate" gate)
                                           (.header "content-type" "application/x-www-form-urlencoded")
                                           (.POST (HttpRequest$BodyPublishers/ofString
                                                    (codec/form-encode {transport/command-parameter (pr-str wire)}))))
                                           (some? csrf) (.header "x-gesso-proving-csrf" csrf)
                                           recovery-only? (.header "x-gesso-recovery-only" "true")))]
                        (if async?
                          (.sendAsync client req (HttpResponse$BodyHandlers/ofString))
                          (.send client req (HttpResponse$BodyHandlers/ofString)))))
              post! (fn [gate principal command & [async?]]
                      (post-wire! gate principal (protocol/command->wire command) async?))
              check-incompatible! (fn [c]
                                    (let [tables #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
                                          rows (selected-rows node tables)
                                          calls @invocations]
                                      ;; Same envelope shape, deliberately unsupported wire versions.
                                      ;; No assertion about an actual historical binary.
                                      (doseq [version ["2" "4"]]
                                        (let [wire (assoc (protocol/command->wire c) :protocol-version version)
                                              refused (post-wire! "yes" "helper-1" wire)]
                                          (is (= 400 (.statusCode refused)))
                                          (is (= "Command request not admitted." (.body refused)))
                                          (is (= "no-store" (.orElse (.firstValue (.headers refused) "cache-control") "")))))
                                      (is (= rows (selected-rows node tables)))
                                      (is (= calls @invocations))))]
          (is (= 200 (.statusCode helper) (.statusCode reader) (.statusCode js)))
          (is (= 403 (.statusCode denied)))
          (is (= "/operations/request/claim" (:hx-post attrs)))
          (is (= :request/claim (:operation action)))
          (is (= {:request-id "r1"} (:arguments action)))
          (is (= "request-list-l1" (:target-id action)))
          (is (not (.contains (.body reader) "id=\"claim-request\"")))
          (is (.contains body "data-gesso-live-acquisition-policy=\"automatic\""))
          (is (not (.contains body "data-gesso-live-refresh=")))
          (is (.contains (.body reader) "data-gesso-live-acquisition-policy=\"explicit-refresh\""))
          (is (.contains (.body reader) "data-gesso-live-refresh=\"request-list-l1\""))
          (is (.contains body "/claim-assets/runtime.js"))
          (is (Arrays/equals ^bytes (.body js) ^bytes (Files/readAllBytes (.toPath (io/file (:artifact-path options))))))
          (is (= (:artifact (:browser-receipt running)) (:artifact install)))
          (is (= (boot-byte-descriptor (.body js)) (:artifact install)))
          (let [assets (into {"/claim-assets/runtime.js" (boot-byte-descriptor (.body js))}
                             (for [[path resource] [["/claim-assets/htmx.js" "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"]
                                                    ["/claim-assets/sse.js" "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"]]
                                   :let [response (.send client (.build (request path "reader")) (HttpResponse$BodyHandlers/ofByteArray))
                                         expected (.getBytes (slurp (io/resource resource)) StandardCharsets/UTF_8)]]
                               (do (is (= 200 (.statusCode response)))
                                   (is (Arrays/equals ^bytes expected ^bytes (.body response)))
                                   (is (.contains body path))
                                   [path (boot-byte-descriptor (.body response))])))]
            (qualification-event! {:case :valid :boundary :served-assets :assets assets
                                   :source-id (:source-id install)
                                   :source-fingerprint (:source-fingerprint install)
                                   :route (:hx-post attrs) :activation (:activation install)
                                   :http-statuses (mapv #(.statusCode %) [helper reader js])
                                   :worker-cycles (:cycles (lifecycle/status worker))}))
          (let [helper-fragment (get! "/fragments/request-list?scope=l1" page-helper)
                reader-fragment (get! "/fragments/request-list?scope=l1" "reader")]
            (is (= 200 (.statusCode helper-fragment) (.statusCode reader-fragment)))
            (is (.contains (.body helper-fragment) "id=\"claim-request\""))
            (is (not (.contains (.body reader-fragment) "id=\"claim-request\""))))
          (when *source-owned-claim-reader-scope-controls*
            (check-installed-reader-scope! client request get! reader system))
          (when *source-owned-claim-browser-observer*
            (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)]
              (is (= :observed (:status sample)))
              (*source-owned-claim-browser-observer* base (:artifact-path options) action)
              (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! node)))
              (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
              (is (= [] (live-xtdb/q-from node "SELECT * FROM request_assignments")))))
          (let [tables #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
                before-denial (when *source-owned-claim-release-events* (selected-rows node tables))
                calls @invocations
                response (post! "no" page-helper command)]
            (is (= 403 (.statusCode response)))
            (when *source-owned-claim-release-events*
              (release-event! {:case :valid :boundary :operation-refusal
                               :http-status (.statusCode response)
                               :before before-denial :after (selected-rows node tables)
                               :calls-before calls :calls-after @invocations})))
          (is (= [] (live-xtdb/q-from node "SELECT * FROM gesso_commands")))
          (is (empty? @invocations))
          (when *source-owned-claim-incompatible-wire* (check-incompatible! command))
          (let [prior (coverage/observe-local-processed-retained-clocked-inputs! node)
                submit-http! (fn [principal c]
                               (let [response (post! "yes" principal c)]
                                 {:command c :http-status (.statusCode response)
                                  :settlement (settlement! {:status (.statusCode response) :body (.body response)})}))]
            (if *source-owned-claim-compete*
              (let [[winning-helper losing-helper] (race-helpers)
                    results (if (#{:http :http-reversed} *source-owned-claim-compete*)
                              (let [other (get! "/claim-observer" losing-helper)
                                    other-action (-> (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" (.body other))
                                                     (.getBytes StandardCharsets/UTF_8) ByteArrayInputStream. xml/parse :attrs
                                                     :data-gesso-live-optimistic edn/read-string)
                                    other-command (protocol/command (merge (select-keys other-action [:operation :arguments :observed-basis])
                                                                      {:command-id (identity/command-id "boot-competitor")
                                                                       :execution-id (identity/execution-id "boot-competitor-execution")}
                                                                      (:loser *source-owned-claim-http-identities*)))
                                    _ (is (= 200 (.statusCode other)))
                                    _ (is (= action other-action))
                                    a (future (submit-http! winning-helper command))]
                                (if (= :loser *source-owned-claim-response-loss*)
                                  (let [pending (post! "yes" "helper-2" other-command true)
                                        tables lost-response/protected-tables
                                        record (resolution/command-record
                                                (resolution/require-binding
                                                 (assoc (select-keys other-command [:command-id :operation :arguments])
                                                        :principal (identity/principal "helper-2")))
                                                {:outcome :request/not-claimable :reason :already-claimed} "t2")
                                        [committed rows]
                                        (cancel-held-claim-response!
                                         pending response-gate
                                         (fn []
                                           (is (= 2 (count @invocations)))
                                           (is (= 2 (count (live-xtdb/q-from node "SELECT * FROM gesso_commands"))))
                                           (is (= [record] (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?" (:xt/id record)])))
                                           (is (= [{:helper "helper-1"}] (live-xtdb/q-from node "SELECT helper FROM request_assignments")))
                                           (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)]
                                             (check-loser-retained-cut! node prior sample)
                                             [sample (selected-rows node tables)])))
                                        winning @a
                                        recovery-command (assoc other-command :execution-id (identity/execution-id "boot-competitor-recovery"))]
                                    (is (= (dissoc other-command :execution-id) (dissoc recovery-command :execution-id)))
                                    (is (not= (:execution-id other-command) (:execution-id recovery-command)))
                                    (let [reloaded (get! "/claim-observer" "helper-2")
                                          _ (is (= 200 (.statusCode reloaded)))
                                          _ (is (.contains (.body reloaded) "data-field=\"status\">claimed<"))
                                          _ (is (.contains (.body reloaded) "data-field=\"helper\">helper-1<"))
                                          _ (is (not (.contains (.body reloaded) "id=\"claim-request\"")))
                                          _ (reset! submission-mode :reconcile)
                                          result (lost-response/recover! node reloaded post-wire! "helper-2"
                                                                         other-command recovery-command
                                                                         {:resolution :rejected :outcome :request/not-claimable} settlement!)
                                          sample (coverage/observe-local-processed-retained-clocked-inputs! node)]
                                      (is (= 200 (:http-status result)))
                                      (is (= rows (selected-rows node tables)))
                                      (is (= committed sample))
                                      (check-loser-retained-cut! node prior sample)
                                      (is (= [record] (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?" (:xt/id record)])))
                                      (is (= 2 (count @invocations)))
                                      [winning (assoc result :command other-command :recovery-command recovery-command)]))
                                  (let [b (future (submit-http! losing-helper other-command))]
                                    [@a @b])))
                              (*source-owned-claim-compete* base (:artifact-path options) action
                                (cond-> {:subscription-count #(-> system :gesso.live/system :source live-source/stats :subscription-count)
                                         :race-invocations #(mapv (comp identity/raw-value :principal) @invocations)
                                         :await-worker-ack! #(await-worker-state! worker (fn [s] (pos? (:total-dispatch-accepted s))))
                                         ;; A selected repeat notification, not a new business write.
                                         :emit-continuity-notice!
                                         (fn []
                                           (let [requirement (progression/requirement (live-xtdb/latest-completed-basis node))]
                                             (live-source/emit! (-> system :gesso.live/system :source)
                                               {:topic :example/request-list :id "l1"
                                                :change/kind :claim-observation/continuity-probe
                                                :progression requirement})
                                             (progression/requirement->wire requirement)))}
                                  (= :loser *source-owned-claim-response-loss*)
                                  (merge (browser-lost-refusal-hooks node prior invocations response-gate submission-mode)))))]
                (check-boot-race! node prior before action invocations results)
                (when *source-owned-claim-replay-observer*
                  (await-worker-state! worker #(and (= :idle (:status %)) (pos? (:total-dispatch-accepted %))))
                  (*source-owned-claim-replay-observer*
                   {:node node :source-fingerprint (:source-fingerprint install)
                    :commands (mapv :command results) :invocations invocations
                    :projections projection-observations :submission-mode submission-mode
                    :post! post! :settlement! settlement!})))
              (let [result (cond
                             *source-owned-claim-retirement*
                             (do (retirement/exercise! running options (post! "yes" "helper-1" command true)
                                                       response-gate invocations get! post! command
                                                       (fn [current-node response]
                                                         (check-boot-claim-correlation!
                                                          current-node prior before action invocations command
                                                          (settlement! {:status (.statusCode response) :body (.body response)}) nil)))
                                 {:rollback-checked? true})
                             *source-owned-claim-missing-reload*
                             (let [tables #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
                                   rows (selected-rows node tables)
                                   check! (fn [c]
                                            (is (= (select-keys action [:operation :arguments :observed-basis])
                                                   (select-keys c [:operation :arguments :observed-basis])))
                                            (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                                                  cut {:invocations @invocations
                                                       :requests (live-xtdb/q-from node "SELECT * FROM requests")
                                                       :assignments (live-xtdb/q-from node "SELECT * FROM request_assignments")
                                                       :journals (live-xtdb/q-from node "SELECT * FROM gesso_commands")
                                                       :history-statuses [(:status prior) (:status sample)]
                                                       :history-unchanged? (= prior sample)
                                                       :rows-unchanged? (= rows (selected-rows node tables))}]
                                              (is (= [] (:invocations cut) (:assignments cut) (:journals cut)))
                                              (is (= [before] (:requests cut)))
                                              (is (= [:observed :observed] (:history-statuses cut)))
                                              (is (:history-unchanged? cut))
                                              (is (:rows-unchanged? cut))
                                              cut))
                                   mode! #(reset! submission-mode :reconcile)
                                   result (if (= :http *source-owned-claim-missing-reload*)
                                            (let [pre (check! command)
                                                  _ (mode!)
                                                  attempt (assoc command :execution-id (identity/execution-id "missing-recovery"))
                                                  response (post-wire! "yes" "helper-1" (protocol/command->wire attempt) false true)]
                                              (is (= 403 (.statusCode response)))
                                              (is (= "Command request not admitted." (.body response)))
                                              (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") "")))
                                              {:command command :recovery-command attempt :server-before pre})
                                            (*source-owned-claim-missing-reload* base (:artifact-path options) action check! (constantly nil) mode!))
                                   after (check! (:command result))]
                               (is (= (:server-before result) after))
                               (when *unresolved-reload-facts*
                                 (reset! *unresolved-reload-facts* (assoc result :server-after after)))
                               {:unresolved-reload-checked? true})
                             *source-owned-claim-unresolved-reload*
                             (let [{:keys [projected release]} response-gate
                                   checked (atom 0)
                                   check-committed! (fn [c]
                                                      (when-not (= true (deref projected 20000 ::timeout))
                                                        (throw (ex-info "Claim did not reach the response barrier." {})))
                                                      (is (not (realized? release)))
                                                      (let [cut (check-boot-unresolved-cut! node prior before action invocations c)]
                                                        (swap! checked inc)
                                                        cut))
                                   release! #(deliver release true)
                                   recover-mode! #(reset! submission-mode :reconcile)
                                   successor* (atom nil)
                                   restart! (fn []
                                              (when @successor* (throw (ex-info "Repeated browser generation change." {})))
                                              (reset! successor* (generation/replace-owner! running options)))
                                   attempt (assoc command :execution-id (identity/execution-id "boot-unresolved-recovery"))
                                   recover! (fn [gate c] (post-wire! gate "helper-1" (protocol/command->wire c) false true))
                                   assert-refused! (fn [response]
                                                     (is (= 403 (.statusCode response)))
                                                     (is (= "Command request not admitted." (.body response)))
                                                     (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") ""))))
                                   ;; Independent no-record and disallowed-mode controls before
                                   ;; original submission. No synthetic settlement on either.
                                   _ (let [tables #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
                                           rows (selected-rows node tables)]
                                       (assert-refused! (recover! "yes" attempt))
                                       (recover-mode!)
                                       (assert-refused! (recover! "yes" attempt))
                                       (is (= rows (selected-rows node tables)))
                                       (is (= prior (coverage/observe-local-processed-retained-clocked-inputs! node)))
                                       (is (empty? @invocations))
                                       (reset! submission-mode :submit))
                                   result (try
                                            (if (= :http *source-owned-claim-unresolved-reload*)
                                              ;; Exercise the independent server checks without
                                              ;; giving an HTTP client browser-observation credit.
                                              (let [pending (post! "yes" "helper-1" command true)
                                                    cut (check-committed! command)]
                                                (is (not (.isDone pending)))
                                                (is (.cancel pending true))
                                                (when *source-owned-claim-compatible-generation*
                                                  (release!)
                                                  (restart!))
                                                (let [reloaded (get! "/claim-observer" "helper-1")
                                                      control (re-find #"<button\b[^>]*id=\"claim-recover\"[^>]*>.*?</button>" (.body reloaded))
                                                      csrf (some-> control (.getBytes StandardCharsets/UTF_8)
                                                                   ByteArrayInputStream. xml/parse :attrs :data-csrf)
                                                      post-recovery! (fn [gate principal token c]
                                                                       (post-wire! gate principal (protocol/command->wire c)
                                                                                   false true {:csrf token}))
                                                      expected-projection {:command-id (:command-id command)
                                                                           :execution-id (:execution-id command)
                                                                           :status :incorporated
                                                                           :outcome {:outcome :request/claimed :helper "helper-1"}}]
                                                  (is (= 200 (.statusCode reloaded)))
                                                  (is (.contains (.body reloaded) "data-field=\"status\">claimed<"))
                                                  (is (.contains (.body reloaded) "id=\"claim-recovery-status\""))
                                                  (is (and (string? csrf) (not (str/blank? csrf))))
                                                  (release!)
                                                  (recover-mode!)
                                                  (is (= [expected-projection] @projection-observations))
                                                  (let [projections @projection-observations]
                                                    (assert-refused! (post-recovery! "no" "helper-1" csrf attempt))
                                                    (assert-refused! (post-recovery! "yes" "helper-1" nil attempt))
                                                    (assert-refused! (post-recovery! "yes" "helper-1" (str csrf "-wrong") attempt))
                                                    (assert-refused! (post-recovery! "yes" "helper-2" csrf attempt))
                                                    (assert-refused! (post-recovery! "yes" "helper-1" csrf
                                                                       (assoc attempt :command-id (identity/command-id "unknown-after-reload"))))
                                                    (assert-refused! (post-recovery! "yes" "helper-1" csrf
                                                                       (assoc attempt :arguments {:request-id "r2"})))
                                                    (is (= projections @projection-observations)))
                                                  (let [response (post-recovery! "yes" "helper-1" csrf attempt)]
                                                    (is (= [expected-projection
                                                            (assoc expected-projection :status :replay :execution-id (:execution-id attempt))]
                                                           @projection-observations))
                                                    (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") "")))
                                                    (is (= "none" (.orElse (.firstValue (.headers response) "HX-Reswap") "")))
                                                    {:command command :recovery-command attempt :server-before cut
                                                     :settlement (settlement! {:status (.statusCode response) :body (.body response)})})))
                                              (apply *source-owned-claim-unresolved-reload*
                                                     base (:artifact-path options) action check-committed! release! recover-mode!
                                                     (when *source-owned-claim-compatible-generation* [restart!])))
                                            (catch Throwable error
                                              (when-let [successor @successor*]
                                                (try (boot/stop! successor) (catch Throwable cleanup (.addSuppressed error cleanup))))
                                              (throw error))
                                            (finally (release!)))]
                               (try
                                 (is (= 1 @checked))
                                 (when *source-owned-claim-compatible-generation* (is (some? @successor*)))
                                 (let [{original :command recovery :recovery-command settled :settlement} result]
                                   (is (= (dissoc original :execution-id) (dissoc recovery :execution-id)))
                                   (is (not= (:execution-id original) (:execution-id recovery)))
                                   (is (= (:command-id recovery) (:command-id settled)))
                                   (is (= (:execution-id recovery) (:execution-id settled)))
                                   (is (= :already-incorporated (:resolution settled)))
                                   (is (= :request/claimed (:outcome settled))))
                                 (let [current-node (if-let [successor @successor*]
                                                      (get-in successor [:system :xtdb/connectable]) node)
                                       after (check-boot-unresolved-cut! current-node prior before action invocations (:command result))]
                                   (is (= (:server-before result) after))
                                   (when *unresolved-reload-facts*
                                     (reset! *unresolved-reload-facts* (assoc result :server-after after))))
                                 (assoc result :unresolved-reload-checked? true)
                                 (finally (when-let [successor @successor*] (boot/stop! successor)))))
                             *source-owned-claim-response-loss*
                             (let [original-wire (protocol/command->wire command)
                                   pending (post-wire! "yes" "helper-1" original-wire true)
                                   [committed rows]
                                   (cancel-held-claim-response!
                                    pending response-gate
                                    (fn []
                                      (is (= 1 (count @invocations)))
                                      (is (= 1 (count (live-xtdb/q-from node "SELECT * FROM request_assignments"))))
                                      (is (= 1 (count (live-xtdb/q-from node "SELECT * FROM gesso_commands"))))
                                      ;; The response barrier holds HTTP settlement, not the
                                      ;; outbox worker or the asynchronous source frontier.
                                      ;; Reacquire complete history on transient movement only.
                                      (let [committed (observe-race-history!
                                                       #(coverage/observe-local-processed-retained-clocked-inputs! node)
                                                       50 #(Thread/sleep 100))
                                            rows (selected-rows node lost-response/protected-tables)]
                                        (is (= :observed (:status committed))
                                            (pr-str (select-keys committed [:status :reason])))
                                        [committed rows])))
                                   recovery-command (assoc command :execution-id (identity/execution-id "boot-claim-recovery"))]
                               (is (not= (:execution-id command) (:execution-id recovery-command)))
                               (cond
                                 *concurrent-recovery*
                                 (check-concurrent-recovery! node worker post-wire! command recovery-command
                                   submission-mode committed rows invocations (:source-fingerprint install) *concurrent-recovery*)
                                 *source-owned-claim-revoked-recovery*
                                 (let [{:keys [revoked disclosures]} (:fixture-command-policy options)
                                       principal (identity/principal "helper-1")
                                       tables #{:requests :request_assignments :gesso_commands :gesso_transition_evidence}
                                       _ (await-worker-state! worker #(and (= :idle (:status %))
                                                                           (pos? (:total-dispatch-accepted %))))
                                       cut (check-boot-unresolved-cut! node prior before action invocations command)
                                       history (coverage/observe-local-processed-retained-clocked-inputs! node)
                                       rows (selected-rows node tables)
                                       record (first (:journals cut))
                                       binding (:gesso.command/binding record)
                                       projections @projection-observations
                                       disclosures-before @disclosures
                                       recover! #(post-wire! "yes" "helper-1" (protocol/command->wire recovery-command) false true)
                                       unchanged! (fn []
                                                    (is (= :observed (:status history)))
                                                    (is (= history (coverage/observe-local-processed-retained-clocked-inputs! node)))
                                                    (is (= rows (selected-rows node tables)))
                                                    (is (= (:invocations cut) @invocations)))]
                                   (is (= (dissoc command :execution-id) (dissoc recovery-command :execution-id)))
                                   (is (= principal (:principal binding)))
                                   (is (empty? @revoked))
                                   (reset! submission-mode :reconcile)
                                   (swap! revoked conj principal)
                                   (try
                                     ;; A valid request gate and original binding reach the
                                     ;; current disclosure policy, rather than failing CSRF.
                                     (let [denied (recover!)]
                                       (is (= 403 (.statusCode denied)))
                                       (is (= "Command request not admitted." (.body denied)))
                                       (is (= "no-store" (.orElse (.firstValue (.headers denied) "cache-control") ""))))
                                     (is (= (conj disclosures-before {:requested binding :record record :allowed? false}) @disclosures))
                                     (is (= projections @projection-observations))
                                     (unchanged!)
                                     (finally (swap! revoked disj principal)))
                                   ;; Restoration is an independent positive control.
                                   ;; Authorize the retained outcome both before and after
                                   ;; projection; a denied replay never reaches projection.
                                   (let [response (recover!)
                                         settled (settlement! {:status (.statusCode response) :body (.body response)})]
                                     (is (= 200 (.statusCode response)))
                                     (is (= (conj disclosures-before {:requested binding :record record :allowed? false}
                                                                     {:requested binding :record record :allowed? true}
                                                                     {:requested binding :record record :allowed? true}) @disclosures))
                                     (is (= (conj projections {:command-id (:command-id command)
                                                               :execution-id (:execution-id recovery-command)
                                                               :status :replay :outcome (:gesso.command/outcome record)})
                                            @projection-observations))
                                     (unchanged!)
                                     {:command command :recovery-command recovery-command :settlement settled}))
                                 *source-owned-claim-compatible-generation*
                                 (do (generation/exercise! running options (:hx-post attrs) (protocol/command->wire command)
                                       recovery-command invocations submission-mode
                                       (fn [restored-node response retained]
                                         (check-boot-claim-correlation! restored-node prior before action invocations
                                                                       command (settlement! response) recovery-command retained)))
                                     {:rollback-checked? true})
                                 *source-owned-claim-rollback*
                                 (do (rollback/exercise! running options original-wire
                                       recovery-command invocations submission-mode
                                       (fn [restored-node response retained attempt]
                                         (check-boot-claim-correlation! restored-node prior before action invocations
                                                                       command (settlement! response) attempt retained)))
                                     {:rollback-checked? true})
                                 :else
                                 (do
                                   (when *source-owned-claim-incompatible-wire*
                                     (check-incompatible! recovery-command))
                                   (let [reloaded (get! "/claim-observer" "helper-1")
                                         _ (is (= 200 (.statusCode reloaded)))
                                         _ (is (.contains (.body reloaded) "data-field=\"status\">claimed<"))
                                         _ (is (.contains (.body reloaded) "data-field=\"helper\">helper-1<"))
                                         _ (is (not (.contains (.body reloaded) "id=\"claim-request\"")))
                                         _ (reset! submission-mode :reconcile)
                                         result (lost-response/recover! node reloaded post-wire! "helper-1"
                                                                        command recovery-command
                                                                        {:resolution :already-incorporated :outcome :request/claimed} settlement!)
                                         denied-status (:unauthorized-status result)
                                         same-rows? (= rows (selected-rows node lost-response/protected-tables))
                                         same-history? (= committed (coverage/observe-local-processed-retained-clocked-inputs! node))
                                         invocation-count (count @invocations)]
                                     (is (= 403 denied-status))
                                     (is same-rows?)
                                     (is same-history?)
                                     (is (= 1 invocation-count))
                                     (when *command-control-facts*
                                       (recovery-store! :capture node *recovery-store-role*)
                                       (swap! *command-control-facts* assoc
                                              :http-statuses [(:http-status result)]
                                              :recovery-command (select-keys recovery-command [:command-id :execution-id :operation :arguments])
                                              :recovery-cut {:same-rows? same-rows? :same-history? same-history?
                                                             :invocation-count invocation-count :unauthorized-status denied-status}))
                                     (dissoc result :unauthorized-status)))))
                             *source-owned-claim-pending*
                             (let [{:keys [prepared release]} pending-gate
                                   checked (atom 0)
                                   check-held! (fn []
                                                 (await-pending-preparation! prepared)
                                                 (let [held {:unreleased? (not (realized? release))
                                                             :invocation-count (count @invocations)
                                                             :history-unchanged? (= prior (coverage/observe-local-processed-retained-clocked-inputs! node))
                                                             :requests (live-xtdb/q-from node "SELECT * FROM requests")
                                                             :assignments (live-xtdb/q-from node "SELECT * FROM request_assignments")
                                                             :commands (live-xtdb/q-from node "SELECT * FROM gesso_commands")}]
                                                   (is (:unreleased? held))
                                                   (is (= 1 (:invocation-count held)))
                                                   (is (:history-unchanged? held))
                                                   (is (= [before] (:requests held)))
                                                   (is (= [] (:assignments held)))
                                                   (is (= [] (:commands held)))
                                                   (swap! checked inc)
                                                   held))
                                   release! #(deliver release true)
                                   result (try
                                            (if (= :http *source-owned-claim-pending*)
                                              (let [pending (future (submit-http! "helper-1" command))]
                                                (try
                                                  (check-held!)
                                                  (is (not (realized? pending)))
                                                  (finally (release!)))
                                                (let [settled (deref pending 20000 ::timeout)]
                                                  (when (= ::timeout settled)
                                                    (throw (ex-info "Held Claim did not settle after release." {})))
                                                  settled))
                                              (*source-owned-claim-pending* base (:artifact-path options) action check-held! release!))
                                            (finally (release!)))]
                               (is (= 1 @checked))
                               result)
                             (#{:late-interest :disconnect-before-publication} *source-owned-claim-advisory*)
                             (do (is (= 1 (count @initial)))
                                 (check-late-reader-interest! client request get! reader (first @initial)
                                                              system worker command submit-http! (:source-fingerprint install)))
                             *source-owned-claim-advisory*
                             (check-reader-advisory! client request get! reader @initial system worker command submit-http!
                                                     (:fixture-reader-revoked? options) (:source-fingerprint install))
                             *source-owned-claim-browser-submit*
                             (*source-owned-claim-browser-submit* base (:artifact-path options) action)
                             :else (submit-http! "helper-1" command))]
                (when-not (or (:rollback-checked? result) (:unresolved-reload-checked? result))
                  (check-boot-claim-correlation! node prior before action invocations (:command result) (:settlement result) (:recovery-command result))
                  (when *source-owned-claim-release-events*
                    (release-event! {:case :valid :boundary :operation-commit
                                     :command (:command result) :settlement (:settlement result)
                                     :http-status (:http-status result)
                                     :request-before before
                                     :requests (live-xtdb/q-from node "SELECT * FROM requests")
                                     :assignments (live-xtdb/q-from node "SELECT * FROM request_assignments")
                                     :commands (live-xtdb/q-from node "SELECT * FROM gesso_commands")
                                     :invocations @invocations}))))))))
      (finally (boot/stop! running)))
    (is (= 503 (:status ((:biff.ring/handler system) {:uri "/"}))))
    (let [snapshot (lifecycle/status worker)]
      (is (= (if rollback/*late-effect* :failed :stopped) (:status snapshot)))
      (Thread/sleep 50)
      (is (= snapshot (lifecycle/status worker))))))

(defn check-assembled-recovery! [interleaved? successor? & [invocation-only? response-loss? exact-replay? binding-conflict? revoked-recovery? persistent-recovery? boot-artifact]]
  (let [root (Files/createTempDirectory "gesso-claim-recovery-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        source-id "assembled-recovery"
        before {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0" :request/location-id "l1"}
        after (assoc before :status :claimed :revision 1 :updated-at "t1")
        member (fn [helper] {:xt/id helper :active true :revision 0 :created-at "t0" :updated-at "t0"})
        assignment (fn [helper] {:xt/id "primary-r1" :request-id "r1" :helper helper :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"})
        version {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at}
        binding (fn [helper id] {:command-id (identity/command-id id) :principal (identity/principal helper)
                                 :operation :request/claim :arguments {:request-id "r1"}})
        winner (binding "helper-1" "claim-1") loser (binding "helper-2" "claim-2")
        accepted (fn [helper] {:outcome :request/claimed :helper helper})
        refused {:outcome :request/not-claimable :reason :already-claimed}
        seed [[:put-docs :requests before] [:put-docs :memberships (member "helper-1") (member "helper-2")]]
        tables #{:gesso_initializations :gesso_publication_manifests :requests :request_assignments :memberships :gesso_commands :gesso_transition_evidence :gesso_live_outbox}
        writes #{:requests :request_assignments :gesso_commands}
        targets #{[:requests "r1"] [:request_assignments "primary-r1"]}
        updates #{[:requests "r1" :status :open] [:requests "r1" :revision 0] [:requests "r1" :updated-at "t0"]}
        operations #{[:requests "r1" :claim] [:request_assignments "primary-r1" :create]}
        refusal-guards #{[:requests "r1" :status :claimed] [:requests "r1" :revision 1] [:requests "r1" :updated-at "t1"]}
        snapshots (atom {}) recovered (atom 0)
        handler* (atom nil) winner-response (atom nil)
        submission-mode (atom :submit) construction-count (atom 0)
        boot-invocations (atom [])
        reader-revoked? (atom false)
        boot-race? (and boot-artifact *source-owned-claim-compete*)
        [race-winner race-loser] (race-helpers)
        replay-observer? (boolean *source-owned-claim-replay-observer*)
        boot-unresolved? (boolean (and boot-artifact *source-owned-claim-unresolved-reload*))
        pending-gate (when (and boot-artifact *source-owned-claim-pending*)
                       {:prepared (promise) :release (promise)})
        concurrent-gate *concurrent-recovery*
        response-gate (when (and boot-artifact (or *source-owned-claim-response-loss*
                                                   *source-owned-claim-unresolved-reload*))
                        {:projected (promise) :release (promise)
                         :outcome (if (= :loser *source-owned-claim-response-loss*) refused (accepted "helper-1"))})
        loser-prepared (promise) winner-projected (promise)
        await-race! (fn [p] (when-not (= true (deref p 15000 ::timeout))
                               (throw (ex-info "Selected Claim race barrier timed out" {}))))
        projection-observations (atom [])
        disclosure-observations (atom [])
        boot-revocation? (boolean *source-owned-claim-revoked-recovery*)
        revoked-principals (atom #{})
        worker* (atom nil) host* (atom nil) gap* (atom nil) restart* (atom nil)
        request! (fn [b allowed? & [execution-id]]
                   (@handler* {:request-method :post :uri "/operations/request/claim"
                               :headers {"content-type" "application/x-www-form-urlencoded"
                                         "fixture-principal" (identity/raw-value (:principal b))
                                         "fixture-gate" (if allowed? "yes" "no")}
                               :body (codec/form-encode
                                      {transport/command-parameter
                                       (pr-str (protocol/command->wire
                                                (protocol/command (assoc (dissoc b :principal)
                                                                   :execution-id (or execution-id (identity/execution-id (str "e-" (resolution/record-id b))))
                                                                   :observed-basis fixture/rendered-basis))))})}))
        policy-events (atom [])
        policy-maintenance (atom [])
        actor #(identity/raw-value (:principal %))
        mapped-source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admit (induction/build-inductive-mapped-admission! mapped-source)
        catalog (induction/describe-mapped-admission admit)
        prepare! (fn [invocation branch]
                   (let [snapshot (claim/snapshot-at-frontier! (:ctx invocation))
                         id (claim/alternative-id (actor invocation) branch)]
                     (admit :prepare! id (select-keys invocation [:command-id :principal :operation :arguments]) snapshot {})
                     (swap! snapshots assoc id snapshot)))
        refusal-contract {:construction-contract {:required-guard-tables #{:requests} :allowed-guard-tables #{:requests}
                                                  :required-write-tables #{:gesso_commands} :allowed-write-tables #{:gesso_commands}}
                          :target-contract! (fn [& _] {:required-guard-targets #{[:requests "r1"]} :allowed-guard-targets #{[:requests "r1"]}
                                                       :required-write-targets #{} :allowed-write-targets #{}})
                          :predicate-contract! (fn [& _] {:required-guard-checks refusal-guards :allowed-guard-checks refusal-guards
                                                          :required-update-checks #{} :allowed-update-checks #{}})
                          :command-operation-contract! (fn [& _] {:required-command-operations #{} :allowed-command-operations #{}})
                          :post-state-contract! (fn [& _] {:required-post-state-values #{} :allowed-post-state-values #{}})
                          :outcome-contract! (fn [& _] {:expected-outcome refused})}
        opts {:operation :request/claim :submission-mode! (fn [_] @submission-mode) :mapped-admission admit
              :single-command-per-principal? true
              :may-disclose? (if (or binding-conflict? revoked-recovery? boot-revocation?)
                               (fn [b record]
                                 (let [allowed? (and (= (:principal b) (get-in record [:gesso.command/binding :principal]))
                                                     (not (contains? @revoked-principals (:principal b))))]
                                   (swap! disclosure-observations conj {:requested b :record record :allowed? allowed?})
                                   allowed?))
                               (constantly true))
              :construction-contract {:required-guard-tables #{:memberships} :allowed-guard-tables #{:memberships}
                                      :required-write-tables writes :allowed-write-tables writes}
              :target-contract! (fn [_ b] (let [g #{[:memberships (actor b)]}]
                                            {:required-guard-targets g :allowed-guard-targets g :required-write-targets targets :allowed-write-targets targets}))
              :predicate-contract! (fn [_ b] (let [h (actor b) g #{[:memberships h :active true] [:memberships h :revision 0] [:memberships h :updated-at "t0"]}]
                                               {:required-guard-checks g :allowed-guard-checks g :required-update-checks updates :allowed-update-checks updates}))
              :command-operation-contract! (fn [& _] {:required-command-operations operations :allowed-command-operations operations})
              :post-state-contract! (fn [_ b] (let [v (into #{} (mapcat (fn [[table row]] (map (fn [[k v]] [table (:xt/id row) k v]) row)))
                                                               [[:requests after] [:request_assignments (assignment (actor b))]])]
                                                {:required-post-state-values v :allowed-post-state-values v}))
              :outcome-contract! (fn [_ b] {:expected-outcome (accepted (actor b))})
              :project! (boot/build-settlement-projector!
                         (fn [{:keys [command-id execution-id]} result]
                           (when (or replay-observer? response-loss? exact-replay? binding-conflict? revoked-recovery? persistent-recovery? boot-revocation? boot-unresolved?)
                             (swap! projection-observations conj {:command-id command-id :execution-id execution-id
                                                                  :status (:status result) :outcome (:outcome result)}))
                           (when (and response-gate (= :incorporated (:status result))
                                      (= (:outcome response-gate) (:outcome result)))
                             (deliver (:projected response-gate) true)
                             (when-not (= true (deref (:release response-gate) 30000 ::timeout))
                               (throw (ex-info "Committed Claim response barrier timed out." {}))))
                           (when (and concurrent-gate (= :replay (:status result)))
                             (deliver (:replay-ready concurrent-gate) true)
                             (when-not (= true (deref (:replay-release concurrent-gate) 25000 ::timeout))
                               (throw (ex-info "Concurrent recovery projection timed out" {}))))
                           (when (and boot-race? (= (accepted race-winner) (:outcome result)))
                             (deliver winner-projected true))))}
        construct (fn [invocation]
                    (when boot-artifact
                      (swap! boot-invocations conj (select-keys invocation [:command-id :execution-id :principal :operation :arguments :observed-basis])))
                    (swap! construction-count inc)
                    (let [helper (actor invocation)]
                      (prepare! invocation :accept)
                      {:spec {:purpose :gesso.live/refresh}
                       :model-plan {:guards [(command/guard :memberships (member helper) (assoc version :compare-keys [:revision :updated-at :active]))]
                                    :commands [(command/update-command :requests :claim before after (assoc version :compare-keys [:revision :updated-at :status]))
                                               (command/create :request_assignments (assignment helper) version)]}
                       :outcome (accepted helper) :now "t1"}))
        outcome-declarations (into {} (for [helper (keys claim/helpers) branch [:accept :refuse]]
                                         [(claim/alternative-id helper branch)
                                          {:arguments {:request-id "r1"}
                                           :outcome (if (= :accept branch) (accepted helper) refused)}]))
        cases {["helper-1" :request/claim {:request-id "r1"} (accepted "helper-1")] :accepted
               ["helper-2" :request/claim {:request-id "r1"} (accepted "helper-2")] :accepted
               ["helper-2" :request/claim {:request-id "r1"} refused] :rejected
               ["helper-1" :request/claim {:request-id "r1"} refused] :rejected}
        recovery-steps (fn [history]
                         (mapv (fn [[idx b branch outcome now]]
                                 (let [id (claim/alternative-id (actor b) branch)
                                       source (claim/source (actor b) branch)
                                       {:keys [document-rows records]} (get @snapshots id)
                                       journal (vec (vals records))
                                       prefix-count (count (frame/formatted-prestate-assertions!
                                                            (plan/check-target-mapping! source claim/target-map)
                                                            document-rows journal))]
                                   {:original source :targets claim/target-map :docs document-rows :journal journal
                                    :expectation (nth history idx) :prefix-count prefix-count
                                    :spec {:alternative id :inputs {} :effects (get claim/document-effects id)
                                           :binding b :outcome outcome :now now :outcome-cases cases}
                                    :context (assoc (select-keys catalog [:catalog-fingerprint :induction-fingerprint])
                                                    :selectors (get-in catalog [:input-derivations id]))
                                    :source-id source-id :declarations (:publication-derivations catalog)
                                    :residual-declarations (:residual-assertion-derivations catalog)}))
                               [[2 winner :accept (accepted "helper-1") "t1"]
                                [(if interleaved? 7 3) loser :accept (accepted "helper-2") "t1"]
                                [(if interleaved? 8 4) loser :refuse refused "t2"]]))
        executor (publication/build-executor
                  (assoc opts :abort-contract refusal-contract
                         :construct! (fn [invocation]
                                       (let [candidate (construct invocation)]
                                         ;; Hold after preparation but before any submission.
                                         (when pending-gate
                                           (deliver (:prepared pending-gate) true)
                                           (when-not (= true (deref (:release pending-gate) 20000 ::timeout))
                                             (throw (ex-info "Held Claim release timed out." {}))))
                                         (when boot-race?
                                           (if (= race-loser (actor invocation))
                                             (do (deliver loser-prepared true) (await-race! winner-projected))
                                             (await-race! loser-prepared)))
                                         (when (and (not boot-race?) (= "helper-2" (actor invocation)))
                                           (if response-loss?
                                             ;; The server completes its installed Ring invocation.
                                             ;; Drop the response before the simulated caller can
                                             ;; read a settlement; keep only a server-side status check.
                                             (let [response (request! winner true)]
                                               (is (= 200 (:status response)))
                                               (reset! winner-response :response-lost))
                                             (reset! winner-response (request! winner true)))
                                           (when interleaved?
                                             (let [ctx (:ctx invocation)
                                                   protected (disj tables :gesso_live_outbox)
                                                   prior (selected-rows (:xtdb/connectable ctx) protected)
                                                   pending (live-xtdb/q-from ctx "SELECT * FROM gesso_live_outbox")
                                                   worker-capture (host/capture-worker-outcomes!
                                                                   @host* 16
                                                                   #(if successor?
                                                                      (recover-between-intents! @host* @worker*)
                                                                      {:done (await-maintenance-cycle! @worker*)}))
                                                   {:keys [done successor]} (:result worker-capture)]
                                               (reset! gap* {:before prior
                                                             :after (selected-rows (:xtdb/connectable ctx) protected)
                                                             :pending pending :done done :successor successor :worker-capture worker-capture}))))
                                         candidate))
                         :construct-after-abort! (fn [invocation]
                                                   (swap! recovered inc)
                                                   (prepare! invocation :refuse)
                                                   {:spec nil :model-plan {:guards [(command/guard :requests after (assoc version :compare-keys [:revision :updated-at :status]))]}
                                                    :outcome refused :now "t2"})))
        operation (fixture/trusted-operation :request/claim {:published-change-topics #{:request :request-assignment} :execute! executor})
        assembled-operations {:request/claim operation}
        surface [:main (fixture/rendered-operation-button (fixture/render-context assembled-operations) :request/claim "/operations/request/claim")]
        principal-fn (fn [ctx] (let [h (get-in ctx [:headers "fixture-principal"])]
                                 (when (#{"helper-1" "helper-2"} h) (identity/principal h))))
        host-config {:xtdb-config config :source-id source-id :rules-context {} :live-options {}
                     :worker-options {:worker-id "assembled-recovery" :poll-ms 60000}
                     :worker-authority {:deployment-id :fixture/deployment :acceptance :trust-open-premises
                                        :premise-ids #{:reference-worker-authority/worker-identity
                                                       :reference-worker-authority/source-acceptance}}
                     :storage-trust {:deployment-id :fixture/deployment :acceptance :trust-open-premises
                                     :policy {:comparison-id :fixture/recovery :relation :authorized-historical-lineage
                                              :identity-policy :fixture/custody :origin-boundary :fixture/origin
                                              :acquisition-boundary :fixture/acquisition :identity-boundary :fixture/controller}}
                     :writer-isolation {:deployment-id :fixture/deployment :database-id :fixture/database
                                        :isolation-boundary :fixture/boundary :acceptance :trust-open-premises
                                        :premise-ids #{::isolation/database-owner-binding ::isolation/in-process-writer-exclusion
                                                       ::isolation/external-writer-exclusion ::isolation/storage-and-log-writer-exclusion
                                                       ::isolation/lifecycle-isolation}}
                     :provider-trust {:provider provider-contract/reviewed-provider :acceptance :trust-open-premises
                                      :premise-ids #{::provider-contract/decoded-assertions ::provider-contract/ordered-transaction-basis
                                                     ::provider-contract/put-replacement ::provider-contract/commit-abort
                                                     ::provider-contract/worker-clock ::provider-contract/pinned-read
                                                     ::provider-contract/retained-history ::provider-contract/valid-time-boundaries}}
                     :assembled-operations (cond-> {:authorize-request? #(and (= "yes" (get-in % [:headers "fixture-gate"])) (some? (principal-fn %)))}
                                             interleaved? (assoc :authority-policy {:deployment-id :fixture/deployment
                                                                                  :request-gate-policy :fixture/request-gate
                                                                                  :principal-session-policy :fixture/principal-session}
                                                                 :authority-acceptance {:acceptance :trust-open-premises
                                                                                        :premise-ids #{:reference-command-authority/request-gate
                                                                                                       :reference-command-authority/principal-session}}))
                     :assembled-publication (assoc mapping :model-entity-topics {:requests #{:request} :request_assignments #{:request-assignment}}
                                                   :require-derived-model? true :operation-model-entities {:request/claim #{:requests :request_assignments}})
                     :mapped-writer-policy {:admission admit :initializer seed
                                            :observe! (fn [event]
                                                        (swap! policy-events conj (:kind event))
                                                        (when (= :worker (:kind event))
                                                          (swap! policy-maintenance conj event)))}}]
    (try
      (if boot-artifact
        (check-source-owned-boot!
         {:artifact-path boot-artifact :executor executor :principal-fn principal-fn
          :fixture-reader-revoked? reader-revoked?
          :fixture-command-policy {:revoked revoked-principals :disclosures disclosure-observations}
          :may-read? (fn [ctx]
                       (let [principal (get-in ctx [:headers "fixture-principal"])]
                         (and (contains? #{"helper-1" "helper-2" "reader"} principal)
                              (not (and (= "reader" principal) @reader-revoked?)))))
          :may-claim? (comp some? principal-fn) :csrf-for (constantly "boot-csrf")
          :authorize-request? #(and (= "boot-csrf" (get-in % [:headers "x-gesso-proving-csrf"]))
                                    ((get-in host-config [:assembled-operations :authorize-request?]) %))
          :mapped-source mapped-source :admission admit :initializer seed :xtdb-config config
          :source-id source-id :worker-options (cond-> (:worker-options host-config)
                                               (or *source-owned-claim-advisory* replay-observer? concurrent-gate) (assoc :poll-ms 5000)
                                               rollback/*late-effect* (assoc :poll-ms 5000 :lease-millis 5000))
          :observe! (get-in host-config [:mapped-writer-policy :observe!])} winner before boot-invocations pending-gate submission-mode response-gate projection-observations)
        (fixture/with-surfaced-application
        {:operations assembled-operations :route-capabilities (fixture/route-capabilities assembled-operations)
         :rendered-surfaces {:board surface} :principal-fn principal-fn}
        (fn [{:keys [assembly report]}]
          (when-not assembly (throw (ex-info "Fixture assembly failed" {:report report})))
          (let [started (host/start! assembly (fn [_] (g/html-response surface)) host-config)
                node (:xtdb/connectable started)
                worker (get started managed/handle-key)
                authority-binding (when interleaved? (host/read-command-authority-binding! started))
                expected-route (cond-> {:route-id :request/claim :path "/operations/request/claim"
                                        :method :post :operation :request/claim :required-transport :htmx
                                        :uri "/operations/request/claim" :path-arguments {}
                                        :request-gate :locally-accepted :evidence :matched-canonical-htmx-handoff}
                                 authority-binding (assoc :authority-binding authority-binding))]
            (try
              (recovery-store! :open node *recovery-store-role*)
              (reset! handler* (:biff.ring/handler started))
              (reset! worker* worker)
              (reset! host* started)
              (is (= :unissued-worker-capture-host
                     (trust-problem #(host/capture-worker-outcomes! (into {} started) 1 (constantly nil)))))
              (let [empty-capture (host/capture-worker-outcomes! started 1 (constantly :empty))]
                (is (= :empty (:result empty-capture)))
                (is (= :invalidated-local-worker-outcome-window (:policy-window empty-capture)))
                (is (not (host/worker-outcome-capture-matches? started empty-capture))))
              (is (= :idle (:status (await-empty-cycle! worker))))
              (is (= 403 (:status (request! loser false))))
              (is (empty? @snapshots))
              (let [{:keys [observation capture]} (publication/capture-framed-submissions! admit node #(request! loser true))
                    losing (when-not persistent-recovery? (settlement! (:result capture)))
                    sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                    inputs (:clocked-replay-inputs sample)
                    history (mapv :transaction (rest inputs))
                    winning
                    (cond
                      persistent-recovery? nil
                      response-loss?
                      (let [execution (identity/execution-id "recovery-claim-1")
                            record (resolution/command-record winner (accepted "helper-1") "t1")
                            journal-query ["SELECT * FROM gesso_commands WHERE _id = ?" (resolution/record-id winner)]
                            rows-before (selected-rows node tables)
                            events-before @policy-events
                            construction-before @construction-count
                            snapshots-before @snapshots
                            recovered-before @recovered]
                        (is (= :response-lost @winner-response))
                        (is (= [record] (live-xtdb/q-from node journal-query)))
                        (is (= {:command-id (:command-id winner)
                                :execution-id (identity/execution-id (str "e-" (resolution/record-id winner)))
                                :status :incorporated :outcome (:gesso.command/outcome record)}
                               (first @projection-observations)))
                        ;; The server-owned selector changes independently of
                        ;; the wire command. Recover the same logical command
                        ;; on a new execution through the original route.
                        (reset! submission-mode :reconcile)
                        (let [settled (settlement! (request! winner true execution))
                              sample-after (coverage/observe-local-processed-retained-clocked-inputs! node)]
                          (is (= :already-incorporated (:resolution settled)))
                          (is (= execution (:execution-id settled)))
                          (is (= (:command-id winner) (:command-id settled)))
                          (is (= {:command-id (:command-id winner) :execution-id execution
                                  :status :replay :outcome (:gesso.command/outcome record)}
                                 (peek @projection-observations)))
                          (is (= (:outcome (:gesso.command/outcome record)) (:outcome settled)))
                          (is (= {:status :claimed :helper "helper-1"} (get-in settled [:authoritative :projection])))
                          (is (= [record] (live-xtdb/q-from node journal-query)))
                          (is (= :observed (:status sample-after)))
                          (is (= sample sample-after))
                          (is (= rows-before (selected-rows node tables)))
                          (is (= events-before @policy-events))
                          (is (= 2 construction-before @construction-count))
                          (is (= snapshots-before @snapshots))
                          (is (= 1 recovered-before @recovered))
                          settled))
                      :else (settlement! @winner-response))]
                (is (= :returned (:outcome capture)))
                (is (= :matched-local-policy-window (:policy-window capture)))
                (let [claims (:claims (publication/read-framed-submission-observation! admit observation))
                      expected (fn [b]
                                 (assoc b :execution-id (identity/execution-id (str "e-" (resolution/record-id b)))
                                        :origin :registered-server-invocation
                                        :authentication :conditional-on-trusted-principal-resolver
                                        :http-route expected-route))]
                  (is (= (mapv expected [winner loser loser]) (mapv :command-origin claims)))
                  (is (= (mapv resolution/record-id [winner loser loser])
                         (mapv #(get-in % [:checked :identity :command-id]) claims))))
                (if persistent-recovery?
                  (do (is (= :response-lost @winner-response))
                      (is (= 200 (get-in capture [:result :status])))
                      (is (nil? winning)) (is (nil? losing)))
                  (do
                    (is (= (if response-loss? :already-incorporated :confirmed) (:resolution winning)))
                    (is (= :rejected (:resolution losing)))
                    (is (= (:command-id winner) (:command-id winning)))
                    (is (= (:command-id loser) (:command-id losing)))
                    (is (= :request/claimed (:outcome winning)))
                    (is (= :request/not-claimable (:outcome losing)))))
                (is (= 1 @recovered))
                (is (= (if interleaved?
                         [:manifest :initializer :mapped-operation :worker :worker :worker :worker :mapped-operation :mapped-operation]
                         [:manifest :initializer :mapped-operation :mapped-operation :mapped-operation]) @policy-events))
                (is (= [after] (live-xtdb/q node "SELECT * FROM requests")))
                (is (= [(assignment "helper-1")] (live-xtdb/q node "SELECT * FROM request_assignments")))
                (is (= #{(resolution/command-record winner (accepted "helper-1") "t1") (resolution/command-record loser refused "t2")}
                       (set (live-xtdb/q node "SELECT * FROM gesso_commands"))))
                (is (= :observed (:status sample)))
                (is (= (claim/schema-ops) (get-in inputs [0 :transaction :ops])))
                (is (every? #(= :execute (get-in % [:clock :decision])) inputs))
                (is (= [{:committed true}]
                       (live-xtdb/q node ["SELECT committed FROM xt.txs WHERE _id = ?"
                                          (get-in inputs [0 :transaction :tx-id])])))
                (is (= (if interleaved? 9 5) (count history)))
                (check-selected-invocation-boundary! node capture (mapv #(nth history %) (if interleaved? [2 7 8] [2 3 4])))
                (when persistent-recovery?
                  (let [issued (:acquisition (acquisition/capture! node))
                        required (:historical-cut (cut/derive-cut! node issued))
                        steps (recovery-steps history)
                        local (observed-recovery/compare-local-activated!
                               node tables admit mapped-source outcome-declarations steps observation issued true)]
                    (is (some? required))
                    (is (= :matched (:status local)) (pr-str (select-keys local [:status :reason])))
                    (is (= :matched-issued-origin-and-retained-sample (:local-acquisition-binding local)))
                    (is (= :not-established (:observation-storage-identity local)))
                    (is (= :not-established (:authorized-historical-lineage local)))
                    (when *restart-control-facts*
                      (recovery-store! :capture node *recovery-store-role*)
                      (reset! *restart-control-facts*
                              {:source-fingerprint
                               (:source-fingerprint
                                (requirements/describe!
                                 {:catalog (get-in mapped-source [:inductive-source :catalog])
                                  :target-map (:target-map mapped-source)
                                  :outcome-declarations outcome-declarations
                                  :publication-derivations (:publication-derivations mapped-source)}))
                               :journals (set (live-xtdb/q-from node "SELECT * FROM gesso_commands"))
                               :transactions (mapv (fn [{:keys [tx-id ops]}]
                                                     {:tx-id tx-id
                                                      :committed (:committed (first (live-xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" tx-id])))
                                                      :journals (into [] (mapcat (fn [[op table & docs]]
                                                                                   (when (and (= :put-docs op) (= :gesso_commands table)) docs))) ops)}) history)
                               :attempts []}))
                    (reset! restart* {:issued issued :required required :steps steps :observation observation
                                      :sample sample :rows (selected-rows node tables) :events @policy-events
                                      :token (live-xtdb/current-submission-policy-token node)})))
                (when exact-replay?
                  (let [rows-before (selected-rows node tables)
                        events-before @policy-events
                        snapshots-before @snapshots
                        records (mapv (fn [[b outcome now]] (resolution/command-record b outcome now))
                                      [[winner (accepted "helper-1") "t1"] [loser refused "t2"]])]
                    (is (= 2 @construction-count))
                    (is (= 1 @recovered))
                    (doseq [mode [:submit :reconcile]
                            [b record expected-resolution] [[winner (first records) :already-incorporated]
                                                            [loser (second records) :rejected]]]
                      (reset! submission-mode mode)
                      (let [execution (identity/execution-id (str "replay-" (name mode) "-" (resolution/record-id b)))
                            projections-before (count @projection-observations)
                            ;; Observe the actual adapter calls and consumed frames,
                            ;; not just the absence of a newly committed row.
                            window (live-xtdb/capture-policy-outcomes!
                                    node 8 #(publication/capture-framed-submissions!
                                             admit node (fn [] (request! b true execution))))
                            {:keys [observation capture]} (:result window)
                            issued (publication/read-framed-submission-observation! admit observation)
                            settled (settlement! (:result capture))
                            sample-after (coverage/observe-local-processed-retained-clocked-inputs! node)]
                        (is (= :returned (:outcome window)))
                        (is (= :matched-local-policy-outcome-window (:policy-window window)))
                        (is (live-xtdb/policy-capture-origin-matches? window node))
                        (is (= [] (:calls window)))
                        (is (= :returned (:outcome capture)))
                        (is (= :matched-local-policy-window (:policy-window capture)))
                        (is (publication/framed-submission-origin-matches? admit observation node))
                        (is (= capture (:capture issued)))
                        (is (= [] (:claims issued)))
                        (is (= [] (:events capture)))
                        (is (= expected-resolution (:resolution settled)))
                        (is (= (:command-id b) (:command-id settled)))
                        (is (= execution (:execution-id settled)))
                        (is (= (get-in record [:gesso.command/outcome :outcome]) (:outcome settled)))
                        (is (= {:status :claimed :helper "helper-1"} (get-in settled [:authoritative :projection])))
                        (is (= (inc projections-before) (count @projection-observations)))
                        (is (= {:command-id (:command-id b) :execution-id execution
                                :status :replay :outcome (:gesso.command/outcome record)}
                               (peek @projection-observations)))
                        (is (= [record] (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?"
                                                               (resolution/record-id b)])))
                        (is (= :observed (:status sample-after)))
                        (is (= sample sample-after))
                        (is (= rows-before (selected-rows node tables)))
                        (is (= events-before @policy-events))
                        (is (= snapshots-before @snapshots))
                        (is (= 2 @construction-count))
                        (is (= 1 @recovered))))))
                (when (or binding-conflict? revoked-recovery?)
                  (let [rows-before (selected-rows node tables)
                        events-before @policy-events
                        snapshots-before @snapshots
                        denied {:status 403 :headers {"cache-control" "no-store"
                                                      "content-type" "text/plain; charset=utf-8"}
                                :body "Command request not admitted."}]
                    (when (and (or binding-conflict? revoked-recovery?) *command-control-facts*)
                      (recovery-store! :capture node *recovery-store-role*)
                      (reset! *command-control-facts*
                              {:source-fingerprint
                               (:source-fingerprint
                                (requirements/describe!
                                 {:catalog (get-in mapped-source [:inductive-source :catalog])
                                  :target-map (:target-map mapped-source)
                                  :outcome-declarations outcome-declarations
                                  :publication-derivations (:publication-derivations mapped-source)}))
                               :journals (set (live-xtdb/q-from node "SELECT * FROM gesso_commands"))
                               :attempts []}))
                    (is (empty? @revoked-principals))
                    (doseq [mode [:submit :reconcile]
                            [original other outcome now] [[winner loser (accepted "helper-1") "t1"]
                                                          [loser winner refused "t2"]]
                            [changed allowed? revoked?] (if revoked-recovery?
                                                          [[original false true] [original true false]]
                                                          [[(assoc original :arguments {:request-id "r2"}) true false]
                                                           [(assoc original :principal (:principal other)) false false]])]
                      (reset! submission-mode mode)
                      ;; The installed principal resolver and route gate still
                      ;; accept the same request; only server-owned disclosure
                      ;; permission changes, after the journal is durable.
                      (if revoked?
                        (swap! revoked-principals conj (:principal original))
                        (swap! revoked-principals disj (:principal original)))
                      (let [execution (identity/execution-id (str "conflict-" (name mode) "-"
                                                                  (resolution/record-id original) "-" allowed?))
                            record (resolution/command-record original outcome now)
                            projections-before @projection-observations
                            disclosure-before (count @disclosure-observations)
                            window (live-xtdb/capture-policy-outcomes!
                                    node 8 #(publication/capture-framed-submissions!
                                             admit node (fn [] (request! changed true execution))))
                            {:keys [observation capture]} (:result window)
                            issued (publication/read-framed-submission-observation! admit observation)
                            response (:result capture)
                            sample-after (coverage/observe-local-processed-retained-clocked-inputs! node)]
                        (when (and (or binding-conflict? revoked-recovery?) *command-control-facts*)
                          (recovery-store! :capture node *recovery-store-role*)
                          (swap! *command-control-facts* update :attempts conj
                                 (cond-> {:mode @submission-mode :execution-id execution
                                  :disclosure (peek @disclosure-observations)
                                  :disclosure-count (- (count @disclosure-observations) disclosure-before)
                                  :response (select-keys response [:status :headers :body])
                                  :policy {:outcome (:outcome window) :window (:policy-window window)
                                           :origin? (live-xtdb/policy-capture-origin-matches? window node)
                                           :calls (count (:calls window))}
                                  :frames {:outcome (:outcome capture) :window (:policy-window capture)
                                           :origin? (publication/framed-submission-origin-matches? admit observation node)
                                           :same-capture? (= capture (:capture issued))
                                           :claims (count (:claims issued)) :events (count (:events capture))}
                                  :projection-counts [(count projections-before) (count @projection-observations)]
                                  :construction-count @construction-count :recovery-count @recovered
                                  :history-status (:status sample-after)
                                  :same-history? (= sample sample-after)
                                  :same-rows? (= rows-before (selected-rows node tables))
                                  :same-policy-events? (= events-before @policy-events)
                                  :same-preparations? (= snapshots-before @snapshots)
                                  :retained-records (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?"
                                                                            (resolution/record-id original)])}
                                   revoked-recovery?
                                   (assoc :revoked-principals @revoked-principals)
                                   (and revoked-recovery? (= 200 (:status response)))
                                   (assoc :response
                                          (let [settled (settlement! response)]
                                            {:status (:status response)
                                             :settlement (select-keys settled [:command-id :execution-id :resolution :outcome])
                                             :projection (get-in settled [:authoritative :projection])})))))
                        (is (= :returned (:outcome window)))
                        (is (= :matched-local-policy-outcome-window (:policy-window window)))
                        (is (live-xtdb/policy-capture-origin-matches? window node))
                        (is (= [] (:calls window)))
                        (is (= :returned (:outcome capture)))
                        (is (= :matched-local-policy-window (:policy-window capture)))
                        (is (publication/framed-submission-origin-matches? admit observation node))
                        (is (= capture (:capture issued)))
                        (is (= [] (:claims issued)))
                        (is (= [] (:events capture)))
                        ;; The actual trusted callback saw the original record,
                        ;; including when the exact original principal is revoked.
                        (is (= (+ disclosure-before (if (and revoked-recovery? allowed?) 2 1))
                               (count @disclosure-observations)))
                        (is (= {:requested changed :record record :allowed? allowed?}
                               (peek @disclosure-observations)))
                        (if (and revoked-recovery? allowed?)
                          (let [settled (settlement! response)]
                            (is (= (if (= refused outcome) :rejected :already-incorporated) (:resolution settled)))
                            (is (= (:command-id original) (:command-id settled)))
                            (is (= execution (:execution-id settled)))
                            (is (= (:outcome outcome) (:outcome settled)))
                            (is (= {:status :claimed :helper "helper-1"} (get-in settled [:authoritative :projection])))
                            (is (= (conj projections-before {:command-id (:command-id original) :execution-id execution
                                                              :status :replay :outcome outcome}) @projection-observations)))
                          (do
                            (is (= denied (select-keys response [:status :headers :body])))
                            (is (= projections-before @projection-observations))))
                        (is (= [record] (live-xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?"
                                                               (resolution/record-id original)])))
                        (is (= :observed (:status sample-after)))
                        (is (= sample sample-after))
                        (is (= rows-before (selected-rows node tables)))
                        (is (= events-before @policy-events))
                        (is (= snapshots-before @snapshots))
                        (is (= 2 @construction-count))
                        (is (= 1 @recovered)))))
                    (is (empty? @revoked-principals)))
                (when (and invocation-only? (not response-loss?) (not exact-replay?) (not binding-conflict?) (not revoked-recovery?))
                  (let [steps (recovery-steps history)
                        compare! #(observed-recovery/compare-activated! node tables admit mapped-source outcome-declarations steps observation)
                        direct (submission/compare-observed-abort! node admit steps observation)
                        joined (compare!)]
                    (is (= :matched (:status direct)) (pr-str direct))
                    (is (= :matched (:status joined)) (pr-str joined))
                    (is (= :issued-exception-key-retained-row (:association direct)
                           (get-in joined [:aborted-attempt-association :association])))
                    (is (= (get-in steps [1 :expectation :tx-id]) (:selected-tx-id direct)
                           (get-in joined [:aborted-attempt-association :selected-tx-id])))
                    (is (= :not-established (:aborted-receipt-identity direct) (:aborted-receipt-identity joined)))
                    (is (= {:record-correspondence :matched-selected-command-records
                            :command-id (:command-id loser)
                            :aborted-tx-id (get-in steps [1 :expectation :tx-id])
                            :refusal-tx-id (get-in steps [2 :expectation :tx-id])
                            :execution-relation :same-observed-execution}
                           (:refusal-command-linkage joined)))
                    (let [result (physical-envelope/compare-recovery! node tables admit mapped-source outcome-declarations steps observation)
                          effects (:selected-row-effects result)
                          selected (mapv :expectation steps)
                          priors (mapv #(nth history %) [1 2 3])]
                      (is (= :conditional-physical-source-envelope-recovery (:status result)) (pr-str (select-keys result [:status :reason])))
                      (is (= :declared-tables-at-selected-transaction-coordinates (:scope effects)))
                      (is (= tables (:tables effects)))
                      (is (= (mapv :tx-id selected) (mapv :tx-id (:steps effects))))
                      (is (= (mapv :tx-id priors) (mapv :predecessor-tx-id (:steps effects))))
                      (is (= (mapv (fn [prior tx] {:system-time (:system-time prior) :valid-time (:system-time tx)}) priors selected)
                             (mapv :prestate (:steps effects))))
                      (is (= (mapv (fn [tx] {:system-time (:system-time tx) :valid-time (:system-time tx)}) selected)
                             (mapv :poststate (:steps effects))))
                      (is (= [true false true] (mapv :committed? (:steps effects))))
                      (is (= [:matched-exact-declared-row-replacements :matched-complete-row-stutter :matched-exact-declared-row-replacements]
                             (mapv :effect (:steps effects))))
                      (is (= [#{:requests :request_assignments :gesso_commands :gesso_live_outbox :gesso_transition_evidence}
                              #{} #{:gesso_commands :gesso_transition_evidence}]
                             (mapv :changed-tables (:steps effects))))
                      (is (= :matched-journal-only-mapped-effect (:refusal-effect result)))
                      ;; Exercise the independent complete-effect checker with the
                      ;; same selected retained operations and actual replay images.
                      (let [replay (temporal/replay-clocked inputs)
                            image (fn [system valid] (let [visible (temporal/visible-at replay system valid)]
                                                       (into {} (map (fn [table] [table (get visible table {})])) tables)))
                            images (mapv (fn [prior tx] {:pre (image (:system-time prior) (:system-time tx))
                                                          :post (image (:system-time tx) (:system-time tx))}) priors selected)
                            check! #'physical-envelope/checked-row-effects!
                            reason (fn [candidate] (try (check! tables priors selected candidate) nil
                                                        (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
                        (is (= (:steps effects) (check! tables priors selected images)))
                        (is (= :physical-envelope-complete-abort-effect-mismatch
                               (reason (assoc-in images [1 :post :gesso_live_outbox] {}))))
                        (is (= :physical-envelope-complete-commit-effect-mismatch
                               (reason (assoc-in images [2 :post :gesso_transition_evidence] {}))))
                        (is (= :physical-envelope-complete-commit-effect-mismatch
                               (reason (assoc-in images [2 :post :requests "r1" :status] :open))))
                        (is (= :physical-envelope-complete-image-scope-mismatch
                               (reason (update-in images [1 :pre] dissoc :gesso_live_outbox))))))
                    ;; Keep the refusal outcome identical while changing the
                    ;; record's owner, and even its supplied specification.
                    (let [refusal (resolution/command-record winner refused "t2")
                          transplanted (update-in steps [2 :expectation :ops]
                                                (fn [ops] (mapv #(if (= [:put-docs :gesso_commands] (vec (take 2 %)))
                                                                   [:put-docs :gesso_commands refusal] %) ops)))
                          coherent (assoc-in transplanted [2 :spec :binding] winner)
                          link! #'submission/compare-refusal-records!
                          reason (fn [s] (try (link! s :same-observed-execution) nil
                                              (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
                      (is (= refused (:gesso.command/outcome refusal)))
                      (is (= :mapped-refusal-record-mismatch (reason transplanted)))
                      (is (= :mapped-refusal-command-linkage-mismatch (reason coherent)))
                      (is (= :mapped-refusal-record-missing-or-ambiguous
                             (reason (update-in steps [2 :expectation :ops] conj [:put-docs :gesso_commands refusal]))))
                      (doseq [s [transplanted coherent]]
                        (let [bad (observed-recovery/compare-activated! node tables admit mapped-source outcome-declarations s observation)]
                          (is (= :mismatch (:status bad)) (pr-str bad))
                          (is (not (contains? bad :refusal-command-linkage))))))
                    (let [supplied (submission/compare-observed! admit steps observation)
                          bad (with-redefs [submission/compare-observed! (constantly supplied)] (compare!))]
                      (is (= :observed-submission-comparison-boundary-replaced (:reason bad)))
                      (is (not (contains? bad :refusal-command-linkage))))
                    (doseq [bad [(submission/compare-observed-abort! node admit steps capture)
                                 (submission/compare-observed-abort! node admit
                                   (assoc-in steps [1 :expectation :tx-id] -1) observation)
                                 (submission/compare-observed-abort! node admit
                                   (assoc-in steps [1 :expectation :system-time] java.time.Instant/EPOCH) observation)]]
                      (is (#{:unsupported :mismatch} (:status bad)) (pr-str bad))
                      (is (not (contains? bad :association))))
                    (let [bad (with-redefs [submission/compare-observed-abort! (constantly direct)] (compare!))]
                      (is (= :aborted-attempt-comparison-boundary-replaced (:reason bad)))
                      (is (not (contains? bad :aborted-attempt-association))))))
                (when-not invocation-only?
                (let [steps (recovery-steps history)
                      handle (:acquisition (acquisition/capture! node))
                      local! #(observed-recovery/compare-local-activated!
                               node tables admit mapped-source outcome-declarations steps observation % interleaved?)
                      bound (observed-recovery/capture-local-recovery-cut!
                             node tables admit mapped-source outcome-declarations steps observation handle interleaved?)
                      cut-handle (:recovery-cut-observation bound)
                      required (observed-recovery/read-local-recovery-cut! admit observation cut-handle)
                      local (dissoc bound :recovery-cut-profile :recovery-cut-observation :recovery-cut-binding)
                      bad (local! sample)
                      r ((if interleaved? observed-recovery/compare-activated-worker-interleaved!
                             observed-recovery/compare-activated!) node tables admit mapped-source outcome-declarations steps observation)]
                  (is (= :matched (:status r)) (pr-str r))
                  (is (= sample (acquisition/read-acquisition! node handle)))
                  (is (= :matched (:status local)) (pr-str local))
                  (is (= :matched-local-recovery-cut (:recovery-cut-binding bound)))
                  (is (= (:historical-cut (cut/derive-cut! node handle)) required))
                  (is (some? required))
                  (is (not (contains? bound :historical-cut)))
                  (is (nil? (observed-recovery/read-local-recovery-cut! (Object.) observation cut-handle)))
                  (is (nil? (observed-recovery/read-local-recovery-cut! admit (Object.) cut-handle)))
                  (is (nil? (observed-recovery/read-local-recovery-cut! admit observation bound)))
                  (is (nil? (observed-recovery/read-local-recovery-cut! admit observation (observed-recovery/->RecoveryCutObservation))))
                  (is (= :matched-issued-origin-and-retained-sample (:local-acquisition-binding local)))
                  (is (= :not-established (:observation-storage-identity local) (:authorized-historical-lineage local)))
                  (is (= :none (:authority local)))
                  (is (= :not-issued (:certificate local)))
                  (is (= r (dissoc local :local-acquisition-profile :local-acquisition-binding :authorized-historical-lineage)))
                  (is (= :unissued-retained-acquisition (:reason bad)))
                  (is (not (contains? bad :local-acquisition-binding)))
                  (is (= :matched-local-activated-retained-root (:activation-root-binding r)))
                  (is (= :matched-local-observed-retained-steps (:submission-recovery-linkage r)))
                  (is (= [:committed :aborted :committed] (:selected-commitments r)))
                  (is (= :matched-issued-command-bindings (:command-origin-correspondence r)))
                  (is (= :same-observed-execution (:abort-recovery-execution r)))
                  (is (= :not-established (:command-authentication r)))
                  (is (= (mapv (fn [b step]
                                 (assoc (select-keys b [:principal :command-id :operation])
                                        :origin :registered-server-invocation
                                        :authentication :conditional-on-trusted-principal-resolver
                                        :execution-id (identity/execution-id (str "e-" (resolution/record-id b)))
                                        :selected-tx-id (get-in step [:expectation :tx-id])
                                        :http-route expected-route))
                               [winner loser loser] steps)
                         (:selected-command-origins r)))
                  (is (= :not-established (:submission-provenance r)))
                  (is (= :not-established (:aborted-receipt-identity r)))
                  (is (= :none (:authority r)))
                  (is (= :not-issued (:certificate r)))
                  (when-not interleaved?
                    (reset! restart* {:retained-handle handle :cut-handle cut-handle :comparison r}))
                  (when interleaved?
                    (let [{:keys [before after pending done successor worker-capture]} @gap*
                          ids (set (map :xt/id pending))
                          maintenance (:intervening-maintenance r)
                          audit (history-coverage/audit! node admit 16)
                          prediction (temporal/replay-clocked inputs)
                          terminal (live-xtdb/q node "SELECT * FROM gesso_live_outbox")
                          adjacent (observed-recovery/compare-activated! node tables admit mapped-source outcome-declarations steps observation)]
                      (is (= observed-recovery/activated-interleaved-profile (:activated-recovery-profile r)))
                      (is (= 10 (:replayed-transaction-count r)))
                      (is (= (mapv :tx-id (map #(nth history %) [2 7 8])) (:selected-tx-ids r)))
                      (is (= (mapv :tx-id (subvec history 3 7)) (mapv :tx-id maintenance)))
                      (let [calls (:calls worker-capture)]
                        (is (= :matched-local-policy-outcome-window (:policy-window worker-capture)))
                        (is (live-xtdb/policy-capture-origin-matches? worker-capture node))
                        (is (host/worker-outcome-capture-matches? started worker-capture))
                        (is (not (host/worker-outcome-capture-matches? (into {} started) worker-capture)))
                        (is (not (host/worker-outcome-capture-matches? started (into {} worker-capture))))
                        (is (not (live-xtdb/policy-capture-origin-matches? (into {} worker-capture) node)))
                        (is (= 4 (count calls)))
                        (is (every? #(and (= :execute-tx (:api %)) (= :returned (:outcome %))
                                          (empty? (:tx-options %))) calls))
                        (is (= @policy-maintenance (mapv :admission calls)))
                        (is (= (mapv :tx-id maintenance)
                               (mapv #(.getTxId ^xtdb.api.TransactionKey (:tx-result %)) calls)))
                        (is (= :none (:authority worker-capture)))
                        (is (= :not-issued (:certificate worker-capture)))
                        (let [compare! #(worker-submission/compare-issued!
                                         %1 tables admit mapped-source outcome-declarations steps observation %2 %3)
                              checked (compare! started handle worker-capture)
                              selected (:selected-maintenance checked)
                              compare-calls #'worker-envelope/compare-calls!]
                          (is (= :matched (:status checked)) (pr-str checked))
                          (is (= :matched-issued-worker-retained-transactions (:maintenance-correspondence checked)))
                          (is (= :matched-local-issued-host-capture (:worker-observation-provenance checked)))
                          (is (= :matched-xtdb-microsecond-worker-envelope (:payload-correspondence checked)))
                          (is (= maintenance (mapv #(select-keys % [:tx-id :intent-id :maintenance]) selected)))
                          (is (= (mapv :worker-origin @policy-maintenance) (mapv :worker-origin selected)))
                          (is (every? :committed? selected))
                          (is (= (:selected-tx-ids r) (:selected-tx-ids checked)))
                          (is (= (:payload-fingerprint sample) (:retained-payload-fingerprint checked)))
                          (is (= :not-established (:worker-authentication checked) (:dispatch-authentication checked)
                                 (:provider-refinement checked) (:complete-writer-coverage checked)))
                          (is (= :none (:authority checked)))
                          (is (= :not-issued (:certificate checked)))
                          (doseq [bad [(compare! started handle (into {} worker-capture))
                                       (compare! (into {} started) handle worker-capture)
                                       (compare! started sample worker-capture)]]
                            (is (= :unsupported (:status bad)))
                            (is (not (contains? bad :selected-maintenance))))
                          (doseq [changed [(pop calls) (conj calls (first calls)) (vec (reverse calls))
                                           (assoc-in calls [0 :outcome] :threw)
                                           (assoc-in calls [0 :tx-result] (:tx-result (second calls)))
                                           (assoc-in calls [0 :admission :worker-origin :maintenance] :dispatch-acknowledgment)
                                           (assoc-in calls [0 :tx-options] {:system-time (:system-time (first history))})
                                           (update-in calls [0 :tx-ops] #(assoc-in % [(dec (count %)) 2 :fixture/tampered] true))
                                           (update-in calls [0 :tx-ops 1 1] #(.plusSeconds ^java.time.Instant % 1))
                                           (update-in calls [0 :tx-ops]
                                                      (fn [ops]
                                                        (let [path [(dec (count ops)) 2 :gesso.live.outbox/lease-until]
                                                              changed (.plusSeconds ^java.time.Instant (get-in ops path) 1)]
                                                          (-> ops (assoc-in path changed)
                                                              (assoc-in [1 1] changed) (assoc-in [2 1] changed)))))]]
                            (let [bad (compare-calls node source-id (get-in started [:gesso.live.outbox/managed-handle :system :source :id]) sample maintenance changed)]
                              (is (= :mismatch (:status bad)) (pr-str bad))
                              (is (not (contains? bad :selected-maintenance)))))
                          (with-redefs [host/worker-outcome-capture-matches? (constantly true)]
                            (let [bad (compare! started handle worker-capture)]
                              (is (= :worker-comparison-boundary-replaced (:reason bad)))
                              (is (not (contains? bad :selected-maintenance)))))))
                      ;; These are actual installed writer-policy observations,
                      ;; not a test policy calling the provenance helper.
                      (let [origins (mapv :worker-origin @policy-maintenance)]
                        (is (= (mapv :intent-id maintenance) (mapv :intent-id @policy-maintenance)))
                        (is (= (mapv :maintenance maintenance) (mapv :maintenance origins)))
                        (is (= 4 (count origins)))
                        (is (every? #(and (= :matched-scheduled-maintenance (:call-chain %))
                                          (= :scheduled-local-cycle (:origin %))
                                          (= :not-established (:authentication %))
                                          (= source-id (:source-id %))
                                          (uuid? (:lifecycle-ref %))) origins))
                        (is (= (if successor?
                                 ["assembled-recovery" "assembled-recovery" "assembled-successor" "assembled-successor"]
                                 (vec (repeat 4 "assembled-recovery")))
                               (mapv :worker-id origins)))
                        (is (= (if successor? [2 2 1 1] [2 2 2 2])
                               (mapv :cycle-number origins)))
                        (is (= (mapv lifecycle/lifecycle-reference
                                     [worker worker (or successor worker) (or successor worker)])
                               (mapv :lifecycle-ref origins))))
                      (is (= [:lease-acquisition :dispatch-acknowledgment :lease-acquisition :dispatch-acknowledgment]
                             (mapv :maintenance maintenance)))
                      (is (= 2 (count pending) (count ids)))
                      (is (every? #(= :pending (:gesso.live.outbox/status %)) pending))
                      (is (= ids (set (map :intent-id maintenance)) (set (map :xt/id terminal))))
                      (is (every? #(apply = (map :intent-id %)) (partition 2 maintenance)))
                      (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) terminal))
                      (is (= before after))
                      (is (= (if successor? 1 2)
                             (:cycles done) (:total-processed done) (:total-dispatch-accepted done)))
                      (is (= :predicted (:status prediction)))
                      (is (= [true true true true true true true true false true] (mapv :committed? (:history prediction))))
                      (is (= :observed-interval-checked (:status audit)))
                      (is (= [:verified-mapped-transition :verified-infrastructure-transition :verified-infrastructure-transition
                              :verified-infrastructure-transition :verified-infrastructure-transition :aborted-stutter :verified-mapped-transition]
                             (mapv :classification (:steps audit))))
                      (is (= :not-established (:worker-observation-provenance r)))
                      (is (= :nonadjacent-recovery-selection (:reason adjacent)))
                      (is (not (contains? adjacent :activation-root-binding)))
                      (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! node)))
                      ;; The captured second cycle is exact; later read-only
                      ;; checks can overlap additional empty scheduler polls.
                      (let [status (lifecycle/status (or successor worker))]
                        (is (<= (if successor? 1 2) (:cycles status)))
                        (is (= (if successor? 1 2) (:total-processed status) (:total-dispatch-accepted status)))
                        (is (#{:idle :running} (:status status)))
                        (when successor?
                          (is (= :failed (:status (lifecycle/status worker))))))
                      (let [capture! #(observed-recovery/capture-local-worker-recovery-cut!
                                       %1 tables admit mapped-source outcome-declarations steps observation %2 %3)
                            qualified (writer-history/derive! started tables admit mapped-source outcome-declarations
                                                              (:catalog-fingerprint catalog) cases steps observation handle worker-capture)
                            worker-bound (:recovery qualified)
                            enhanced-cut (:recovery-cut-observation worker-bound)
                            worker-evidence (:worker-correspondence worker-bound)
                            enhanced (assoc r :worker-observation-provenance (:worker-observation-provenance worker-bound)
                                            :worker-correspondence worker-evidence)
                            policy (get-in host-config [:storage-trust :policy])
                            foreign (mapv (fn [relation]
                                            (let [prepared (observed-recovery/prepare-conditional-recovery!
                                                            admit observation enhanced-cut node handle
                                                            (assoc policy :relation relation))]
                                              (is (= :prepared (:status prepared)))
                                              (:conditional-recovery prepared)))
                                          [:authorized-historical-lineage :same-store-incarnation])]
                        (is (= :conditional-installed-retained-writer-history (:status qualified)) (pr-str (dissoc qualified :recovery)))
                        (is (= :complete-at-selected-cut (:retained-transaction-classification qualified)))
                        (is (= :matched-issued-managed-lineage (:worker-lineage-correspondence worker-evidence)))
                        (is (= :matched-local-handoff-retained-acknowledgments
                               (:dispatch-receipt-correspondence worker-evidence)))
                        (is (= (if successor? [nil "assembled-recovery" nil "assembled-successor"]
                                             [nil "assembled-recovery" nil "assembled-recovery"])
                               (mapv #(get-in % [:local-dispatch-receipt :worker-id])
                                     (:selected-maintenance worker-evidence))))
                        (is (= :matched-local-source-return-retained-acknowledgments
                               (:source-acceptance-correspondence worker-evidence)))
                        (is (= (mapv :local-source-acceptance @policy-maintenance)
                               (mapv :local-source-acceptance (:selected-maintenance worker-evidence))))
                        (is (= (mapv :worker-origin @policy-maintenance)
                               (mapv :worker-origin (:selected-maintenance worker-evidence))))
                        (let [comparison (first foreign)
                              scope (observed-recovery/read-conditional-recovery-scope! comparison)
                              declaration {:deployment-id :fixture/refinement
                                           :identity-policy (:identity-policy scope)
                                           :acceptance :trust-open-premises
                                           :premises (mapv :assumption (:obligations (storage/describe-obligations scope)))}
                              refined (writer-history/declare-refined-recovery-trust!
                                       admit observation enhanced-cut comparison declaration)
                              original (:historical-judgment refined)]
                          (is (= :conditional (:status refined)) (pr-str (select-keys refined [:status :reason])))
                          (is (= writer-history/refined-judgment-profile (:judgment-profile refined)))
                          (is (= observed-recovery/judgment-profile (:judgment-profile original)))
                          (is (= (:obligation-inventory original) (:obligation-inventory refined)))
                          (let [worker-premises (:worker-authentication-premises original)
                                subject (:scope worker-premises)
                                describe observed-recovery/describe-worker-authority-contract!
                                contract (describe comparison admit subject)
                                source-index (first (keep-indexed #(when (:local-source-acceptance %2) %1)
                                                                  (:observed-maintenance subject)))]
                            (is (= :open-worker-authority-contract (:status contract)) (pr-str (:reason contract)))
                            (is (= :matched-original-issued-cut (:subject-provenance contract)))
                            (is (= subject (get-in contract [:scope :worker-subject])))
                            (is (= (:open-premise-fingerprints worker-premises) (get-in contract [:scope :original-worker-premises])))
                            (is (= [:reference-worker-authority/worker-identity :reference-worker-authority/source-acceptance]
                                   (mapv #(get-in % [:assumption :id]) (:obligations contract))))
                            (is (= 2 (count (:open-premise-fingerprints contract))))
                            (is (every? #(and (= :open (:discharge-state %)) (= :environment (get-in % [:assumption :origin])))
                                        (:obligations contract)))
                            (is (= :not-performed (:premise-acceptance contract) (:proof-discharge contract)))
                            (is (= :not-established (:worker-authentication contract) (:dispatch-authentication contract)
                                   (:durable-delivery contract) (:browser-receipt contract)))
                            (is (= :none (:authority contract)))
                            (is (= :not-issued (:certificate contract)))
                            (let [qualified (host/qualify-worker-authority! started comparison subject)]
                              (is (= :open-worker-authority-contract (:status qualified)) (pr-str (:reason qualified)))
                              (is (= :matched-current-local-worker-installation (:configured-authority qualified)))
                              (is (= contract (-> qualified (dissoc :installation-binding :source-installation-binding)
                                                  (assoc :configured-authority :not-established))))
                              (is (= (:open-premise-fingerprints contract) (:open-premise-fingerprints qualified)))
                              (is (= :not-performed (:premise-acceptance qualified)))
                              (let [source-binding (:source-installation-binding qualified)]
                                (is (= :matched-installed-synchronous-source (:correspondence source-binding)))
                                (is (= (:owner-ref (:installation-binding qualified)) (:owner-ref source-binding)))
                                (is (= (get-in started [:gesso.live/system :source :id]) (:source-instance-id source-binding)))
                                (let [attribution (:maintenance-attribution source-binding)]
                                  (is (= (mapv #(select-keys % [:tx-id :system-time :intent-id :maintenance
                                                               :worker-origin :local-dispatch-receipt :local-source-acceptance])
                                               (:selected-maintenance worker-evidence)) attribution))
                                  (is (= (mapv lifecycle/lifecycle-reference
                                               [worker worker (or successor worker) (or successor worker)])
                                         (mapv #(get-in % [:worker-origin :lifecycle-ref]) attribution)))
                                  (is (= (if successor? [nil "assembled-recovery" nil "assembled-successor"]
                                                       [nil "assembled-recovery" nil "assembled-recovery"])
                                         (mapv #(get-in % [:local-source-acceptance :worker-id]) attribution)))
                                  (is (not= (get-in attribution [1 :local-dispatch-receipt :receipt-id])
                                            (get-in attribution [3 :local-dispatch-receipt :receipt-id]))))
                                (is (= :not-established (:durable-delivery source-binding) (:browser-receipt source-binding))))
                              (let [selection (host/worker-authority-selection qualified)
                                    adopted (host/adopt-worker-authority! started comparison subject selection)]
                                (is (= :conditional-configured-worker-authority (:status adopted)))
                                (is (= (:open-premise-fingerprints qualified) (:trusted-assumptions adopted)))
                                (is (= :not-performed (:proof-discharge adopted)))
                                (is (= :not-established (:worker-authentication adopted) (:dispatch-authentication adopted)
                                       (:durable-delivery adopted) (:browser-receipt adopted))))
                              (is (= qualified (host/qualify-worker-authority! started (second foreign) subject)))
                              (is (= :worker-authority-original-installation-mismatch
                                     (:reason (host/qualify-worker-authority! (into {} started) comparison subject)))))
                            (swap! restart* assoc :worker-authority-contract contract)
                            (is (= contract (describe (second foreign) admit subject)))
                            (is (= :unissued-conditional-recovery (:reason (describe {} admit subject))))
                            (is (= :worker-authority-admission-mismatch (:reason (describe comparison {} subject))))
                            (doseq [changed [(assoc subject :recovery-cut-ref "other-cut")
                                             (assoc-in subject [:historical-cut :payload-fingerprint] "other-cut")
                                             (assoc-in subject [:observed-maintenance 0 :worker-origin :lifecycle-ref] "other-lineage")
                                             (assoc-in subject [:observed-maintenance source-index :local-source-acceptance :source-instance-id] "other-source")]]
                              (let [failure (describe comparison admit changed)]
                                (is (= :worker-authority-subject-mismatch (:reason failure)))
                                (is (not (contains? failure :obligations)))))
                            (with-redefs [worker-envelope/boundaries-current? (constantly true)]
                              (is (= :worker-authority-boundary-replaced (:reason (describe comparison admit subject))))))
                          (let [contract (host/qualify-command-authority! started comparison)
                                command-premises (:command-authentication-premises original)
                                premises (mapv :assumption (:obligations contract))]
                            (is (= :open-command-authority-contract (:status contract)))
                            (is (= :matched-original-issued-cut (:subject-provenance contract)))
                            (is (= :matched-current-local-installation (:configured-authority contract)))
                            (is (= authority-binding (:installation-binding contract)))
                            (is (= (:scope command-premises) (get-in contract [:scope :command-subject])))
                            (is (= (:open-premise-fingerprints command-premises)
                                   (get-in contract [:scope :original-command-premises])))
                            (is (= 2 (count premises)))
                            (is (every? #(= :open (:discharge-state %)) (:obligations contract)))
                            (is (= :not-performed (:premise-acceptance contract) (:proof-discharge contract)))
                            (is (= :not-established (:command-authentication contract)))
                            (is (= :none (:authority contract)))
                            (is (= :not-issued (:certificate contract)))
                            (is (not (contains? contract :trusted-assumptions)))
                            (is (= contract (host/qualify-command-authority! started (second foreign))))
                            (let [adopted (host/adopt-command-authority! started comparison)]
                              (is (= :conditional-configured-command-authority (:status adopted)))
                              (is (= :configured-local-host (:deployment-adoption adopted)))
                              (is (= :explicit-declaration-only (:premise-acceptance adopted)))
                              (is (= (:open-premise-fingerprints contract) (:trusted-assumptions adopted)))
                              (is (= (:obligations contract) (:obligations adopted)))
                              (is (= (:scope contract) (:scope adopted)))
                              (is (= :not-performed (:proof-discharge adopted)))
                              (is (= :not-established (:command-authentication adopted)))
                              (is (= :none (:authority adopted)))
                              (is (= :not-issued (:certificate adopted)))
                              (is (= adopted (host/adopt-command-authority! started (second foreign))))
                              (is (= :unissued-command-authority-host
                                     (trust-problem #(host/adopt-command-authority! (into {} started) comparison))))
                              (with-redefs [observed-recovery/select-command-authority-contract! (constantly adopted)]
                                (is (= :command-authority-owner-boundary-replaced
                                       (trust-problem #(host/adopt-command-authority! started comparison))))))
                            (is (= :unissued-command-authority-host
                                   (trust-problem #(host/qualify-command-authority! (into {} started) comparison))))
                            (is (= :command-authority-original-installation-mismatch
                                   (trust-problem #(host/qualify-command-authority! started (Object.)))))
                            (with-redefs [transport/read-command-authority-binding! (constantly authority-binding)]
                              (is (= :command-authority-owner-boundary-replaced
                                     (trust-problem #(host/qualify-command-authority! started comparison))))))
                          (is (= (:selected-physical-refinement qualified) (:selected-physical-refinement refined)))
                          (is (= :open (get-in refined [:original-clm-r2-binding :original-obligation-status])))
                          (is (= :not-established (:universal-refinement refined) (:writer-coverage refined)))
                          (is (= :not-performed (:proof-discharge refined) (:new-premise-acceptance refined)))
                          (is (= :unissued-qualified-writer-history
                                 (:reason (writer-history/declare-refined-recovery-trust!
                                           admit observation cut-handle comparison declaration))))
                          (is (= :unissued-qualified-writer-history
                                 (:reason (writer-history/declare-refined-recovery-trust!
                                           admit (Object.) enhanced-cut comparison declaration))))
                          (let [other (observed-recovery/prepare-conditional-recovery!
                                       admit observation cut-handle node handle (assoc policy :relation :authorized-historical-lineage))
                                other-handle (:conditional-recovery other)
                                other-scope (observed-recovery/read-conditional-recovery-scope! other-handle)
                                other-declaration (assoc declaration :premises (mapv :assumption (:obligations (storage/describe-obligations other-scope))))]
                            (is (= :refined-judgment-cut-or-subject-mismatch
                                   (:reason (writer-history/declare-refined-recovery-trust!
                                             admit observation enhanced-cut other-handle other-declaration))))))
                        (let [refinement (:selected-physical-refinement qualified)]
                          (is (= :conditional-selected-physical-refinement (:status refinement)))
                          (is (= (mapv :tx-id (subvec history 2)) (mapv :tx-id (:steps refinement))))
                          (is (= 4 (count (:declared-replay-schemas refinement))))
                          (is (= :not-established (:replay-observation-coverage refinement)
                                 (:universal-refinement refinement) (:writer-coverage refinement)))
                          (is (= :not-performed (:proof-discharge refinement))))
                        (let [temporal (:selected-temporal-coverage qualified)
                              intervals (:intervals temporal)]
                          (is (= :conditional-selected-diagonal-coverage (:status temporal)))
                          (is (= (mapv (juxt :tx-id) (subvec history 2))
                                 (mapv (comp vector :to-tx-id) intervals)))
                          (is (= [:source-bound-committed-transition :maintenance-stutter
                                  :maintenance-stutter :maintenance-stutter :maintenance-stutter
                                  :aborted-stutter :source-bound-committed-transition]
                                 (mapv :schema intervals)))
                          (is (every? #(= :none (:intervening-protected-boundaries %)) intervals))
                          (is (= :not-established (:replay-coverage temporal) (:universal-refinement temporal))))
                        (is (= (mapv :tx-id (subvec history 2)) (mapv :tx-id (:post-initialization-steps qualified))))
                        (is (= [:committed-mapped :committed-worker :committed-worker :committed-worker :committed-worker :aborted-attempt :committed-mapped]
                               (mapv :class (:post-initialization-steps qualified))))
                        (is (= :not-established (:writer-coverage qualified) (:universal-refinement qualified) (:temporal-coverage qualified)))
                        (is (= :not-performed (:proof-discharge qualified)))
                        (let [compare! #(physical-envelope/compare-worker-interleaved!
                                         started tables admit mapped-source outcome-declarations steps observation %1 %2)
                              configured! #(host/compare-configured-worker-envelope-recovery!
                                            %1 tables mapped-source outcome-declarations steps observation %2 %3)
                              comparison (first foreign)
                              scope (observed-recovery/read-conditional-recovery-scope! comparison)
                              declaration {:deployment-id :fixture/refinement
                                           :identity-policy (:identity-policy scope)
                                           :acceptance :trust-open-premises
                                           :premises (mapv :assumption (:obligations (storage/describe-obligations scope)))}
                              historical! #(host/compare-configured-worker-historical-recovery!
                                             started tables mapped-source outcome-declarations steps observation
                                             handle worker-capture enhanced-cut %1 %2)
                              storage! #(host/compare-configured-worker-storage-recovery!
                                          started tables mapped-source outcome-declarations steps observation
                                          handle worker-capture enhanced-cut %)
                              joined (storage! comparison)
                              result (:physical-correspondence joined)
                              maintenance-result (:maintenance-correspondence result)]
                          (is (= :conditional-configured-envelope-recovery (:status joined)))
                          (is (= :worker-interleaved (:recovery-scope joined)))
                          (let [adopted (:configured-storage-adoption joined)
                                j (:historical-judgment-binding joined)]
                            (is (= :configured-local-host (:status adopted)))
                            (is (= (get-in host-config [:storage-trust :policy]) (:policy adopted)))
                            (is (= scope (:scope adopted) (:storage-declaration-scope j)))
                            (is (= (get-in host-config [:storage-trust :deployment-id])
                                   (get-in adopted [:deployment-acceptance :deployment-id])))
                            (is (= (:deployment-acceptance adopted)
                                   (get-in j [:refined-judgment :historical-judgment :deployment-acceptance])))
                            (is (= (:trusted-assumptions adopted) (:storage-trusted-assumptions j)))
                            (is (= :not-established (:storage-lineage adopted)
                                   (get-in adopted [:deployment-acceptance :authentication])))
                            (is (= :not-performed (:proof-discharge adopted))))
                          (let [i (:configured-obligation-inventory joined)
                                adopted (:adopted-by-contract i)
                                original (:original-historical-inventory i)
                                all (:all-described-open-premise-fingerprints i)
                                accepted (:deployment-declared-premise-fingerprints i)]
                            (is (= :conditional-configured-obligation-inventory (:status i)))
                            (is (= [3 5 8 2] (mapv #(count (get adopted %)) [:storage-lineage :writer-isolation :provider-trust :command-authority])))
                            (is (= 18 (count accepted)))
                            (let [command (host/adopt-command-authority! started comparison)
                                  fps (:trusted-assumptions command)]
                              (is (= recovery-inventory/command-authority-profile (:profile i)))
                              (is (= fps (:command-authority adopted) (get-in i [:premise-families :command-authority])))
                              (let [support (:conditional-command-attribution i)]
                                (is (= :conditional-selected-command-attribution-support (:status support)))
                                (is (= (get-in command [:scope :command-subject]) (:scope support)))
                                (is (= fps (:trusted-assumptions support)))
                                (is (= (:selected-tx-ids (:scope support))
                                       (mapv #(get-in % [:origin :selected-tx-id]) (:selected-associations support))))
                                (is (= :observed-order-and-retained-payload-not-receipt
                                       (get-in support [:selected-associations 1 :association])))
                                (is (= :not-established (:command-authentication support) (:aborted-receipt-identity support)))
                                (is (= :not-performed (:proof-discharge support))))
                              (is (= (:scope command) (get-in i [:adoption-scopes :command-authority])))
                              (is (= (get-in original [:premise-families :command])
                                     (get-in i [:command-authority-relevance :original-command-premises])))
                              (is (every? (:unaccepted-premise-fingerprints i) (get-in original [:premise-families :command])))
                              (is (= :not-derived (get-in i [:command-authority-relevance :general-condition-links])))
                              (is (= :not-established (:cross-family-implications i)))
                              (is (= (set (keys (:premises-by-fingerprint i))) (set (:dependency-order i))))
                              (is (= (count all) (count (:dependency-order i))))
                              (is (every? #(= :explicit-declaration-only (get-in i [:premises-by-fingerprint % :acceptance])) fps)))
                            (is (= all (into accepted (:unaccepted-premise-fingerprints i))))
                            (is (= (:premises-by-fingerprint original) (select-keys (:premises-by-fingerprint i) (:all-described-open-premise-fingerprints original))))
                            (is (= (:original-open-obligations joined) (:original-open-obligations i)))
                            (is (= (:remaining-general-conditions joined) (:remaining-general-conditions i)))
                            (is (= (:remaining-conditions joined) (:remaining-conditions i)))
                            (is (= :not-derived (get-in i [:storage-relevance :general-condition-links])))
                            (is (every? #(= :open (:discharge-state %)) (vals (:premises-by-fingerprint i))))
                            (is (= :not-performed (:proof-discharge i))))
                          (let [subject (get-in (:worker-authority-contract @restart*) [:scope :worker-subject])
                                qualified (host/qualify-worker-authority! started comparison subject)
                                selection (host/worker-authority-selection qualified)
                                extended (host/compare-configured-worker-storage-recovery!
                                          started tables mapped-source outcome-declarations steps observation
                                          handle worker-capture enhanced-cut comparison selection)
                                i (:configured-obligation-inventory extended)
                                base (:configured-obligation-inventory joined)]
                            (is (= recovery-inventory/worker-authority-profile (:profile i)))
                            (is (= 20 (count (:deployment-declared-premise-fingerprints i))))
                            (is (= (:open-premise-fingerprints qualified) (get-in i [:adopted-by-contract :worker-authority])))
                            (is (= (:remaining-conditions base) (:remaining-conditions i)))
                            (is (= (:unaccepted-premise-fingerprints base) (:unaccepted-premise-fingerprints i)))
                            (is (= (:conditional-command-attribution base) (:conditional-command-attribution i)))
                            (is (= (:original-historical-inventory base) (:original-historical-inventory i)))
                            (is (= (:original-open-obligations base) (:original-open-obligations i)))
                            (check-original-general-register! (:remaining-general-conditions i))
                            (let [support (:conditional-worker-attribution i)
                                  conclusions (:conditional-conclusion support)
                                  worker-fps (get-in i [:premise-families :worker-authority])
                                  original-fps (get-in i [:original-historical-inventory :premise-families :worker])]
                              (is (= :conditional-selected-worker-attribution-support (:status support)))
                              (is (= :acknowledged (:history-kind support)))
                              (is (= subject (:scope support)))
                              (is (= worker-fps (:trusted-assumptions support)
                                     (get-in conclusions [:source-acceptance :conditional-on])))
                              (is (= original-fps (:original-open-premise-fingerprints support)))
                              (is (every? (:unaccepted-premise-fingerprints i) original-fps))
                              (is (= (:installation-binding qualified) (:installation-binding support)))
                              (is (= (:source-installation-binding qualified) (:source-installation-binding support)))
                              (is (= (:observed-maintenance subject) (:selected-maintenance support)))
                              (is (= 4 (count (:selected-maintenance support))))
                              (is (= 2 (count (:selected-source-returns support))))
                              (is (= :not-established (:worker-authentication support) (:dispatch-authentication support)
                                     (:durable-delivery support) (:browser-receipt support) (:universal-refinement support)))
                              (is (= :not-performed (:proof-discharge support)))))
                          (with-redefs [recovery-inventory/compose! (constantly {})]
                            (is (= :configured-recovery-boundary-replaced (trust-problem #(storage! comparison)))))
                          (is (= :storage-trust-policy-mismatch (trust-problem #(storage! (second foreign)))))
                          (is (= :storage-trust-target-mismatch (trust-problem #(storage! (Object.)))))
                          (with-redefs [host/adopt-storage-trust! (constantly {})]
                            (is (= :configured-recovery-boundary-replaced (trust-problem #(storage! comparison)))))
                          (let [j (:historical-judgment-binding joined)
                                refined (:refined-judgment j)]
                            (is (= :conditional-configured-historical-judgment-binding (:status j)))
                            (is (= required (:historical-cut refined)))
                            (is (= scope (:storage-declaration-scope j)))
                            (is (= 3 (count (:storage-trusted-assumptions j))))
                            (is (= :explicit-historical-declaration-only (:storage-trust-adoption j)))
                            (is (= :separate-current-exact-owner-only (:current-owner-trust-scope j)))
                            (is (= :not-established (:historical-mediation j) (:storage-lineage j)))
                            (is (= :not-performed (:proof-discharge j)))
                            (is (= (:remaining-general-conditions joined) (:general-remaining-conditions refined))))
                          (is (= :configured-historical-judgment-mismatch (trust-problem #(historical! (Object.) declaration))))
                          (with-redefs [writer-history/declare-refined-recovery-trust! (constantly {})]
                            (is (= :configured-recovery-boundary-replaced (trust-problem #(historical! comparison declaration)))))
                          (is (= :matched-current-owner-and-issued-retained-root (:activation-root-binding joined)))
                          (is (= (:selected-tx-ids r) (:selected-tx-ids joined)))
                          (is (= (:activation-root joined) (get-in joined [:adoption-scopes :writer-isolation :activation-root])))
                          (is (= [5 8] (mapv #(count (get-in joined [:trusted-assumptions-by-contract %])) [:writer-isolation :provider-trust])))
                          (check-original-general-register! (:remaining-general-conditions joined))
                          (let [h (:qualified-writer-history joined)]
                            (is (= :conditional-configured-selected-writer-history (:status h)))
                            (is (= required (:historical-cut h)))
                            (is (= (:post-initialization-steps qualified) (:post-initialization-steps h)))
                            (is (= (:selected-temporal-coverage qualified) (:selected-temporal-coverage h)))
                            (is (= (:selected-physical-refinement qualified) (:selected-physical-refinement h)))
                            (is (= :not-established (:writer-coverage h) (:universal-refinement h) (:temporal-coverage h)))
                            (is (= (into (:remaining-conditions result) (:remaining-conditions h)) (:remaining-conditions joined)))
                            (is (= :not-performed (:proof-discharge h))))
                          (let [check! #(host/compare-configured-worker-history-recovery!
                                         started tables mapped-source outcome-declarations steps observation %1 worker-capture %2)]
                            (is (= :unissued-qualified-writer-history (trust-problem #(check! handle cut-handle))))
                            (is (= :unissued-qualified-writer-history (trust-problem #(check! handle (Object.)))))
                            (with-redefs [writer-history/read-qualified-history! (constantly qualified)]
                              (is (= :configured-recovery-boundary-replaced (trust-problem #(check! handle enhanced-cut))))))
                          (is (every? (:remaining-conditions joined) #{:faithful-worker-and-dispatch-origin :faithful-worker-provider-envelope}))
                          (is (= :not-established (:historical-mediation joined) (:continuous-mediation joined) (:storage-lineage joined)))
                          (is (= :not-performed (:proof-discharge joined)))
                          (is (= :unissued-combined-trust-host (trust-problem #(configured! (into {} started) handle worker-capture))))
                          (is (= :configured-recovery-worker-origin-mismatch (trust-problem #(configured! started sample worker-capture))))
                          (is (= :configured-recovery-worker-origin-mismatch (trust-problem #(configured! started handle (into {} worker-capture)))))
                          (with-redefs [physical-envelope/compare-worker-interleaved! (constantly result)]
                            (is (= :configured-recovery-boundary-replaced (trust-problem #(configured! started handle worker-capture)))))
                          (is (= :conditional-physical-source-envelope-recovery (:status result)) (pr-str (select-keys result [:status :reason])))
                          (is (= :matched-local-issued-host-capture (:worker-observation-provenance maintenance-result)))
                          (is (= maintenance (mapv #(select-keys % [:tx-id :intent-id :maintenance]) (:steps maintenance-result))))
                          (is (every? #(= :matched-mapped-stutter-and-single-outbox-replacement (:effect %)) (:steps maintenance-result)))
                          (is (= 39 (count (get-in result [:general-argument :general-conditions]))))
                          (is (= :not-performed (:proof-discharge result)))
                          (doseq [bad [(compare! sample worker-capture)
                                       (compare! handle (into {} worker-capture))
                                       (with-redefs [worker-envelope/compare-issued-selection! (constantly {})]
                                         (compare! handle worker-capture))]]
                            (is (= :not-established (:status bad)))
                            (is (not (contains? bad :maintenance-correspondence)))))
                        (is (= :matched (:status worker-bound)) (pr-str worker-bound))
                        (is (= :matched-local-issued-host-capture (:worker-observation-provenance worker-bound)))
                        (is (= maintenance (mapv #(select-keys % [:tx-id :intent-id :maintenance])
                                                 (:selected-maintenance worker-evidence))))
                        (is (= required (observed-recovery/read-local-recovery-cut! admit observation enhanced-cut)))
                        (is (not (contains? local :worker-correspondence)))
                        (doseq [bad [(capture! started handle (into {} worker-capture))
                                     (capture! started handle {:status :matched :worker-correspondence worker-evidence})
                                     (capture! started sample worker-capture)]]
                          (is (= :unsupported (:status bad)))
                          (is (not-any? #(contains? bad %) [:recovery-cut-observation :worker-correspondence :worker-observation-provenance])))
                        (with-redefs [worker-envelope/compare-issued-selection! (constantly worker-evidence)]
                          (let [bad (capture! started handle worker-capture)]
                            (is (= :recovery-cut-boundary-replaced (:reason bad)))
                            (is (not (contains? bad :recovery-cut-observation)))))
                        (with-redefs [worker-envelope/compare-issued-selection! (constantly worker-evidence)]
                          (let [bad (host/adopt-storage-trust! started (first foreign))]
                            (is (= :conditional-recovery-boundary-replaced (:reason bad)))
                            (is (not (contains? bad :judgment-profile)))))
                        (let [adopted (host/adopt-storage-trust! started (first foreign))]
                          (is (= :configured-local-host (:deployment-adoption adopted)))
                          (check-recovery-judgment! adopted
                                                   (observed-recovery/read-conditional-recovery-scope! (first foreign))
                                                   enhanced admit))
                        (swap! restart* merge {:foreign-comparisons foreign
                                         :worker-capture worker-capture
                                         :node node :worker (or successor worker) :ring-handler @handler*
                                        :token (live-xtdb/current-submission-policy-token node)
                                        :sample sample :rows (selected-rows node tables)
                                        :observation observation :steps steps :comparison enhanced :retained-handle handle :cut-handle enhanced-cut
                                        :initial (correspondence/initialization-observation node admit)
                                        :events @policy-events})))))
                ;; This test explicitly exercises a quiescent interval between
                ;; real worker cycles, not arbitrary worker-interleaved history.
                (when-not interleaved?
                  (is (= 1 (:cycles (lifecycle/status worker))))
                  (is (= :idle (:status (lifecycle/status worker))))
                  (let [protected (disj tables :gesso_live_outbox)
                      prior (selected-rows node protected)
                      pending (live-xtdb/q node "SELECT * FROM gesso_live_outbox")
                      ids (set (map :xt/id pending))
                      _ (is (= 2 (count pending) (count ids)))
                      _ (is (every? #(= :pending (:gesso.live.outbox/status %)) pending))
                      completed (await-maintenance-cycle! worker)
                      sample2 (coverage/observe-local-processed-retained-clocked-inputs! node)
                      full-inputs (:clocked-replay-inputs sample2)
                      full (mapv :transaction (rest full-inputs))
                      audit (history-coverage/audit! node admit 16)
                      maintenance (vec (drop 3 (:steps audit)))
                      prediction (temporal/replay-clocked full-inputs)
                      r (observed-recovery/compare-activated! node tables admit mapped-source outcome-declarations
                                                            (recovery-steps history) observation)
                      terminal (live-xtdb/q node "SELECT * FROM gesso_live_outbox")]
                  (is (= 2 (:cycles completed)))
                  (is (= 2 (:total-processed completed) (:total-dispatch-accepted completed)))
                  (is (= :observed (:status sample2)))
                  (is (= 9 (count full)))
                  (is (= inputs (vec (take (count inputs) full-inputs))))
                  (is (= :predicted (:status prediction)))
                  (is (= [true true true true false true true true true true]
                         (mapv :committed? (:history prediction))))
                  (is (= :observed-interval-checked (:status audit)) (pr-str (select-keys audit [:status :steps])))
                  (is (= [:verified-mapped-transition :aborted-stutter :verified-mapped-transition]
                         (mapv :classification (take 3 (:steps audit)))))
                  (is (= 4 (count maintenance)))
                  (is (= (mapv :tx-id (drop 5 full)) (mapv :tx-id maintenance)))
                  (is (every? #(and (= :verified-infrastructure-transition (:classification %))
                                    (= :matched (:worker-envelope %)) (true? (:committed? %))) maintenance))
                  (is (= [:lease-acquisition :dispatch-acknowledgment :lease-acquisition :dispatch-acknowledgment]
                         (mapv :maintenance maintenance)))
                  (is (= ids (set (map :intent-id maintenance))))
                  (is (every? #(apply = (map :intent-id %)) (partition 2 maintenance)))
                  (is (= prior (selected-rows node protected)))
                  (is (= ids (set (map :xt/id terminal))))
                  (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) terminal))
                  (is (= [:manifest :initializer :mapped-operation :mapped-operation :mapped-operation
                          :worker :worker :worker :worker] @policy-events))
                  (is (= :matched (:status r)) (pr-str r))
                  (is (= :matched-local-activated-retained-root (:activation-root-binding r)))
                  (is (= :matched-local-observed-retained-steps (:submission-recovery-linkage r)))
                  (is (= :not-established (:provider-refinement r)))
                  (is (= sample2 (coverage/observe-local-processed-retained-clocked-inputs! node)))
                  (let [compare! #(host/compare-configured-envelope-recovery! %1 tables mapped-source outcome-declarations (recovery-steps history) %2)
                        joined (compare! started observation)]
                    (is (= :conditional-configured-envelope-recovery (:status joined)))
                    (is (= :adjacent (:recovery-scope joined)))
                    (is (= :matched-current-owner-and-issued-retained-root (:activation-root-binding joined)))
                    (is (= (:selected-tx-ids r) (:selected-tx-ids joined)))
                    (check-original-general-register! (:remaining-general-conditions joined))
                    (is (every? (:remaining-conditions joined) (:remaining-general-conditions joined)))
                    (is (= (:activation-root joined) (get-in joined [:adoption-scopes :writer-isolation :activation-root])))
                    (is (= [5 8] (mapv #(count (get-in joined [:trusted-assumptions-by-contract %])) [:writer-isolation :provider-trust])))
                    (is (= :not-established (:historical-mediation joined) (:continuous-mediation joined) (:storage-lineage joined)))
                    (is (= :not-performed (:proof-discharge joined)))
                    (is (= :unissued-combined-trust-host (trust-problem #(compare! (into {} started) observation))))
                    (is (= :configured-recovery-activation-mismatch (trust-problem #(compare! started capture))))
                    (with-redefs [host/adopt-implementation-trust! (constantly {})]
                      (is (= :configured-recovery-boundary-replaced (trust-problem #(compare! started observation))))))
                  (let [{:keys [retained-handle cut-handle]} @restart*
                        target (:acquisition (acquisition/capture! node))]
                    (is (= sample2 (acquisition/read-acquisition! node target)))
                    (swap! restart* assoc :trust-handle
                           (check-conditional-extension! started node admit mapped-source observation cut-handle retained-handle target (:comparison @restart*))))))))
              (finally (host/stop! started)))
            (when-not (or interleaved? invocation-only?)
              (is (= :storage-trust-host-retired
                     (trust-problem #(host/adopt-storage-trust! started (:trust-handle @restart*))))))
            (when persistent-recovery?
              (let [{:keys [issued required steps observation sample rows events token]} @restart*
                    copy-root (Files/createTempDirectory "gesso-command-recovery-copy-" (make-array FileAttribute 0))
                    old-handler @handler*
                    check! (fn [target-config label]
                             (let [fresh (host/start! assembly (fn [_] (g/html-response surface)) target-config)
                                   fresh-node (:xtdb/connectable fresh)
                                   fresh-worker (get fresh managed/handle-key)]
                               (try
                                 (recovery-store! :open fresh-node (case label "original" :restart-reopened "copy" :restart-copy))
                                 (reset! handler* (:biff.ring/handler fresh))
                                 (is (not (identical? node fresh-node)))
                                 (is (not (identical? token (live-xtdb/current-submission-policy-token fresh-node))))
                                 (is (= :idle (:status (await-empty-cycle! fresh-worker))))
                                 (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! fresh-node)))
                                 (is (= rows (selected-rows fresh-node tables)))
                                 (is (= events @policy-events))
                                 (is (not (publication/framed-submission-origin-matches? admit observation fresh-node)))
                                 (is (nil? (acquisition/read-acquisition! fresh-node issued)))
                                 (let [target (:acquisition (acquisition/capture! fresh-node))
                                       content (cut/compare-prefix-cut! required fresh-node target)
                                       local (observed-recovery/compare-local-activated!
                                              fresh-node tables admit mapped-source outcome-declarations steps observation target true)
                                       historical (observed-recovery/compare-activated-worker-interleaved!
                                                   fresh-node tables admit mapped-source outcome-declarations steps observation)]
                                   (is (= :exact-content (:cut-correspondence content)))
                                   (is (= :unsupported (:status local)))
                                   (is (= :submission-origin-mismatch (:reason local)))
                                   (is (= :matched (:status historical)) (pr-str (select-keys historical [:status :reason])))
                                   (is (= :not-established (:observation-storage-identity historical)))
                                   (is (= :not-established (:aborted-receipt-identity historical)))
                                   (is (= :issued-exception-key-retained-row (get-in historical [:aborted-attempt-association :association])))
                                   (is (= (:command-id loser) (get-in historical [:refusal-command-linkage :command-id]))))
                                 (let [binding (host/read-command-authority-binding! fresh)]
                                   (is (= (:policy authority-binding) (:policy binding)))
                                   (is (not= (:installation-ref authority-binding) (:installation-ref binding))))
                                 (reset! submission-mode :reconcile)
                                 (doseq [[b outcome now expected] [[winner (accepted "helper-1") "t1" :already-incorporated]
                                                                  [loser refused "t2" :rejected]]]
                                   (let [execution (identity/execution-id (str "reopened-" label "-" (resolution/record-id b)))
                                         record (resolution/command-record b outcome now)
                                         window (live-xtdb/capture-policy-outcomes! fresh-node 8
                                                 #(publication/capture-framed-submissions! admit fresh-node
                                                    (fn [] (request! b true execution))))
                                         {:keys [observation capture]} (:result window)
                                         readback (publication/read-framed-submission-observation! admit observation)
                                         settlement (settlement! (:result capture))]
                                     (when *restart-control-facts*
                                       (recovery-store! :capture fresh-node (case label "original" :restart-reopened "copy" :restart-copy))
                                       (let [history-after (coverage/observe-local-processed-retained-clocked-inputs! fresh-node)]
                                         (swap! *restart-control-facts* update :attempts conj
                                                {:store label :requested b :execution-id execution
                                                 :settlement (select-keys settlement [:command-id :execution-id :resolution :outcome])
                                                 :projection (get-in settlement [:authoritative :projection])
                                                 :records (live-xtdb/q-from fresh-node ["SELECT * FROM gesso_commands WHERE _id = ?" (resolution/record-id b)])
                                                 :history-status (:status history-after) :same-history? (= sample history-after)
                                                 :same-rows? (= rows (selected-rows fresh-node tables))
                                                 :same-policy-events? (= events @policy-events)
                                                 :calls (count (:calls window)) :claims (count (:claims readback))
                                                 :events (count (:events capture)) :construction-count @construction-count
                                                 :recovery-count @recovered})))
                                     (is (= :returned (:outcome window) (:outcome capture)))
                                     (is (= :matched-local-policy-outcome-window (:policy-window window)))
                                     (is (= :matched-local-policy-window (:policy-window capture)))
                                     (is (live-xtdb/policy-capture-origin-matches? window fresh-node))
                                     (is (publication/framed-submission-origin-matches? admit observation fresh-node))
                                     (is (= capture (:capture readback)))
                                     (is (= [] (:calls window) (:events capture) (:claims readback)))
                                     (is (= expected (:resolution settlement)))
                                     (is (= execution (:execution-id settlement)))
                                     (is (= (:command-id b) (:command-id settlement)))
                                     (is (= (:outcome outcome) (:outcome settlement)))
                                     (is (= {:status :claimed :helper "helper-1"} (get-in settlement [:authoritative :projection])))
                                     (is (= {:command-id (:command-id b) :execution-id execution :status :replay :outcome outcome}
                                            (peek @projection-observations)))
                                     (is (= [record] (live-xtdb/q-from fresh-node ["SELECT * FROM gesso_commands WHERE _id = ?" (resolution/record-id b)])))
                                     (is (= sample (coverage/observe-local-processed-retained-clocked-inputs! fresh-node)))
                                     (is (= rows (selected-rows fresh-node tables)))
                                     (is (= events @policy-events))
                                     (is (= 2 @construction-count))
                                     (is (= 1 @recovered))))
                                 (finally (host/stop! fresh)))))]
                (try
                  (is (= 503 (:status (old-handler {:uri "/"}))))
                  (is (= :stopped (:status (lifecycle/status worker))))
                  (copy-closed-store! root copy-root)
                  (check! host-config "original")
                  (check! (assoc host-config :xtdb-config
                                 {:log [:local {:path (str copy-root "/log")}]
                                  :storage [:local {:path (str copy-root "/storage")}]}) "copy")
                  (finally (doseq [f (reverse (file-seq (.toFile copy-root)))] (io/delete-file f true))))))
            (when (and interleaved? (not persistent-recovery?))
              (is (= :worker-capture-host-retired
                     (trust-problem #(host/capture-worker-outcomes! started 1 (constantly nil)))))
              (is (host/worker-outcome-capture-matches? started (:worker-capture @restart*)))
              (doseq [foreign (:foreign-comparisons @restart*)]
                (let [contract (:worker-authority-contract @restart*)
                      subject (get-in contract [:scope :worker-subject])
                      r (host/qualify-worker-authority! started foreign subject)]
                  (is (= contract (observed-recovery/describe-worker-authority-contract! foreign admit subject)))
                  (is (= :worker-capture-host-retired (:reason r)))
                  (is (not-any? #(contains? r %) [:installation-binding :source-installation-binding])))
                (is (= :storage-trust-host-retired
                       (trust-problem #(host/adopt-storage-trust! started foreign))))
                (is (= :command-authority-host-retired
                       (trust-problem #(host/qualify-command-authority! started foreign))))
                (is (= :command-authority-host-retired
                       (trust-problem #(host/adopt-command-authority! started foreign)))))
              (let [reopen-config (assoc-in host-config [:storage-trust :policy :relation]
                                            :same-store-incarnation)
                    reopened-handle (check-reopened-recovery!
                                     assembly (fn [_] (g/html-response surface)) reopen-config
                                     tables admit mapped-source outcome-declarations policy-events @restart*)]
                ;; The copy selects lineage, never same-incarnation trust.
                (check-substituted-store! root assembly (fn [_] (g/html-response surface)) host-config
                                          tables admit mapped-source outcome-declarations policy-events
                                          (update @restart* :foreign-comparisons conj reopened-handle))))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(defn run-source-owned-claim-startup! [artifact-path]
  (check-assembled-recovery! false false true false false false false false artifact-path))

(def ^:dynamic *source-owned-claim-artifact* nil)

(defn check-source-owned-claim-startup-with-recorded-artifact! []
  ;; The ordinary JVM lane does not require the optional CLJS compiler.
  ;; With no externally built artifact this exercises only the receipt-to-
  ;; served-byte relation, never the compiler. The documented strict lane
  ;; binds the output of boot/build-browser! instead.
  (if *source-owned-claim-artifact*
    (run-source-owned-claim-startup! *source-owned-claim-artifact*)
    (fixture/with-temp-dir
     (fn [dir]
       (let [path (fixture/child-path dir "claim.js")]
         (spit path "/* opaque JVM test artifact, not a browser build */")
         (browser-build/record-generated-artifact!
          (browser-entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
         (run-source-owned-claim-startup! path))))))

(deftest source-owned-claim-startup-with-recorded-artifact
  (check-source-owned-claim-startup-with-recorded-artifact!))

(deftest source-owned-claim-retries-after-installation-failure
  (binding [*fail-after-claim-installation* true]
    (check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest command-authentication-premises-are-exact-and-unaccepted
  (let [describe #'observed-recovery/command-authentication-premises
        execution (random-uuid)
        origin (fn [principal command attempt tx]
                 {:principal (identity/principal principal) :command-id (identity/command-id command)
                  :execution-id (identity/execution-id attempt) :operation :fixture/claim
                  :origin :registered-server-invocation
                  :authentication :conditional-on-trusted-principal-resolver :selected-tx-id tx})
        origins [(origin "one" "c1" "e1" 1) (origin "two" "c2" execution 2)
                 (origin "two" "c2" execution 3)]
        entry {:scope {:publication-source-id "claim" :historical-cut {:payload-fingerprint "fixture"}}
               :command-observation-ref "original-cut"
               :judgment-subject {:catalog-id :fixture/claim :selected-operations [:accept :accept :refuse]}
               :original-recovery {:selected-tx-ids [1 2 3] :selected-commitments [:committed :aborted :committed]
                                   :command-origin-correspondence :matched-issued-command-bindings
                                   :selected-command-origins origins
                                   :abort-recovery-execution :same-observed-execution}}
        r (describe entry)]
    (is (= r (describe (assoc-in entry [:scope :retained-acquisition-ref] "different-target"))))
    (is (= origins (:selected-command-origins r)))
    (is (= [:uuid (str execution)]
           (get-in r [:scope :selected-command-origins 1 :execution-id :gesso.choreo.identity/value])))
    (is (= :same-observed-execution (get-in r [:scope :abort-recovery-execution])))
    (let [path [:original-recovery :selected-command-origins 1]]
      (doseq [changed (concat [(assoc-in entry path nil)
                               (assoc-in entry [:original-recovery :abort-recovery-execution] :distinct-observed-executions)]
                              (map (fn [[k v]] (assoc-in entry (conj path k) v))
                                   {:principal (identity/principal "other")
                                    :command-id (identity/command-id "other")
                                    :execution-id (identity/execution-id (str execution))
                                    :operation :fixture/other :origin :other/origin
                                    :authentication :authenticated :selected-tx-id 4})
                              [(assoc-in entry (conj path :execution-id)
                                         (identity/execution-id [:uuid (str execution)]))])]
        (let [other (describe changed)]
          (is (not-any? (:open-premise-fingerprints r) (:open-premise-fingerprints other)))
          (is (= :not-established (:command-authentication other)))
          (is (= :not-performed (:premise-acceptance other))))))
    (doseq [changed [(assoc entry :command-observation-ref "different-cut")
                     (assoc-in entry [:scope :publication-source-id] "other-source")
                     (assoc-in entry [:scope :historical-cut :payload-fingerprint] "different-content")
                     (assoc-in entry [:judgment-subject :catalog-id] :fixture/other)
                     (assoc-in entry [:original-recovery :selected-tx-ids] [1 2 4])
                     (assoc-in entry [:original-recovery :command-origin-correspondence] :partial-issued-command-bindings)]]
      (let [other (describe changed)]
        (is (not-any? (:open-premise-fingerprints r) (:open-premise-fingerprints other)))
        (is (= :not-established (:command-authentication other)))
        (is (= :not-performed (:premise-acceptance other)))))
    (let [absent (describe (update entry :original-recovery assoc
                                   :command-origin-correspondence :not-observed
                                   :selected-command-origins [nil nil nil]
                                   :abort-recovery-execution :not-observed))]
      (is (= :not-observed (get-in absent [:scope :origin-correspondence])))
      (is (= [nil nil nil] (:selected-command-origins absent)))
      (is (= [nil nil nil] (get-in absent [:scope :selected-command-origins])))
      (is (= :not-observed (get-in absent [:scope :abort-recovery-execution])))
      (is (= 2 (count (:obligations absent))))
      (is (every? #(= :open (:discharge-state %)) (:obligations absent)))
      (is (= :not-established (:command-authentication absent))))))

(deftest worker-deadline-projection-is-provider-specific
  (let [project #'worker-envelope/provider-worker-ops
        deadline (java.time.Instant/parse "2026-11-26T20:00:00.123456789Z")
        encoded (java.time.Instant/parse "2026-11-26T20:00:00.123456Z")
        old-deadline (java.time.Instant/parse "2026-11-26T19:59:00.123456789Z")
        ops [["old guard" old-deadline]
             ["ASSERT CURRENT_TIMESTAMP < ?" deadline]
             ["ASSERT CURRENT_TIMESTAMP + INTERVAL '5' MINUTE >= ?" deadline]
             [:put-docs :gesso_live_outbox {:gesso.live.outbox/lease-until deadline
                                          :fixture/other old-deadline}]]
        expected (-> ops (assoc-in [1 1] encoded) (assoc-in [2 1] encoded)
                     (assoc-in [3 2 :gesso.live.outbox/lease-until] encoded))]
    (is (= expected (project :lease-acquisition ops)))
    (is (= expected (project :expired-lease-reclamation ops)))
    (is (= ops (project :dispatch-acknowledgment ops)))
    (is (nil? (project :lease-acquisition (assoc-in ops [1 1] encoded))))
    (is (nil? (project :lease-acquisition (assoc-in ops [2 0] "unexpected guard"))))))

(deftest worker-authentication-premises-bind-original-maintenance
  (let [describe #'observed-recovery/worker-authentication-premises
        intent (random-uuid)
        lifecycle (random-uuid)
        selected [{:tx-id 2 :intent-id intent :maintenance :lease-acquisition}
                  {:tx-id 3 :intent-id intent :maintenance :dispatch-acknowledgment}]
        observed (mapv #(assoc % :committed? true :system-time (java.time.Instant/parse "2026-11-26T20:00:00.123456Z")
                               :worker-origin {:source-id "claim" :worker-id "worker" :lifecycle-ref lifecycle
                                               :cycle-number 2 :maintenance (:maintenance %)
                                               :origin :scheduled-local-cycle :authentication :not-established
                                               :call-chain :matched-scheduled-maintenance}) selected)
        receipt {:intent-id intent :lease-id (random-uuid) :worker-id "worker"
                 :receipt-id (random-uuid) :adapter :gesso.live/synchronous-source
                 :result :accepted :evidence :matched-local-delivery-handoff}
        acceptance (merge (select-keys receipt [:intent-id :lease-id :worker-id :receipt-id])
                          {:source-id "claim" :source-instance-id (random-uuid) :count 1
                           :statuses [:emitted] :evidence :matched-synchronous-source-return})
        observed (-> observed (assoc-in [1 :local-dispatch-receipt] receipt)
                     (assoc-in [1 :local-source-acceptance] acceptance))
        entry {:scope {:publication-source-id "claim" :historical-cut {:payload-fingerprint "fixture"}}
               :command-observation-ref "original-cut"
               :judgment-subject {:catalog-id :fixture/claim :selected-operations [:accept :accept :refuse]}
               :original-recovery {:selected-tx-ids [1 4 5] :selected-commitments [:committed :aborted :committed]
                                   :intervening-maintenance selected
                                   :worker-observation-provenance :matched-local-issued-host-capture
                                   :worker-correspondence {:selected-maintenance observed
                                                           :dispatch-receipt-correspondence :matched-local-handoff-retained-acknowledgments
                                                           :source-acceptance-correspondence :matched-local-source-return-retained-acknowledgments}}}
        r (describe entry)
        fingerprints (:open-premise-fingerprints r)]
    (is (= r (describe (assoc-in entry [:scope :retained-acquisition-ref] "new-target"))))
    (is (= 3 (count fingerprints)))
    (is (= :matched-local-source-return-retained-acknowledgments
           (get-in r [:scope :source-acceptance-correspondence])))
    (is (= [nil (-> acceptance (update :intent-id str) (update :lease-id str) (update :receipt-id str)
                    (update :source-instance-id #(vector :uuid (str %))))]
           (mapv :local-source-acceptance (get-in r [:scope :observed-maintenance]))))
    (is (= :matched-local-handoff-retained-acknowledgments (get-in r [:scope :dispatch-receipt-correspondence])))
    (is (= [nil (-> receipt (update :intent-id str) (update :lease-id str) (update :receipt-id str))]
           (mapv :local-dispatch-receipt (get-in r [:scope :observed-maintenance]))))
    (is (= :not-established (:worker-authentication r) (:dispatch-authentication r)))
    (is (= :not-performed (:premise-acceptance r)))
    (is (every? #(= :open (:discharge-state %)) (:obligations r)))
    (doseq [changed [(assoc entry :command-observation-ref "other-cut")
                     (assoc-in entry [:scope :publication-source-id] "other-source")
                     (assoc-in entry [:scope :historical-cut :payload-fingerprint] "other-content")
                     (assoc-in entry [:judgment-subject :catalog-id] :fixture/other)
                     (assoc-in entry [:original-recovery :selected-tx-ids] [1 4 6])
                     (assoc-in entry [:original-recovery :intervening-maintenance 0 :intent-id] (random-uuid))
                     (update-in entry [:original-recovery :intervening-maintenance] #(vec (reverse %)))
                     (assoc-in entry [:original-recovery :worker-correspondence :selected-maintenance 0 :worker-origin :lifecycle-ref] (random-uuid))
                     (assoc-in entry [:original-recovery :worker-correspondence :selected-maintenance 0 :worker-origin :cycle-number] 3)
                     (assoc-in entry [:original-recovery :worker-correspondence :selected-maintenance 0 :system-time] (java.time.Instant/parse "2026-11-26T20:00:01Z"))]]
      (let [other (describe changed)]
        (is (not-any? fingerprints (:open-premise-fingerprints other)))
        (is (= :not-established (:worker-authentication other) (:dispatch-authentication other)))
        (is (= :not-performed (:premise-acceptance other)))))
    (let [receipt-path [:original-recovery :worker-correspondence :selected-maintenance 1 :local-dispatch-receipt]]
      (doseq [changed (concat [(update-in entry (pop receipt-path) dissoc :local-dispatch-receipt)
                               (assoc-in entry [:original-recovery :worker-correspondence :dispatch-receipt-correspondence] :not-established)]
                              (map (fn [[k v]] (assoc-in entry (conj receipt-path k) v))
                                   {:intent-id (random-uuid) :lease-id (random-uuid) :receipt-id (random-uuid)
                                    :worker-id "other-worker" :adapter :other/source :result :rejected :evidence :other/evidence}))]
        (let [other (describe changed)]
          (is (not-any? fingerprints (:open-premise-fingerprints other)))
          (is (= :not-established (:worker-authentication other) (:dispatch-authentication other)))
          (is (= :not-performed (:premise-acceptance other))))))
    (let [path [:original-recovery :worker-correspondence :selected-maintenance 1 :local-source-acceptance]]
      (doseq [changed (concat [(update-in entry (pop path) dissoc :local-source-acceptance)
                               (assoc-in entry [:original-recovery :worker-correspondence :source-acceptance-correspondence] :not-established)]
                              (map (fn [[k v]] (assoc-in entry (conj path k) v))
                                   {:intent-id (random-uuid) :lease-id (random-uuid) :receipt-id (random-uuid)
                                    :worker-id "other" :source-id "other" :source-instance-id (str (:source-instance-id acceptance))
                                    :count 2 :statuses [:queued] :evidence :other/evidence}))]
        (let [other (describe changed)]
          (is (not-any? fingerprints (:open-premise-fingerprints other)))
          (is (= :not-established (:worker-authentication other) (:dispatch-authentication other)))
          (is (= :not-performed (:premise-acceptance other))))))
    (let [absent (describe (update entry :original-recovery #(-> % (dissoc :worker-correspondence)
                                                                  (assoc :worker-observation-provenance :not-established))))
          acquisition-only (describe (update entry :original-recovery assoc :intervening-maintenance [(first selected)]
                                             :worker-correspondence {:selected-maintenance [(first observed)]}))
          adjacent (describe (update entry :original-recovery dissoc :intervening-maintenance
                                     :worker-correspondence :worker-observation-provenance))]
      (is (= 3 (count (:obligations absent))))
      (is (empty? (get-in absent [:scope :observed-maintenance])))
      (is (= :not-established (get-in absent [:scope :dispatch-receipt-correspondence])))
      (is (= :not-established (get-in absent [:scope :source-acceptance-correspondence])))
      (is (= :not-established (get-in absent [:scope :worker-observation-provenance])))
      (is (= :not-established (:worker-authentication absent) (:dispatch-authentication absent)))
      (is (not-any? fingerprints (:open-premise-fingerprints absent)))
      (is (= 2 (count (:obligations acquisition-only))))
      (is (= :not-applicable (:dispatch-authentication acquisition-only)))
      (is (empty? (:obligations adjacent)))
      (is (= :not-applicable (:worker-authentication adjacent) (:dispatch-authentication adjacent)))
      (is (empty? (:open-premise-fingerprints adjacent))))
    (let [qualify #'observed-recovery/describe-worker-authority-subject
          entry (update-in entry [:original-recovery :worker-correspondence]
                           assoc :worker-lineage-correspondence :matched-issued-managed-lineage
                           :maintenance-correspondence :matched-issued-worker-retained-transactions
                           :retained-payload-fingerprint "fixture")
          adjacent (update entry :original-recovery dissoc :intervening-maintenance
                           :worker-correspondence :worker-observation-provenance)
          acquisition (-> entry
                          (assoc-in [:original-recovery :intervening-maintenance] [(first selected)])
                          (update-in [:original-recovery :worker-correspondence]
                                     assoc :selected-maintenance [(first observed)]
                                     :dispatch-receipt-correspondence :not-applicable
                                     :source-acceptance-correspondence :not-applicable))
          contract (fn [e]
                     (let [worker (describe e)]
                       (qualify worker (get-in e [:original-recovery :worker-correspondence]) (:scope worker))))]
      (doseq [[e kind ids worker-state dispatch-state original-count]
              [[adjacent :adjacent [] :not-applicable :not-applicable 0]
               [acquisition :maintenance-only [:reference-worker-authority/worker-identity]
                :not-established :not-applicable 2]
               [entry :acknowledged [:reference-worker-authority/worker-identity
                                     :reference-worker-authority/source-acceptance]
                :not-established :not-established 3]]]
        (let [r (contract e)]
          (is (= :open-worker-authority-contract (:status r)))
          (is (= kind (get-in r [:scope :history-kind])))
          (is (= ids (mapv #(get-in % [:assumption :id]) (:obligations r))))
          (is (= (count ids) (count (:open-premise-fingerprints r))))
          (is (= original-count (count (get-in r [:scope :original-worker-premises]))))
          (is (= worker-state (:worker-authentication r)))
          (is (= dispatch-state (:dispatch-authentication r)))
          (is (= :not-performed (:premise-acceptance r) (:proof-discharge r)))
          (is (= :not-established (:durable-delivery r) (:browser-receipt r)))
          (is (= :none (:authority r)))
          (is (= :not-issued (:certificate r)))
          (is (every? #(= :open (:discharge-state %)) (:obligations r)))))
      (doseq [bad [(update entry :original-recovery dissoc :worker-correspondence)
                   (assoc-in entry [:original-recovery :worker-correspondence :retained-payload-fingerprint] "other")
                   (update-in entry [:original-recovery :worker-correspondence :selected-maintenance 1] dissoc :local-source-acceptance)
                   (assoc-in acquisition [:original-recovery :worker-correspondence :selected-maintenance 0 :local-source-acceptance] acceptance)
                   (assoc-in acquisition [:original-recovery :worker-correspondence :source-acceptance-correspondence] :not-established)
                   (assoc-in acquisition [:original-recovery :worker-correspondence :selected-maintenance 0 :tx-id] 42)
                   (assoc-in adjacent [:original-recovery :worker-correspondence] {})]]
        (let [r (contract bad)]
          (is (= :incomplete-issued-worker-authority-subject (:reason r)))
          (is (not (contains? r :obligations)))))
      (is (not-any? (:open-premise-fingerprints (contract acquisition))
                    (:open-premise-fingerprints (contract entry)))))))
