(ns gesso.assurance.claim-rollback-fixture
  "Retained-store rollback to the previously accepted Claim artifact."
  (:require [clojure.java.io :as io]
            [clojure.test :as t :refer [is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.acknowledgment :as acknowledgment]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.history-coverage :as audit]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [ring.util.codec :as codec])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.time Duration Instant]
           [java.util Arrays]))

(defn- snapshot [node tables]
  {:rows (into {} (map (fn [table] [table (set (xtdb/q-from node (str "SELECT *, _system_from, _system_to FROM " (name table) " FOR ALL SYSTEM_TIME")))])) tables)
   :schema (into #{} (filter #(contains? (set (map name tables)) (:table-name %)))
                 (xtdb/q-from node "SELECT table_name, column_name, data_type FROM information_schema.columns WHERE table_schema = 'public'"))})

(defn- outbox [node]
  (set (xtdb/q-from node "SELECT * FROM gesso_live_outbox")))

(defn- await-initial-cycle! [worker]
  (let [deadline (+ (System/nanoTime) 30000000000)]
    (loop []
      (let [{:keys [status cycles in-cycle? cursor stop-requested?] :as state}
            (lifecycle/status worker)]
        (cond
          (and (= :idle status) (pos? cycles) (not in-cycle?)
               (nil? cursor) (not stop-requested?)) state
          (or stop-requested? (not (#{:starting :waiting-for-activation :running :idle} status))
              (>= (System/nanoTime) deadline))
          (throw (ex-info "Restored worker did not complete its initial scan." state))
          :else (do (Thread/sleep 10) (recur)))))))

(defn- request [base path]
  (-> (HttpRequest/newBuilder (URI/create (str base path)))
      (.timeout (Duration/ofSeconds 30))
      (.header "fixture-principal" "helper-1")))

(defn- post-wire! [client base wire gate recovery?]
  (let [req (request base "/operations/request/claim")]
    (when recovery? (.header req "x-gesso-recovery-only" "true"))
    (.send client (-> req
                      (.header "fixture-gate" gate)
                      (.header "x-gesso-proving-csrf" "boot-csrf")
                      (.header "content-type" "application/x-www-form-urlencoded")
                      (.POST (HttpRequest$BodyPublishers/ofString
                              (codec/form-encode {transport/command-parameter (pr-str wire)})))
                      .build) (HttpResponse$BodyHandlers/ofString))))

(defn- refused! [status response]
  (is (= status (.statusCode response)))
  (is (= "Command request not admitted." (.body response)))
  (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") ""))))

(def ^:dynamic *failed-candidate-artifact* nil)
(def ^:dynamic *late-effect* nil)

(defn with-late-effect!
  "Interrupt the original worker after real source acceptance and exact
   acknowledgment construction, before its provider submission. On the
   restored worker's reclaimed lease replay the retained effect at the
   actual retired/current writer boundaries, then allow the original CAS."
  [f]
  (let [captured (promise) checked (promise)
        seam #'acknowledgment/execute-maintenance!
        original @seam
        counters t/*report-counters*
        testing-vars t/*testing-vars*]
    (binding [*late-effect* {:captured captured :checked checked}]
      (with-redefs-fn
        {seam (fn [node maintenance ops submission]
                (cond
                  (= "assembled-recovery" (:worker-id submission))
                  (do
                    (when-not (deliver captured {:node node :adapter (xtdb/adapter-connectable! node)
                                                :ops ops :submission submission})
                      (throw (ex-info "Unexpected second predecessor acknowledgment" {})))
                    (throw (ex-info "Interrupt after source acceptance, before acknowledgment" {})))

                  (and (= "rollback-restored" (:worker-id submission))
                       (= (:intent-id submission) (get-in @captured [:submission :intent-id])))
                  (binding [t/*report-counters* counters t/*testing-vars* testing-vars]
                    (let [{old-node :node old-adapter :adapter old-ops :ops old :submission} @captured
                          before (outbox node)
                          history (coverage/observe-local-processed-retained-replay-inputs! node)
                          leased (first (filter #(= (:intent-id old) (:xt/id %)) before))]
                      (is (not (identical? node old-node)))
                      (is (= :dispatch-acknowledgment maintenance))
                      (is (= :observed (:status history)))
                      (is (= :leased (:gesso.live.outbox/status leased)))
                      (is (= (:lease-id submission) (:gesso.live.outbox/lease-id leased)))
                      (is (= (:worker-id submission) (:gesso.live.outbox/lease-owner leased)))
                      (is (not= (:lease-id old) (:lease-id submission)))
                      (is (not= (get-in old [:receipt :receipt-id]) (get-in submission [:receipt :receipt-id])))
                      (doseq [submit [xtdb/execute-tx! xtdb/submit-tx!]]
                        (is (= :owned-submission-retired
                               (:reason (fixture/error-data #(submit old-node old-ops)))))
                        (is (= :invalid-adapter-connectable
                               (:reason (fixture/error-data #(submit old-adapter old-ops))))))
                      (is (= :stale-lease
                             (:reason (fixture/error-data #(acknowledgment/acknowledge-dispatch! node old)))))
                      ;; Even a newly issued adapter cannot launder the retired
                      ;; operation footprint into the current managed lineage.
                      (is (= :submission-policy-refused
                             (:reason (fixture/error-data #(xtdb/execute-tx! (xtdb/adapter-connectable! node) old-ops)))))
                      (is (= before (outbox node)))
                      (is (= history (coverage/observe-local-processed-retained-replay-inputs! node)))
                      (let [result (original node maintenance ops submission)]
                        (deliver checked {:old old :successor submission :result result})
                        result)))

                  :else (original node maintenance ops submission)))}
        f))))

(defn- await-late-effect! [worker]
  (when *late-effect*
    (let [capture (deref (:captured *late-effect*) 20000 nil)
          deadline (+ (System/nanoTime) 10000000000)]
      (when-not capture (throw (ex-info "Predecessor acknowledgment not reached" {})))
      (loop []
        (let [state (lifecycle/status worker)]
          (if (= :failed (:status state))
            (do (is (= :gesso.live.outbox/cycle-interrupted (get-in state [:failure :error/type])))
                (is (= :reported (get-in state [:failure :source-acceptance])))
                (is (= :gesso.live.outbox/post-dispatch-ack-unknown (get-in state [:failure :original-error/type])))
                (is (= (:intent-id (:submission capture)) (get-in state [:failure :in-flight :intent-id])))
                capture)
            (if (< (System/nanoTime) deadline)
              (do (Thread/sleep 10) (recur))
              (throw (ex-info "Predecessor worker did not fail" state)))))))))

(defn- intent-content [row]
  (into {} (remove (comp nil? val))
        (dissoc row :gesso.live.outbox/status :gesso.live.outbox/lease-id
                :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until
                :gesso.live.outbox/dispatch-receipt-id :gesso.live.outbox/dispatch-adapter)))

(defn- check-retired! [system adapter & [expected-status]]
  (let [node (:xtdb/connectable system)
        worker (get system managed/handle-key)
        ;; Use the issued capability, not the raw provider handle.
        ops [[:put-docs :requests {:xt/id "retired-owner-probe" :status :open}]]]
    (is (= 503 (:status ((:biff.ring/handler system)
                         {:request-method :post :uri "/operations/request/claim"}))))
    (let [retired (lifecycle/status worker)]
      (is (= (or expected-status :stopped) (:status retired)))
      (doseq [restart! [lifecycle/restart-recorded! lifecycle/restart-after-acquisition!
                        lifecycle/restart-with-redelivery!]]
        (is (= :retired-lifecycle
               (:reason (fixture/error-data #(restart! worker {:worker-id "forbidden-rollback-restart"}))))))
      (is (= retired (lifecycle/status worker))))
    (is (live/closed? (:gesso.live/system system)))
    (is ((:drained? (get system host/listener-key))))
    (is (nil? (xtdb/current-submission-policy-token node)))
    (doseq [submit [xtdb/execute-tx! xtdb/submit-tx!]]
      (is (= :invalid-adapter-connectable
             (:reason (fixture/error-data #(submit adapter ops)))))
      (is (= :owned-submission-retired
             (:reason (fixture/error-data #(submit node ops))))))
    (is (= :owned-submission-retired
           (:reason (fixture/error-data #(xtdb/register-submission-policy! node (constantly true))))))))

(defn- fail-installed-candidate! [start options before tables pending original-cut calls invocations]
  (let [captured (atom nil)
        started (atom nil)]
    (try
      (let [err (with-redefs [host/start!
                              (fn [assembly delegate config & startup-checks]
                                (let [qualify! (:pre-traffic-check! config)]
                                  (apply start assembly delegate
                                         (assoc config :pre-traffic-check!
                                                (fn [system]
                                                  (let [node (:xtdb/connectable system)
                                                        worker (get system managed/handle-key)]
                                                    (reset! captured {:system system
                                                                      :adapter (xtdb/adapter-connectable! node)
                                                                      :token (xtdb/current-submission-policy-token node)})
                                                    (is (true? (qualify! system)))
                                                    (is (= before (snapshot node tables)))
                                                    (is (= pending (outbox node)))
                                                    (is (= original-cut (coverage/observe-local-processed-retained-replay-inputs! node)))
                                                    (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                                                    (is (zero? (:cycles (lifecycle/status worker))))
                                                    (with-open [client (HttpClient/newHttpClient)]
                                                      (let [base (get-in system [host/listener-key :base-url])
                                                            response (.send client (.build (request base "/claim-observer"))
                                                                            (HttpResponse$BodyHandlers/ofString))]
                                                        (is (= (:http-port options) (get-in system [host/listener-key :port])))
                                                        (is (= 503 (.statusCode response)))))
                                                    ;; Refuse after actual installation inspection.
                                                    false))) startup-checks)))]
                  (fixture/error-data #(reset! started (boot/start! (assoc-in options [:worker-options :worker-id] "failed-installed-candidate")))))
            {:keys [system adapter]} @captured]
        (is (= :pre-traffic-check-not-accepted (:reason err)))
        (is (some? system))
        (is (nil? @started))
        (is (zero? (:cycles (lifecycle/status (get system managed/handle-key)))))
        (check-retired! system adapter)
        (is (= calls @invocations))
        @captured)
      (finally (when @started (boot/stop! @started))))))

(defn exercise!
  "Stop a committed host whose response was lost; reject an invalid candidate
   and reopen the original store with the original supported artifact. check!
   consumes each actual recovery response and its correlated attempt while
   the new owner remains live. Retain the original wire, not just its ID."
  [running options original-wire recovery-command invocations submission-mode check!]
  (let [old (:system running) node (:xtdb/connectable old)
        original-command (protocol/wire->command original-wire)
        recovery-wire (protocol/command->wire recovery-command)
        old-token (xtdb/current-submission-policy-token node)
        old-adapter (xtdb/adapter-connectable! node)
        old-worker (get old managed/handle-key)
        late (await-late-effect! old-worker)
        listener (get old host/listener-key)
        original-base (:base-url listener)
        options (assoc options :http-port (:port listener))
        tables (into #{:gesso_commands :request_assignments :gesso_transition_evidence
                       :gesso_initializations :gesso_publication_manifests} (map second) (:initializer options))
        before (snapshot node tables)
        pending (outbox node)
        ids (set (map :xt/id pending))
        original-cut (coverage/observe-local-processed-retained-replay-inputs! node)
        calls @invocations
        artifact (get-in running [:installation :artifact])
        root (get-in running [:installation :initialization-root])
        bytes (Files/readAllBytes (.toPath (io/file (:artifact-path options))))
        candidate-options (cond-> options
                            *failed-candidate-artifact* (assoc :artifact-path *failed-candidate-artifact*))
        candidate-receipt (when *failed-candidate-artifact*
                            (let [candidate (boot/prepare-candidate! candidate-options)]
                              (is (= (get-in running [:browser-receipt :stamp])
                                     (get-in candidate [:receipt :stamp])))
                              (is (not (Files/isSameFile (.toPath (io/file (:artifact-path options)))
                                                         (.toPath (io/file *failed-candidate-artifact*)))))
                              (:receipt candidate)))
        start host/start!]
    (is (= (dissoc original-wire :execution-id) (dissoc recovery-wire :execution-id)))
    (is (not= (:execution-id original-wire) (:execution-id recovery-wire)))
    (is (= (dissoc original-command :execution-id) (dissoc recovery-command :execution-id)))
    (is (seq (:schema before)))
    (is (seq ids))
    (if late
      (let [leased (first (filter #(= :leased (:gesso.live.outbox/status %)) pending))
            submission (:submission late)]
        (is (= {:leased 1 :pending (dec (count ids))}
               (frequencies (map :gesso.live.outbox/status pending))))
        (is (= (:intent-id submission) (:xt/id leased)))
        (is (= (:lease-id submission) (:gesso.live.outbox/lease-id leased)))
        (is (nil? (:gesso.live.outbox/dispatch-receipt-id leased))))
      (is (every? #(= :pending (:gesso.live.outbox/status %)) pending)))
    (is (= :observed (:status original-cut)))
    (is (if late (pos? (:cycles (lifecycle/status old-worker))) (= 1 (:cycles (lifecycle/status old-worker)))))
    (is (= (set (map name tables)) (set (map :table-name (:schema before)))))
    (boot/stop! running)
    (check-retired! old old-adapter (when late :failed))
    (is (nil? (xtdb/current-submission-policy-token node)))
    (is (= (if late :failed :stopped) (:status (lifecycle/status old-worker))))
    (fixture/with-temp-dir
     (fn [dir]
       (let [bad (fixture/child-path dir "failed-candidate.js")
             starts (atom 0)]
         (spit bad "/* candidate before corruption */")
         (build/record-generated-artifact! (entrypoint/compile-browser-assembly! (boot/browser-declaration)) bad)
         (spit bad "/* changed candidate bytes */")
         (let [err (with-redefs [host/start! (fn [& _] (swap! starts inc) (throw (ex-info "Unexpected provider start" {})))]
                     (try (boot/start! (assoc options :artifact-path bad)) nil
                          (catch clojure.lang.ExceptionInfo e (ex-data e))))]
           (is (= :candidate/browser-artifact (:candidate-requirement err)))
           (is (= :generated-artifact-content-mismatch (:error/kind err)))
           (is (zero? @starts))
           (is (= calls @invocations))))))
    ;; The compiled lane can insert an honestly built incompatible candidate
    ;; into the rollback sequence after the original command has committed.
    ;; It must fail before acquiring the retained store, not merely on replay.
    (when-let [path (System/getenv "GESSO_CLAIM_INCOMPATIBLE_ARTIFACT")]
      (let [manifest (entrypoint/compile-browser-assembly! (boot/browser-declaration))
            version "unsupported-predecessor"
            receipt (with-redefs [protocol/version version]
                      (build/verify-generated-artifact! manifest path))
            starts (atom 0)
            err (with-redefs [host/start! (fn [& _]
                                           (swap! starts inc)
                                           (throw (ex-info "Unexpected incompatible provider start" {})))]
                  (fixture/error-data #(boot/start! (assoc options :artifact-path path))))]
        (is (= version (get-in receipt [:stamp :optimistic-wire-version])))
        (is (= (dissoc (get-in running [:browser-receipt :stamp]) :optimistic-wire-version)
               (dissoc (:stamp receipt) :optimistic-wire-version)))
        (is (not= (get-in running [:browser-receipt :artifact]) (:artifact receipt)))
        (is (= :candidate/browser-artifact (:candidate-requirement err)))
        (is (= :artifact-stamp-correspondence-failed (:error/kind err)))
        (is (= [{:kind :browser-artifact-field-mismatch :field :optimistic-wire-version
                 :current protocol/version :generated version}]
               (mapv #(dissoc % :message) (get-in err [:correspondence :errors]))))
        (is (zero? @starts))
        (is (= calls @invocations))))
    (let [{candidate :system candidate-adapter :adapter candidate-token :token}
          (fail-installed-candidate! start candidate-options before tables pending original-cut calls invocations)
          checks (atom 0)
          retained (atom nil)
          ;; Let the predecessor's physically recorded lease expire before the
          ;; successor opens. Its acquisition still needs XTDB's time guard.
          _ (when late
              (let [leased (first (filter #(= :leased (:gesso.live.outbox/status %)) pending))
                    deadline (.toInstant (:gesso.live.outbox/lease-until leased))
                    limit (+ (System/nanoTime) 20000000000)]
                (loop []
                  (when (.isBefore (Instant/now) deadline)
                    (when (>= (System/nanoTime) limit)
                      (throw (ex-info "Predecessor lease did not expire" {:deadline deadline})))
                    (Thread/sleep 20) (recur)))))
          restored (with-redefs [host/start!
                                 (fn [assembly delegate config & startup-checks]
                                   (let [qualify! (:pre-traffic-check! config)]
                                     (apply start assembly delegate
                                            (assoc config :pre-traffic-check!
                                                   (fn [system]
                                                     (let [new-node (:xtdb/connectable system)
                                                           token (xtdb/current-submission-policy-token new-node)]
                                                       (is (true? (qualify! system)))
                                                       (is (not (identical? node new-node)))
                                                       (is (some? token))
                                                       (is (not (identical? old-token token)))
                                                       (is (not (identical? candidate-token token)))
                                                       (is (not (identical? (:xtdb/connectable candidate) new-node)))
                                                       (is (= :open (:phase (xtdb/owned-submission-policy-state new-node token))))
                                                       (is (= before (snapshot new-node tables)))
                                                       (is (= pending (outbox new-node)))
                                                       (is (zero? (:cycles (lifecycle/status (get system managed/handle-key)))))
                                                       (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
                                                       (let [history (coverage/observe-local-processed-retained-replay-inputs! new-node)]
                                                         (is (= :observed (:status history)) (pr-str (select-keys history [:status :reason])))
                                                         (is (= original-cut history))
                                                         (reset! retained history))
                                                       (swap! checks inc)
                                                       true))) startup-checks)))]
                     (boot/start! (cond-> (assoc-in options [:worker-options :worker-id] "rollback-restored")
                                    late (assoc-in [:worker-options :lease-millis] 60000))))
          new-node (get-in restored [:system :xtdb/connectable])
          base (get-in restored [:system host/listener-key :base-url])]
      (try
        (is (= 1 @checks))
        (is (= original-base base))
        (is (= original-base (get-in candidate [host/listener-key :base-url])))
        (is (some? candidate-token))
        (is (not (identical? old-token candidate-token)))
        (is (= root (get-in restored [:installation :initialization-root])))
        (is (= artifact (get-in restored [:installation :artifact])))
        (is (= (:browser-receipt running) (:browser-receipt restored)))
        (when candidate-receipt
          (is (= candidate-receipt (:receipt (boot/prepare-candidate! candidate-options)))))
        (is (= (:candidate-report running) (:candidate-report restored)))
        (is (= 503 (:status ((:biff.ring/handler old) {:uri "/claim-observer"}))))
        (let [worker (get-in restored [:system managed/handle-key])
              done (await-initial-cycle! worker)
              terminal (outbox new-node)
              after (coverage/observe-local-processed-retained-replay-inputs! new-node)
              prefix (:replay-inputs @retained)
              history (:replay-inputs after)
              suffix (vec (drop (count prefix) history))
              checked (audit/audit! new-node (:admission options) 128)
              maintenance (filterv #(contains? (set (map :tx-id suffix)) (:tx-id %)) (:steps checked))]
          (is (= :observed (:status after)))
          (is (= prefix (vec (take (count prefix) history))))
          (is (= (* 2 (count ids)) (count suffix) (count maintenance)))
          (is (= :observed-interval-checked (:status checked)))
          (is (= (mapv :tx-id suffix) (mapv :tx-id maintenance)))
          (is (every? #(and (= :verified-infrastructure-transition (:classification %))
                            (= :matched (:worker-envelope %)) (true? (:committed? %))) maintenance))
          (is (= ids (set (map :intent-id maintenance))))
          (is (= (frequencies (concat (repeat (- (count ids) (if late 1 0)) :lease-acquisition)
                                      (when late [:expired-lease-reclamation])
                                      (repeat (count ids) :dispatch-acknowledgment)))
                 (frequencies (map :maintenance maintenance))))
          (when late
            (let [{:keys [old successor result]} (deref (:checked *late-effect*) 1000 nil)
                  row (first (filter #(= (:intent-id old) (:xt/id %)) terminal))]
              (is (= (:submission late) old))
              (is (= (:lease-id successor) (:gesso.live.outbox/lease-id row)))
              (is (= (get-in successor [:receipt :receipt-id]) (:gesso.live.outbox/dispatch-receipt-id row)))
              (is (= (:intent-id old) (:intent-id successor)))
              (is (some? (:tx-result result)))
              (is (not (contains? (set (map :gesso.live.outbox/dispatch-receipt-id terminal))
                                  (get-in old [:receipt :receipt-id]))))))
          (is (every? (fn [[a b]]
                        (and (= (:intent-id a) (:intent-id b))
                             (= (if (= (:intent-id a) (get-in late [:submission :intent-id]))
                                  :expired-lease-reclamation :lease-acquisition) (:maintenance a))
                             (= :dispatch-acknowledgment (:maintenance b))))
                      (partition 2 maintenance)))
          (is (= (count ids) (:total-dispatch-accepted done)))
          (is (= ids (set (map :xt/id terminal))))
          (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) terminal))
          (is (= (set (map intent-content pending)) (set (map intent-content terminal))))
          (is (= #{"rollback-restored"} (set (map :gesso.live.outbox/lease-owner terminal))))
          (is (= (count ids) (count (set (map :gesso.live.outbox/lease-id terminal)))))
          (is (= (count ids) (count (set (map :gesso.live.outbox/dispatch-receipt-id terminal)))))
          (is (every? #(and (uuid? (:gesso.live.outbox/lease-id %))
                            (uuid? (:gesso.live.outbox/dispatch-receipt-id %))) terminal))
          ;; Exercise both retired writer paths after the restored generation
          ;; has actually processed the retained work, not only before restart.
          (check-retired! old old-adapter (when late :failed))
          (check-retired! candidate candidate-adapter)
          (is (= after (coverage/observe-local-processed-retained-replay-inputs! new-node))))
        (is (zero? (:cycles (lifecycle/status (get candidate managed/handle-key)))))
        (is (= before (snapshot new-node tables)))
        (with-open [client (HttpClient/newHttpClient)]
          (let [asset (.send client (.build (request base "/claim-assets/runtime.js")) (HttpResponse$BodyHandlers/ofByteArray))
                page (.send client (.build (request base "/claim-observer")) (HttpResponse$BodyHandlers/ofString))]
            (is (= 200 (.statusCode asset) (.statusCode page)))
            (is (Arrays/equals ^bytes bytes ^bytes (.body asset)))
            (is (.contains (.body page) "data-field=\"status\">claimed<"))
            (is (not (.contains (.body page) "id=\"claim-request\""))))
          (let [stable-history (coverage/observe-local-processed-retained-replay-inputs! new-node)
                stable-outbox (outbox new-node)
                unchanged! (fn []
                             (is (= calls @invocations))
                             (is (= before (snapshot new-node tables)))
                             (is (= stable-outbox (outbox new-node)))
                             (is (= stable-history (coverage/observe-local-processed-retained-replay-inputs! new-node))))
                retry! (fn [wire mode recovery?]
                         (reset! submission-mode mode)
                         (let [result (post-wire! client base wire "yes" recovery?)]
                           (is (= 200 (.statusCode result)))
                           (is (= "none" (.orElse (.firstValue (.headers result) "HX-Reswap") "")))
                           (unchanged!)
                           (check! new-node {:status (.statusCode result) :body (.body result)}
                                   @retained (protocol/wire->command wire))
                           (.body result)))
                fresh-wire (protocol/command->wire
                            (assoc recovery-command :execution-id (identity/execution-id "rollback-second-recovery")))]
            (is (= :observed (:status stable-history)))
            (reset! submission-mode :reconcile)
            (refused! 403 (post-wire! client base recovery-wire "no" true))
            (unchanged!)
            ;; An unsupported decoder version must never reinterpret even a
            ;; known, incorporated command. Check ordinary and read-only paths.
            (doseq [recovery? [false true] version ["2" "4" "unsupported-predecessor"]]
              (reset! submission-mode (if recovery? :reconcile :submit))
              (refused! 400 (post-wire! client base (assoc original-wire :protocol-version version) "yes" recovery?))
              (unchanged!))
            (reset! submission-mode :reconcile)
            (doseq [wire [(assoc recovery-wire :arguments {:request-id "r2"})
                          (protocol/command->wire (assoc recovery-command :command-id
                                                        (identity/command-id "rollback-unknown-command")))]]
              (refused! 403 (post-wire! client base wire "yes" true))
              (unchanged!))
            ;; A delayed original submission and repeated recovery of its exact
            ;; envelope must both resolve to the already incorporated outcome.
            (let [original-result (retry! original-wire :submit false)]
              (is (= original-result (retry! original-wire :reconcile true))))
            (let [first-result (retry! recovery-wire :reconcile true)]
              (is (= first-result (retry! recovery-wire :reconcile true))))
            (retry! fresh-wire :reconcile true)))
        (finally (boot/stop! restored))))))
