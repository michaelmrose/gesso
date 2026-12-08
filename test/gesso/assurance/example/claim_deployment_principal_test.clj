(ns gesso.assurance.example.claim-deployment-principal-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-choreo :as claim-choreo]
            [gesso.assurance.example.claim-model :as claim-model]
            [gesso.assurance.example.claim-settlement :as selected-settlement]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.core :as live]
            [gesso.choreo.machine :as machine]
            [gesso.live.browser.adapter :as browser]
            [gesso.live.optimistic.choreo :as optimistic]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.worker-capture :as workers]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.claim-semantic-fixture :as semantics]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- rows [node]
  (into {} (for [table ["requests" "request_assignments" "memberships" "gesso_commands" "gesso_transition_evidence"]]
             [table (set (xtdb/q-from node (str "SELECT *, _system_from FROM " table)))])))

(defn- settlement [response]
  (-> (.body response) (.getBytes StandardCharsets/UTF_8)
      ByteArrayInputStream. xml/parse :attrs :data-gesso-live-optimistic-settlement
      edn/read-string protocol/wire->settlement))

(defn- check-received-command! [derived command execution]
  (let [{:keys [browser-role authority-role]} (get-in derived [:source :direct-options])
        required (get-in derived [:command :states :gesso.live.optimistic/execute-authoritative :requires])
        receipt (last (machine/execution-history execution))]
    (is (= authority-role (:role execution)))
    (is (= (get-in derived [:command-plans authority-role]) (:plan execution)))
    (is (machine/waiting-authoritative? execution))
    (is (= {:kind :receive :from browser-role :to authority-role :event protocol/command-event}
           (select-keys receipt [:kind :from :to :event])))
    (is (= (select-keys command required) (select-keys (machine/execution-values execution) required)))
    (doseq [key required]
      (is (= #{:communicated} (machine/execution-provenance-kinds execution key)))
      (is (every? #(= browser-role (:from %)) (machine/execution-provenance execution key))))))

(defn- check-reread! [derived command {:keys [basis rows]}]
  ;; Exercise the original projected recovery through the portable browser
  ;; adapter using the actual fragment query result. This test owns the bridge
  ;; from the server observation; it is not evidence of installed JS delivery.
  (let [role (get-in derived [:source :reread-options :browser-role])
        graph (:supersession derived)
        state-id :gesso.live.optimistic/await-authoritative-reread
        event optimistic/default-authoritative-observed-event
        contract (get-in graph [:states state-id :event-contracts event])
        scope (:authoritative-observation contract)
        provisional (protocol/provisional (assoc (select-keys command [:command-id :execution-id :observed-basis])
                                                 :projection {:status :pending}))
        execution (machine/start (:supersession-plan derived) {:values {optimistic/provisional-value-key provisional}})
        [started _] (browser/step (browser/initial-state) {:event :execution/start :execution-id "reread" :execution execution})
        generation (browser/execution-generation started "reread")
        authoritative (protocol/authoritative {:presence :present :basis basis :projection (first rows)})
        data (optimistic/authoritative-reread-data authoritative)
        deliver (fn [r d] (browser/step started {:event :machine/environment :execution-id "reread" :generation generation
                                                :envelope (machine/environment-event r event d)}))]
    (is (= role (:role execution)))
    (is (= #{optimistic/reread-authoritative-key optimistic/reread-basis-key} (:required contract)))
    (is (= {:status :claimed :helper "helper-1"} (first rows)))
    (doseq [[r d] (concat (for [k (:required contract)] [role (dissoc data k)])
                          [[(get-in derived [:source :direct-options :authority-role]) data]])]
      (let [[unchanged effects] (deliver r d)]
        (is (= started unchanged))
        (is (= :environment-event-not-accepted (get-in (first effects) [1 :reason])))))
    (let [[advanced effects] (deliver role data)
          actual (:execution (browser/execution advanced "reread"))
          local (some (fn [[kind effect]] (when (= :machine/local kind) effect)) effects)]
      (is (= role (:role actual)))
      (is (= optimistic/resolve-supersession-action (:action (machine/pending-action actual))))
      (is (= data (select-keys (machine/execution-values actual) (:required contract))))
      (doseq [k (:required contract)]
        (is (= #{:authoritative} (machine/execution-provenance-kinds actual k)))
        (is (every? #(= {:authority (:authority scope) :observation (:observation scope) :basis basis}
                         (select-keys % [:authority :observation :basis]))
                    (machine/execution-provenance actual k))))
      (is (some? local))
      (let [[done effects] (browser/step advanced {:event :machine/local-completed :execution-id "reread"
                                                  :generation generation :effect-generation (:effect-generation local)
                                                  :outputs {optimistic/resolution-value-key :superseded}})]
        (is (nil? (browser/execution done "reread")))
        (is (some #(= :execution/completed (first %)) effects))))))

(defn- tx-id [event] (:tx-id (xtdb/tx-consistency (:tx-result event))))

(defn- write-tables [event]
  (into #{} (keep (fn [[op table]] (when (= :put-docs op) table))) (:tx-ops event)))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- check-writer-window! [system root-events observed post!]
  (let [node (:xtdb/connectable system)
        worker (get system managed/handle-key)
        window (xtdb/capture-policy-outcomes!
                node 32 (fn []
                          (is (= 200 (.statusCode (post!))))
                          (#'recovery/await-worker-state! worker
                           #(and (= :idle (:status %)) (pos? (:total-dispatch-accepted %))
                                 (every? (fn [row] (= :dispatch-accepted (:gesso.live.outbox/status row)))
                                         (xtdb/q-from node "SELECT * FROM gesso_live_outbox"))))))
        _ (when (= :threw (:outcome window)) (throw (:error window)))
        calls (:calls window) mapped (first calls) maintenance (subvec calls 1)
        origins (mapv #(get-in % [:admission :worker-origin]) maintenance)
        binding (workers/qualify-installed-worker! system origins)
        history (coverage/observe-local-processed-retained-clocked-inputs! node)
        outbox (xtdb/q-from node "SELECT * FROM gesso_live_outbox")]
    (is (= :matched-local-policy-outcome-window (:policy-window window)))
    (is (xtdb/policy-capture-origin-matches? window node))
    (is (= [:manifest :initializer :mapped-operation] (mapv :kind (take 3 @observed))))
    (is (= (mapv :admission maintenance) (subvec @observed 3)))
    (is (every? #(and (= :execute-tx (:api %)) (= :returned (:outcome %))) calls))
    (is (= #{:requests :request_assignments :gesso_commands :gesso_transition_evidence :gesso_live_outbox}
           (write-tables mapped)))
    (is (seq outbox))
    (is (= (* 2 (count outbox)) (count maintenance)))
    (is (= (set (map :xt/id outbox)) (set (map #(get-in % [:admission :intent-id]) maintenance))))
    (is (= (lifecycle/lifecycle-reference worker) (get-in binding [:root :lifecycle-ref])))
    (doseq [[lease ack] (partition 2 maintenance)]
      (let [receipt (get-in ack [:admission :local-dispatch-receipt])
            row (first (filter #(= (:intent-id receipt) (:xt/id %)) outbox))]
        (is (= :dispatch-accepted (:gesso.live.outbox/status row)))
        (is (= (:receipt-id receipt) (:gesso.live.outbox/dispatch-receipt-id row)))
        (is (= (:lease-id receipt) (:gesso.live.outbox/lease-id row)))
        (is (= (:worker-id receipt) (:gesso.live.outbox/lease-owner row))))
      (is (= [:lease-acquisition :dispatch-acknowledgment]
             (mapv #(get-in % [:admission :worker-origin :maintenance]) [lease ack])))
      (is (= (get-in lease [:admission :intent-id]) (get-in ack [:admission :intent-id])))
      (is (some? (get-in ack [:admission :local-dispatch-receipt :receipt-id])))
      (is (= (get-in ack [:admission :local-dispatch-receipt :receipt-id])
             (get-in ack [:admission :local-source-acceptance :receipt-id])))
      (doseq [call [lease ack]]
        (is (= #{:gesso_live_outbox} (write-tables call)))
        (is (= (lifecycle/lifecycle-reference worker) (get-in call [:admission :worker-origin :lifecycle-ref])))))
    (is (= :observed (:status history)))
    (is (= (:transaction-ids history)
           (mapv #(get-in % [:transaction :tx-id]) (:clocked-replay-inputs history))))
    (is (every? #(= :execute (get-in % [:clock :decision])) (:clocked-replay-inputs history)))
    (is (= (into (mapv tx-id (filter #(= :returned (:phase %)) root-events)) (map tx-id calls))
           (:transaction-ids history)))
    (doseq [id (:transaction-ids history)]
      (is (= [{:committed true}] (xtdb/q-from node ["SELECT committed FROM xt.txs WHERE _id = ?" id]))))
    (let [before @observed
          denied (xtdb/capture-policy-outcomes! node 4
                   #(doseq [submit! [xtdb/execute-tx! xtdb/submit-tx!]]
                      (is (= :submission-policy-refused (reason (fn [] (submit! node (:tx-ops mapped))))))))]
      (is (= :returned (:outcome denied)))
      (is (= :matched-local-policy-outcome-window (:policy-window denied)))
      (is (= [:not-invoked :not-invoked] (mapv :outcome (:calls denied))))
      (is (= before @observed))
      (is (= history (coverage/observe-local-processed-retained-clocked-inputs! node))))
    {:history history :ops (:tx-ops mapped)}))

(defn- check-outstanding-read! [client request get! system sessions reader page fragment stream]
  (let [node (:xtdb/connectable system)
        source (:source (:gesso.live/system system))
        original frontier/q-with-basis!
        before (rows node)
        submitted (frontier/query-options! node)
        history (coverage/observe-local-processed-retained-clocked-inputs! node)]
    (is (= :observed (:status history)))
    (doseq [[path uri body] [[page "/claim-observer" "Denied"]
                             [fragment "/fragments/request-list" "Fragment request not admitted."]]]
      (swap! sessions assoc "session-c" reader)
      (let [stream-response (.send client (.build (request stream "session-c"))
                                   (HttpResponse$BodyHandlers/ofInputStream))]
        (with-open [input (.body stream-response)]
          (is (= 200 (.statusCode stream-response)))
          (is (= 1 (:subscription-count (#'recovery/reader-interest source))))
          (let [read-completed (promise) release (promise) reads (atom [])]
            (with-redefs [frontier/q-with-basis!
                          (fn [ctx query]
                            (let [result (original ctx query)]
                              (when (and (= uri (:uri ctx))
                                         (= "session-c" (get-in ctx [:headers "x-fixture-session"])))
                                (swap! reads conj result)
                                (deliver read-completed result)
                                (when-not (= true (deref release 10000 ::timeout))
                                  (throw (ex-info "Read release timed out." {}))))
                              result))]
              (let [pending (future (get! path "session-c"))]
                (try
                  (let [observed (deref read-completed 10000 ::timeout)]
                    (is (= [{:status :claimed :helper "helper-1"}] (:rows observed)))
                    (is (some? (:basis observed)))
                    (is (not (realized? pending)))
                    (swap! sessions dissoc "session-c")
                    (deliver release true)
                    (let [response (deref pending 15000 ::timeout)]
                      (is (= 403 (.statusCode response)))
                      (is (= body (.body response)))
                      (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") nil))))
                    (is (= {:subscription-count 0 :active-consumer-count 0 :indexed-scope-count 0}
                           (#'recovery/await-reader-retirement! source)))
                    (doseq [route [page fragment stream]]
                      (is (= 403 (.statusCode (get! route "session-c")))))
                    (is (= 1 (count @reads))))
                  (finally (deliver release true) (future-cancel pending))))))))
      (is (= 200 (.statusCode (get! path "session-b")))))
    (is (= before (rows node)))
    (is (= submitted (frontier/query-options! node)))
    (is (= history (coverage/observe-local-processed-retained-clocked-inputs! node)))))

(defn- exercise! [options invocations submission-mode]
  (let [helper (identity/principal "helper-1")
        reader (identity/principal "reader")
        sessions (atom {"session-a" helper "session-b" reader})
        calls (atom []) gates (atom 0)
        issuer (fn [ctx]
                 (let [principal (get @sessions (get-in ctx [:headers "x-fixture-session"]))]
                   (when (= :post (:request-method ctx)) (swap! calls conj principal))
                   principal))
        policy {:deployment-id :fixture/claim-deployment :request-gate-policy :fixture/csrf
                :principal-session-policy :fixture/session-lookup}
        options (assoc options :principal-fn issuer :authority-policy policy
                       :may-read? #(some? (issuer %)) :may-claim? #(= helper (issuer %))
                       ;; Intentionally independent from the session issuer.
                       :authorize-request? (fn [ctx]
                                             (swap! gates inc)
                                             (= "boot-csrf" (get-in ctx [:headers "x-gesso-proving-csrf"]))))
        observed (atom []) observe (:observe! options)
        options (-> options (assoc-in [:worker-options :poll-ms] 250)
                    (assoc :observe! (fn [event] (observe event) (swap! observed conj event))))
        startup (xtdb/capture-tx-api-calls! #(boot/install-private! options))
        _ (when (= :threw (:outcome startup)) (throw (:error startup)))
        owner (:result startup)
        system (:system owner) node (:xtdb/connectable system)
        adapter (xtdb/adapter-connectable! node)
        writer-account (atom nil)
        base (get-in system [host/listener-key :base-url])
        binding (host/read-command-authority-binding! system)
        page "/claim-observer" fragment "/fragments/request-list?scope=l1"
        stream "/streams/request-list?scope=l1"]
    (try
      (is (= [:manifest :initializer] (mapv :kind @observed)))
      (let [invoked (filterv #(= :invoked (:phase %)) (:events startup))]
        ;; Private schema declaration precedes the policy-governed writes.
        (is (= (semantics/schema-ops) (:tx-ops (first invoked))))
        (is (= [#{} #{:gesso_publication_manifests} #{:requests :memberships :gesso_initializations}]
               (mapv write-tables invoked))))
      (is (= policy (:policy binding)))
      (is (= binding (get-in (boot/read-private-installation! owner) [:installation :command-authority :binding])))
      (is (= :not-established (get-in owner [:installation :command-authority :qualification])))
      (is (identical? issuer (get-in owner [:assembly :operation-acquisition-assembly :execution-assembly :server :principal-fn])))
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (fn [path session]
                        (-> (HttpRequest/newBuilder (URI/create (str base path)))
                            (.timeout (Duration/ofSeconds 20))
                            (.header "x-fixture-session" session)
                            ;; An unrelated raw identity header must not select the principal.
                            (.header "fixture-principal" "helper-2")))
              send! #(.send client (.build %) (HttpResponse$BodyHandlers/ofString))
              get! #(send! (request %1 %2))]
          (is (= 503 (.statusCode (get! page "session-a"))))
          (is (empty? @calls))
          (is (true? (boot/activate-private-for-probe! owner)))
          (let [page-read (atom [])
                original-read frontier/q-with-basis!
                view (with-redefs [frontier/q-with-basis!
                                   (fn [ctx query]
                                     (let [result (original-read ctx query)]
                                       (swap! page-read conj result)
                                       result))]
                       (get! page "session-a"))
                attrs (-> (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" (.body view))
                          (.getBytes StandardCharsets/UTF_8) ByteArrayInputStream. xml/parse :attrs)
                action (edn/read-string (:data-gesso-live-optimistic attrs))
                cmd (protocol/command (assoc (select-keys action [:operation :arguments :observed-basis])
                                             :command-id (identity/command-id "deployment-principal")
                                             :execution-id (identity/execution-id "deployment-attempt")))
                post! (fn [session recovery? command]
                        (send! (cond-> (-> (request (:hx-post attrs) session)
                                           (.header "x-gesso-proving-csrf" "boot-csrf")
                                           (.header "content-type" "application/x-www-form-urlencoded")
                                           (.POST (HttpRequest$BodyPublishers/ofString
                                                   (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))}))))
                                 recovery? (.header "x-gesso-recovery-only" "true"))))]
            (is (= 200 (.statusCode view) (.statusCode (get! fragment "session-a"))))
            (is (= 1 (count @page-read)))
            (is (= (:basis (first @page-read)) (:observed-basis action) (:observed-basis cmd)))
            (is (= [{:status :open}] (:rows (first @page-read))))
            ;; Exercise a representation that used to evade the selected
            ;; fragment's page-only-element check through the owned listener.
            (let [before (rows node)
                  render @#'boot/render-fragment
                  guard @#'boot/require-fragment-surface!
                  refused (atom [])]
              (with-redefs-fn
                {#'boot/render-fragment (fn [& args]
                                         (conj (apply render args) [:button#claim-recover {:type "button"}]))
                 #'boot/require-fragment-surface! (fn [& args]
                                                    (try (apply guard args)
                                                         (catch clojure.lang.ExceptionInfo e
                                                           (swap! refused conj (ex-data e))
                                                           (throw e))))}
                #(let [response (try (get! fragment "session-a")
                                     (catch java.io.IOException _ nil))]
                   (is (or (nil? response) (<= 400 (.statusCode response))))))
              (is (seq @refused))
              (is (every? #(= {:error/type ::boot/invalid-boot :reason :fragment-surface-mismatch
                               :requirement :page-only-elements} %) @refused))
              (is (= before (rows node)))
              (is (empty? @invocations))
              (let [response (get! fragment "session-a")]
                (is (= 200 (.statusCode response)))
                (is (re-find #"id=\"claim-request\"" (.body response)))
                (is (not (re-find #"id=\"claim-recover\"" (.body response)))))
              (is (= 200 (.statusCode (get! page "session-a")))))
            (let [before (rows node)]
              ;; A fabricated observation does not authenticate the submitter.
              (is (= 403 (.statusCode (post! "unknown-session" false
                                             (assoc cmd :observed-basis {:tx-id 99999})))))
              (is (= before (rows node)))
              (is (empty? @invocations)))
            (reset! writer-account (check-writer-window! system (:events startup) observed
                                                          #(post! "session-a" false cmd)))
            (is (= [nil helper] @calls))
            (is (= 1 (count @invocations)))
            (is (= helper (:principal (first @invocations))))
            (is (= (:observed-basis action) (:observed-basis (first @invocations))))
            (is (= binding (host/read-command-authority-binding! system)))
            (is (= [{:helper "helper-1"}] (xtdb/q-from node "SELECT helper FROM request_assignments")))
            (is (= helper (get-in (first (xtdb/q-from node "SELECT * FROM gesso_commands")) [:gesso.command/binding :principal])))
            (let [before (rows node)
                  derived (claim-choreo/derive! (claim-model/model-source))
                  attempt (assoc cmd :execution-id (identity/execution-id "deployment-recovery"))
                  received (atom [])
                  resume machine/resume
                  original-read frontier/q-with-basis!
                  reads (atom [])
                  recovered (atom nil)
                  policy-before @observed]
              (reset! submission-mode :reconcile)
              ;; Capture the real receiver result without replacing its validation.
              (let [window (xtdb/capture-policy-outcomes!
                            node 8
                            (fn []
                              (with-redefs [machine/resume (fn [execution envelope]
                                                             (let [result (resume execution envelope)]
                                                               (when (= protocol/command-event (:event envelope))
                                                                 (swap! received conj result))
                                                               result))]
                                (let [response (post! "session-a" true (dissoc attempt :observed-basis))]
                                  (is (= 400 (.statusCode response)))
                                  (is (= "Command request not admitted." (.body response)))
                                  (is (empty? @received))
                                  (is (= before (rows node))))
                                (let [response (post! "session-a" true attempt)]
                                  (is (= 200 (.statusCode response)))
                                  (let [result (settlement response)]
                                    (reset! recovered result)
                                    (is (= :already-incorporated (:resolution result)))
                                    (is (= (:command-id attempt) (:command-id result)))
                                    (is (= (:execution-id attempt) (:execution-id result)))
                                    (is (some? (get-in result [:authoritative :basis]))))
                                  (is (= 1 (count @received)))
                                  (check-received-command! derived attempt (first @received))))))]
                (when (= :threw (:outcome window)) (throw (:error window)))
                (is (= :matched-local-policy-outcome-window (:policy-window window)))
                (is (xtdb/policy-capture-origin-matches? window node))
                (is (empty? (:calls window))))
              (is (= before (rows node)))
              (is (= policy-before @observed))
              (is (= (:history @writer-account) (coverage/observe-local-processed-retained-clocked-inputs! node)))
              (is (= 1 (count @invocations)))
              ;; Retain the actual selected fragment observation under the same
              ;; admitted session, not an independently fabricated basis.
              (let [required (selected-settlement/refresh-requirement attempt @recovered)
                    encoded (progression-http/encode-request-progression required)
                    header progression-http/request-header-name
                    read! (fn [session value] (send! (.header (request fragment session) header value)))]
                (is (some? required))
                (with-redefs [frontier/q-with-basis! (fn [ctx query]
                                                     (let [result (original-read ctx query)]
                                                       (when (= "/fragments/request-list" (:uri ctx))
                                                         (swap! reads conj [result (live/progression ctx)]))
                                                       result))]
                  (is (= 400 (.statusCode (read! "session-a" (str encoded "%20nil")))))
                  (is (empty? @reads))
                  (is (= 403 (.statusCode (read! "unknown-session" encoded))))
                  (is (empty? @reads))
                  (is (= 200 (.statusCode (read! "session-a" encoded)))))
                (is (= 1 (count @reads)))
                (let [[read admitted] (first @reads)
                      lower (get-in @recovered [:authoritative :basis])]
                  (is (progression/covers? admitted required))
                  (is (or (= lower (:basis read)) (xtdb/basis-advances? lower (:basis read))))
                  (check-reread! derived cmd read))))
            (check-outstanding-read! client request get! system sessions reader page fragment stream)
            (let [before (rows node)]
              (swap! sessions dissoc "session-a")
              (is (= 403 (.statusCode (post! "session-a" false cmd))))
              (is (= 403 (.statusCode (post! "session-a" true cmd))))
              (doseq [path [page fragment stream]]
                (is (= 403 (.statusCode (get! path "session-a")))))
              (is (= 200 (.statusCode (get! fragment "session-b"))))
              (is (= [nil helper helper nil nil] @calls))
              (is (= 5 @gates))
              (is (= 1 (count @invocations)))
              (is (= before (rows node)))))))
      (finally
        (let [stopped (xtdb/capture-tx-api-calls! #(boot/stop! owner))]
          (when (= :threw (:outcome stopped)) (throw (:error stopped)))
          (is (empty? (:events stopped))))))
    (is (= :stopped (:status (lifecycle/status (get system managed/handle-key)))))
    (is (nil? (xtdb/current-submission-policy-token node)))
    (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri page}))))
    (doseq [submit! [xtdb/execute-tx! xtdb/submit-tx!]]
      (is (= :owned-submission-retired (reason #(submit! node (:ops @writer-account)))))
      (is (= :invalid-adapter-connectable (reason #(submit! adapter (:ops @writer-account))))))
    (let [reopened (boot/start! options)]
      (try
        (let [history (coverage/observe-local-processed-retained-clocked-inputs!
                       (get-in reopened [:system :xtdb/connectable]))]
          (is (= :observed (:status history)))
          (is (= (:history @writer-account) history)))
        (finally (boot/stop! reopened))))))

(deftest installed-principal-issuer-governs-command-and-private-acquisition
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options _winner _before invocations _pending-gate submission-mode & _]
       (exercise! options invocations submission-mode))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
