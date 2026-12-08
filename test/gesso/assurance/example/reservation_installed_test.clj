(ns gesso.assurance.example.reservation-installed-test
  "Selected installed HTTP/XTDB lifecycle and opt-in physical browser fixture."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [gesso.http :as http]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.physical-single-node-session :as session]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.example.reservation-transition :as transition]
            [gesso.assurance.operational-installation-inventory :as inventory]
            [gesso.assurance.operational-reservation-writer-inventory :as writers]
            [gesso.assurance.operational-reservation-retained-cut :as cut]
            [gesso.assurance.operational-reservation-writer-boundary :as boundary]
            [gesso.assurance.example.reservation-custody-fixture :as custody-fixture]
            [gesso.assurance.example.reservation-ingress-fixture :as ingress-fixture]
            [gesso.assurance.example.reservation-callback-fixture :as callbacks]
            [gesso.assurance.example.reservation-maintenance-fixture :as maintenance-fixture]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [xtdb.api :as raw-xt]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.operational-reservation-acquisition-inventory :as acquisition]
            [gesso.live.core :as live]
            [gesso.live.source :as live-source]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.choreo.identity :as identity]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.optimistic.server :as server]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.acquisition :as lease]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.maintenance-policy :as maintenance]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.ui :as ui]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream BufferedReader InputStreamReader]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration Instant]))

(def ^:dynamic *browser-artifact* nil)
(def ^:dynamic *browser-observe!* nil)

(defn- browser-shell [compiled artifact]
  (let [assets {"/reservation-assets/htmx.js" (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"))
                "/reservation-assets/sse.js" (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"))
                "/reservation-assets/runtime.js" (slurp artifact :encoding "UTF-8")}]
    (fn [ctx]
      (cond
        (and (= :get (:request-method ctx)) (contains? assets (:uri ctx)))
        {:status 200 :headers {"content-type" "text/javascript; charset=utf-8" "cache-control" "no-store"}
         :body (get assets (:uri ctx))}
        (and (= :get (:request-method ctx)) (= view/page-uri (:uri ctx)))
        (view/page-response compiled ctx "s1")
        :else {:status 404 :headers {"cache-control" "no-store"} :body "Not found"}))))

(defn- read-slot! [ctx id]
  (let [{:keys [rows basis]} (frontier/q-with-basis! ctx
                              ["SELECT * FROM gesso_v1494_reservation_slots WHERE _id = ?" id])]
    (when-not (= 1 (count rows)) (throw (ex-info "Expected one slot" {})))
    {:row (first rows) :basis basis :state (physical/physical->abstract (first rows))}))

(defn- domain-history [ctx]
  (frequencies (frontier/q-from! ctx
                 ["SELECT *, _valid_from, _valid_to, _system_from, _system_to FROM gesso_v1494_reservation_slots FOR VALID_TIME ALL FOR SYSTEM_TIME ALL"])))

(defn- intent-ids [ctx]
  (set (map :xt/id (frontier/q-from! ctx ["SELECT _id FROM gesso_live_outbox"]))))

(defn- settlement-of [response]
  (let [marker (xml/parse (ByteArrayInputStream. (.getBytes (.body response) StandardCharsets/UTF_8)))]
    (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))))

(defn- writer-sample [path result before after]
  (merge (select-keys (xtdb/tx-consistency (:tx-result result)) [:tx-id :system-time])
         {:path path :before before :after after :commit-status (:commit/status result)
          :intents (get result :outbox/intents [])}))

(defn- check-publication-origin! [ctx original slot sample payload]
  (let [node (:xtdb/connectable ctx)
        {:keys [tx-id system-time intents path]} sample
        intent (first intents)
        id (:xt/id intent)
        required (progression/wire->requirement (:progression payload))
        bases (progression/required-bases required)
        basis (first bases)
        lease-time (xtdb/basis-system-time basis)
        lease-tx (xtdb/basis-tx-id basis)
        at (fn [t] (xtdb/q node
                           ["SELECT *, _system_from FROM gesso_live_outbox FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?" t t id]))
        ledger (fn [id] (xtdb/q node ["SELECT _id, committed, system_time FROM xt.txs WHERE _id = ?" id]))
        pending (at system-time)
        leased (at lease-time)]
    (is (= 1 (count intents) (count bases) (count pending) (count leased)))
    (is (= :committed (:commit-status sample)))
    (is (= [{:xt/id tx-id :committed true}] (mapv #(dissoc % :system-time) (ledger tx-id))))
    (is (= system-time (some-> (ledger tx-id) first :system-time .toInstant)))
    (is (= [] (at (.minusNanos ^Instant system-time 1000))))
    (is (= intent (dissoc (first pending) :xt/system-from)))
    (is (= system-time (some-> pending first :xt/system-from .toInstant)))
    (is (= :pending (:gesso.live.outbox/status intent)))
    (is (= path (:gesso.live.outbox/operation intent)))
    (is (= physical/outbox-source-id (:gesso.live.outbox/source-id intent)))
    (is (= {:topic (get-in original [:surface :publication-topic]) :id slot}
           {:topic (:gesso.live.outbox/topic intent) :id (:gesso.live.outbox/subject-id intent)}
           (select-keys (:invalidation payload) [:topic :id])))
    (is (xtdb/basis-advances? (xtdb/basis tx-id system-time) basis))
    (is (= [{:xt/id lease-tx :committed true}] (mapv #(dissoc % :system-time) (ledger lease-tx))))
    (is (= lease-time (some-> (ledger lease-tx) first :system-time .toInstant)
           (some-> leased first :xt/system-from .toInstant)))
    (is (= :leased (:gesso.live.outbox/status (first leased))))
    (is (uuid? (:gesso.live.outbox/lease-id (first leased))))
    (is (= "reservation-installed" (:gesso.live.outbox/lease-owner (first leased))))
    (is (= (dissoc intent :gesso.live.outbox/status)
           (dissoc (first leased) :xt/system-from :gesso.live.outbox/status
                   :gesso.live.outbox/lease-id :gesso.live.outbox/lease-owner :gesso.live.outbox/lease-until)))))

(defn- reader-response [response credential principal]
  (let [request (.request response)]
    {:method (.method request) :path (.getPath (.uri request)) :query (.getRawQuery (.uri request))
     :principal (when (= (:cookie credential) (.orElse (.firstValue (.headers request) "cookie") nil)) principal)
     :status (.statusCode response)
     :content-type (.orElse (.firstValue (.headers response) "content-type") "")
     :cache-control (.orElse (.firstValue (.headers response) "cache-control") "")
     :progression-header (.orElse (.firstValue (.headers request) progression-http/request-header-name) nil)}))

(defn- next-publication! [^BufferedReader input]
  (loop []
    (when-let [line (.readLine input)]
      (if (= "event: live-update" line)
        (let [data (.readLine input)]
          (when (and data (str/starts-with? data "data: ")) (edn/read-string (subs data 6))))
        (recur)))))

(def ^:dynamic *owned-policy?* false)
(def ^:dynamic *owned-reopen?* false)
(def ^:dynamic *pending-reopen?* false)
(def ^:dynamic *maintenance-reclaim?* false)
(def ^:dynamic *selected-manifest?* false)
(def ^:dynamic *acceptance-observations* nil)

(defn- record-observation! [path value]
  (when *acceptance-observations*
    (swap! *acceptance-observations* assoc-in path value)))

(defn- restart-role [] (if custody-fixture/*selected?* :provisioned :restart))

(defn- original-lifecycle-matches? [report]
  (jobs/report-matches?
   (select-keys (get-in (jobs/describe!) [:jobs :operational-job/reservation-installed :reports :lifecycle])
                [:writer :acquisition])
   report))

(defn- await-dispatch!
  ([worker] (await-dispatch! worker 2))
  ([worker expected]
   (let [deadline (+ (System/nanoTime) 15000000000)]
     (loop []
       (let [{:keys [status total-dispatch-accepted in-cycle?] :as state} (lifecycle/status worker)]
         (cond
           (and (= :idle status) (= expected total-dispatch-accepted) (not in-cycle?)) state
           (or (not (#{:starting :waiting-for-activation :running :idle} status))
               (>= (System/nanoTime) deadline))
           (throw (ex-info "Reservation dispatch did not settle." state))
           :else (do (Thread/sleep 10) (recur))))))))

(defn- observe-owned-operation! [system expected captures samples post!]
  (let [node (:xtdb/connectable system)
        capture (xtdb/capture-policy-outcomes!
                 node 8 #(let [response (post!)]
                           (await-dispatch! (get system managed/handle-key) expected)
                           response))
        calls (:calls capture)
        worker-calls (filterv #(= :worker (get-in % [:admission :kind])) calls)]
    (when (= :threw (:outcome capture)) (throw (:error capture)))
    (is (= :matched-local-policy-outcome-window (:policy-window capture)))
    (is (xtdb/policy-capture-origin-matches? capture node))
    (is (not (xtdb/policy-capture-origin-matches? (into {} capture) node)))
    (is (= 3 (count calls)))
    (ingress-fixture/check-domain-call! node (peek @samples) (first calls))
    (is (= [:leased :dispatch-accepted] (mapv #(get-in % [:admission :status]) worker-calls)))
    (is (= 1 (count (set (map #(get-in % [:admission :intent-id]) worker-calls)))))
    (ingress-fixture/check-retained-maintenance! node worker-calls)
    (is (= :none (:authority capture)))
    (is (= :not-issued (:certificate capture)))
    (swap! captures conj capture)
    (:result capture)))

(defn- check-manifest! [system]
  (let [node (:xtdb/connectable system)
        descriptor (reservation/publication-descriptor)
        observed (manifest/check-retained-establishment! node physical/outbox-source-id descriptor)]
    (is (= descriptor (::host/publication-manifest system)))
    (is (= (reservation/publication-selection) (get-in system [host/config-key :assembled-publication])))
    (is (= :matched (:manifest-envelope observed)))
    (is (integer? (:manifest-tx-id observed)))
    observed))

(defn- reservation-cut [ctx slot]
  {:row (:row (read-slot! ctx slot))
   :domain (domain-history ctx)
   :manifests (when *selected-manifest?*
                (frequencies (xtdb/q (:xtdb/connectable ctx)
                                "SELECT *, _valid_from, _valid_to, _system_from, _system_to FROM gesso_publication_manifests FOR VALID_TIME ALL FOR SYSTEM_TIME ALL")))
   :intents (frequencies (xtdb/q (:xtdb/connectable ctx) "SELECT * FROM gesso_live_outbox"))
   :outbox-history (frequencies (xtdb/q (:xtdb/connectable ctx)
                       "SELECT *, _valid_from, _valid_to, _system_from, _system_to FROM gesso_live_outbox FOR VALID_TIME ALL FOR SYSTEM_TIME ALL"))})

(defn- exercise-owned-reopen!
  [predecessor assembly delegate config expected-effects slot retained captures seed-capture samples predecessor-premise writer original command! pending predecessor-custody]
  (let [substitutions (when custody-fixture/*selected?*
                        (custody-fixture/check-retained-substitution! assembly delegate config))
        old-node (:xtdb/connectable predecessor)
        old-token (::host/owned-policy-token predecessor)
        check (fn check! [system]
                (inventory/require-reservation-routes! system assembly delegate)
                (inventory/require-reservation-deployment! system assembly delegate expected-effects
                                                          (assoc config :pre-traffic-check! check!))
                (let [node (:xtdb/connectable system)
                      token (::host/owned-policy-token system)
                      worker (get system managed/handle-key)]
                  (is (not (identical? old-node node)))
                  (is (not (identical? old-token token)))
                  (is (physical/selected-policy-generation-matches? node slot token true))
                  (is (not (physical/selected-policy-generation-matches? node slot old-token true)))
                  (is (not (physical/selected-policy-generation-matches? old-node slot old-token true)))
                  (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                  (is (zero? (:cycles (lifecycle/status worker))))
                  (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/reservation-observer"}))))
                  (is (= retained (reservation-cut {:xtdb/connectable node} slot)))
                  (ingress-fixture/check-census! system assembly delegate true)
                  (ingress-fixture/check-census! predecessor assembly delegate false)
                  (is (xtdb/policy-capture-origin-matches? seed-capture old-node))
                  (is (not (xtdb/policy-capture-origin-matches? seed-capture node)))
                  (ingress-fixture/check-bootstrap-history! node slot seed-capture)
                  (when *selected-manifest?* (check-manifest! system))
                  (is (= 2 (count captures)))
                  (doseq [capture captures]
                    ;; Historical evidence must not become successor authority.
                    (is (xtdb/policy-capture-origin-matches? capture old-node))
                    (is (not (xtdb/policy-capture-origin-matches? capture node)))
                    (let [calls (filterv #(= :worker (get-in % [:admission :kind])) (:calls capture))]
                      (is (= 2 (count calls)))
                      (ingress-fixture/check-retained-maintenance! node calls)))
                  true))
        _ (when *selected-manifest?*
            (let [entered (atom false)
                  attempt (try (host/start! assembly delegate
                                 (-> config (dissoc :assembled-publication :local-custody)
                                     (assoc :live-options {:rules []}
                                            :pre-traffic-check! (fn [_] (reset! entered true) false))))
                               (catch clojure.lang.ExceptionInfo e e))]
              (when (map? attempt) (host/stop! attempt))
              (is (= :gesso.live.outbox/checked-startup-failed (:error/type (ex-data attempt))))
              (is (= :drained (:rollback/status (ex-data attempt))))
              (is (= :publication-manifest-mismatch (:reason (ex-data (ex-cause attempt)))))
              (is (false? @entered))))
        _ (when pending
            (let [entered (atom false)
                  attempt (xtdb/capture-tx-api-calls!
                           #(host/install-private! assembly delegate
                              (assoc config :owned-submission-policy-factory!
                                     (fn [node infrastructure]
                                       (physical/selected-submission-policy! node (str slot "-foreign") infrastructure))
                                     :pre-traffic-check! (fn [_] (reset! entered true) false))))]
              (when (= :returned (:outcome attempt)) (host/stop! (:result attempt)))
              (is (= :threw (:outcome attempt)))
              (is (= :drained (:rollback/status (ex-data (:error attempt)))))
              (is (= :reservation-retained-root-mismatch (:reason (ex-data (ex-cause (:error attempt))))))
              (is (empty? (:events attempt)))
              (is (false? @entered))))
        successor ((if *selected-manifest?* host/install-private! host/start!)
                   assembly delegate (assoc config :pre-traffic-check! check))]
    (try
      (let [node (:xtdb/connectable successor)
            ctx {:xtdb/connectable node}
            worker (get successor managed/handle-key)
            private-custody (when custody-fixture/*selected?* (custody-fixture/check! successor))
            _ (when *selected-manifest?*
                (let [obligations (boundary/prepare-release-premises! successor assembly delegate slot)
                      expected (mapv #(select-keys % [:assumption :premise-fingerprint]) obligations)
                      match! #(boundary/match-current-release-premises! successor assembly delegate slot %)
                      ids (set (map #(get-in % [:assumption :id]) obligations))
                      owner :gesso.assurance.reference-writer-isolation/database-owner-binding
                      lifecycle-id :gesso.assurance.reference-writer-isolation/lifecycle-isolation
                      _ (is (= 5 (count ids) (count obligations)))
                      _ (doseq [{:keys [assumption discharge-state]} obligations]
                          (is (= :open discharge-state))
                          (is (= (cond (= owner (:id assumption)) #{}
                                       (= lifecycle-id (:id assumption)) (disj ids lifecycle-id)
                                       :else #{owner})
                                 (:dependencies assumption))))
                      _ (is (not= (mapv :premise-fingerprint predecessor-premise) (mapv :premise-fingerprint expected)))
                      _ (is (= :reservation-release-premise-mismatch
                               (:reason (fixture/error-data #(match! predecessor-premise)))))
                      _ (is (= :reservation-release-premise-mismatch
                               (:reason (fixture/error-data #(match! (assoc-in expected [0 :premise-fingerprint] "foreign"))))))
                      _ (is (= :premise-mismatch
                               (:reason (fixture/error-data #(match! (assoc-in expected [0 :assumption :proposition] [:fixture/false-premise]))))))
                      _ (is (= :reservation-release-premise-set-mismatch
                               (:reason (fixture/error-data #(host/activate-private-for-probe! successor
                                   (fn [] (boundary/require-writer-isolation! successor assembly delegate slot (pop expected))))))))
                      _ (is (= :reservation-release-premise-set-mismatch
                               (:reason (fixture/error-data #(match! (assoc expected 4 (first expected)))))))
                      _ (is (= :current-release-premises-matched (:status (match! expected))))
                      qualify! #(boundary/require-writer-isolation! successor assembly delegate slot expected)
                      error (fixture/error-data #(host/activate-private-for-probe! successor qualify!))]
                  (is (= ::boundary/writer-isolation-unqualified (:error/type error)))
                  (is (= :raw-provider-exclusion-not-established (:reason error)))
                  (is (= :matched (get-in error [:report :owner])))
                  (is (= :current-release-premises-matched (get-in error [:report :release-premises :status])))
                  (is (= :open (get-in error [:report :release-premises :discharge-state])))
                  (is (= :none (get-in error [:report :release-premises :release-authority])))
                  (is (= ids (get-in error [:report :release-premises :open-premise-ids])
                         (get-in error [:report :required-premise-ids])))
                  (is (= :not-established (get-in error [:report :release-premises :native-confinement])
                         (get-in error [:report :release-premises :lifecycle-isolation])))
                  (is (= :selected-in-process-writer-code-v2 (get-in error [:report :in-process-code :profile])))
                  (is (= :not-established (get-in error [:report :in-process-code :writer-exclusion])))
                  (if custody-fixture/*selected?*
                    (do
                      (is (= :matched-local-store-owner (get-in error [:report :provisioned-store-custody :status])))
                      (is (= :not-established (get-in error [:report :provisioned-store-custody :initialization])))
                      (custody-fixture/check-private-activation!
                       successor #(host/activate-private-for-probe! successor %)))
                    (is (= :not-established (get-in error [:report :provisioned-store-custody]))))
                  (is (= 503 (:status ((:biff.ring/handler successor)
                                      {:request-method :get :uri "/reservation-observer"}))))
                  (is (= :waiting-for-activation (:status (lifecycle/status worker))))
                  (is (zero? (:cycles (lifecycle/status worker))))
                  (is (= retained (reservation-cut ctx slot)))
                  (record-observation! [(restart-role) :activation]
                    {:reason (:reason error)
                     :premises (get-in error [:report :release-premises :status])
                     :open-count (count (get-in error [:report :release-premises :open-premise-ids]))
                     :http-status (:status ((:biff.ring/handler successor)
                                            {:request-method :get :uri "/reservation-observer"}))
                     :worker-cycles (:cycles (lifecycle/status worker))
                     :history-preserved? (= retained (reservation-cut ctx slot))
                     :authority (get-in error [:report :release-premises :release-authority])})
                  (when custody-fixture/*selected?*
                    (record-observation! [:provisioned :custody]
                      (assoc (select-keys (get-in error [:report :provisioned-store-custody])
                                          [:status :initialization :continuous-isolation :authority])
                             :native-observations :substituted)))
                  ;; Explicit diagnostic activation, not a release decision.
                  (when-not pending (host/activate-private-for-probe! successor #(check successor)))))
            recovered (when pending
                        (ingress-fixture/recover-pending! old-node (get predecessor managed/handle-key) node pending
                          #(do (host/activate-private-for-probe! successor (fn [] (check successor)))
                               (await-dispatch! worker 1))))
            _ (await-dispatch! worker (if pending 1 0))
            _ (if pending
                (is (= (select-keys retained [:row :domain :manifests])
                       (select-keys (reservation-cut ctx slot) [:row :domain :manifests])))
                (is (= retained (reservation-cut ctx slot))))
            _ (is (= :owned-submission-retired (:reason (fixture/error-data #(xtdb/execute-tx! old-node [])))))
            before (read-slot! ctx slot)
            op (if pending :slot/release :slot/reserve)
            command (command! op "after-reopen" (:basis before))
            base (:base-url (get successor host/listener-key))
            request (-> (HttpRequest/newBuilder (URI/create (str base (get-in original [:routes op :path]))))
                        (.timeout (Duration/ofSeconds 15))
                        (.header "cookie" (:cookie writer))
                        (.header "x-gesso-proving-csrf" (:csrf-token writer))
                        (.header "content-type" "application/x-www-form-urlencoded")
                        (.POST (HttpRequest$BodyPublishers/ofString
                                (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))})))
                        (.build))
            fresh (atom [])
            response (observe-owned-operation! successor (if pending 2 1) fresh samples
                        #(.send (HttpClient/newHttpClient) request (HttpResponse$BodyHandlers/ofString)))
            after (read-slot! ctx slot)
            rows (xtdb/q node "SELECT * FROM gesso_live_outbox")]
        (is (= 200 (.statusCode response)))
        (is (= :confirmed (:resolution (settlement-of response))))
        (is (= (if pending :available :reserved) (get-in after [:state :slot/status])))
        (is (= (inc (get-in retained [:row :revision])) (get-in after [:row :revision])))
        (is (= (if pending 4 3) (count rows)))
        (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) rows))
        (is (every? #(= 1 (get (frequencies rows) %)) (or recovered (keys (:intents retained)))))
        (is (xtdb/policy-capture-origin-matches? (first @fresh) node))
        (is (not (xtdb/policy-capture-origin-matches? (first @fresh) old-node)))
        (doseq [capture captures]
          (is (not (xtdb/policy-capture-origin-matches? capture node))))
        (when custody-fixture/*selected?*
          (let [report (custody-fixture/lifetime-report config predecessor-custody private-custody
                         (custody-fixture/check! successor) substitutions)]
            (is (true? (:provisioning-and-manifest-preserved? report)))
            (is (true? (:generation-transition-matched? report)))
            (is (true? (:current-owner-observations? report)))
            (record-observation! [:provisioned :lifetime] report)))
        (record-observation! [(restart-role) :successor]
          {:distinct-generation? (not (identical? old-token (::host/owned-policy-token successor)))
           :http-status (.statusCode response) :resolution (:resolution (settlement-of response))
           :retained-intents-preserved? (every? #(= 1 (get (frequencies rows) %)) (keys (:intents retained)))
           :intent-count (count rows)
           :predecessor-captures-excluded? (every? #(not (xtdb/policy-capture-origin-matches? % node)) captures)}))
      (finally (host/stop! successor)))))

(defn exercise-installed! []
  (session/with-session-authority!
   #{:actor/writer :actor/reader}
   (fn [{:keys [source issue! revoke!]}]
     (fixture/with-temp-dir
      (fn [dir]
        (let [slot "s1" calls (atom []) admissions (atom []) refusals (atom []) caps (atom nil) samples (atom []) reads (atom []) publications (atom []) acquisition-report (atom nil)
              writer (issue! :actor/writer) reader (issue! :actor/reader)
              revoked (issue! :actor/reader) _ (revoke! (:session-id revoked))
              original (reservation/describe!)
              catalog (:catalog original)
              graph (dependency/build-application-dependency-graph! catalog)
              closure (dependency/check-application-dependencies! catalog graph)
              who (fn [request]
                    (let [acquired ((:acquire-principal! source) request)]
                      (when (= :authenticated (:status acquired)) (:principal-id acquired))))
              allowed? #(= :actor/writer (who %))
              request-providers (atom [])
              command-origins (atom [])
              principal-resolutions (atom [])
              reader-events (atom [])
              revoke-after-render (atom nil)
              invalid-page-content? (atom false)
              revoke-after-admission (atom nil)
              executor (fn [op]
                         (fn selected [{:keys [ctx arguments principal] :as invocation}]
                           (let [origin (server/current-command-origin invocation selected)
                                 route (transport/current-command-route invocation)]
                             ;; The actual HTTP thread records identity checks;
                             ;; assert them later on the test runner thread.
                             (swap! command-origins conj
                                    {:origin origin :route route
                                     :principal-matches? (and (some? principal)
                                                              (identical? principal (:principal origin))
                                                              (identical? principal (peek @principal-resolutions)))
                                     :invocation-matches? (= (select-keys invocation [:command-id :execution-id :operation :arguments])
                                                             (select-keys origin [:command-id :execution-id :operation :arguments]))}))
                           (when-not (= {:slot-id slot} arguments)
                             (throw (ex-info "Unexpected slot locator" {})))
                           (swap! calls conj op)
                           (swap! request-providers conj (:biff.xtdb/node ctx))
                           (let [before (:row (read-slot! ctx slot))
                                 attempt (try
                                           {:result (physical/execute-slot! ctx slot op :durable-outbox)}
                                           (catch clojure.lang.ExceptionInfo e
                                             ;; Only the exact known pre-plan rejection is a
                                             ;; semantic refusal. Never relabel an uncertain commit.
                                             (if (= {:physical-single-node-proving/rejection true
                                                     :reason :operation-precondition-not-met}
                                                    (ex-data e))
                                               {:refusal :operation-precondition-not-met}
                                               (throw e))))]
                             (if-let [refusal (:refusal attempt)]
                               (do (swap! refusals conj [op refusal])
                                   {:resolution :rejected :reason refusal})
                               (let [result (:result attempt)
                                     {:keys [state basis row]} (read-slot! (:ctx result) slot)]
                                 (when-not (= :committed (:commit/status result))
                                   (throw (ex-info "Missing commit" {})))
                                 (swap! samples conj (writer-sample op result before row))
                                 {:resolution :confirmed :outcome op
                                  :authoritative (protocol/authoritative {:presence :present :basis basis :projection state})})))))
              inputs {:executors (into {} (map (fn [op] [op (executor op)])) (:operation-ids original))
                      :principal-fn (fn [ctx]
                                      (let [principal (when (allowed? ctx) (identity/principal "actor/writer"))]
                                        (swap! principal-resolutions conj principal)
                                        principal))
                      :authorized? (fn [ctx id]
                                     (let [principal (who ctx)
                                           allowed (and (= slot id) (contains? #{:actor/writer :actor/reader} principal))]
                                       (swap! reader-events conj [:authorize (:uri ctx) id principal allowed])
                                       allowed))
                      :query (fn [ctx id] (let [principal (who ctx) result (read-slot! ctx id)]
                                            (swap! reads conj {:minimum (live/progression ctx) :result result})
                                            (let [observed (assoc result :slot-id id
                                                                  :csrf ((:browser-csrf-token! source) ctx principal)
                                                                  :permitted-operations (if (= :actor/writer principal)
                                                                                          (:operation-ids original) #{}))]
                                              (swap! reader-events conj [:query (:uri ctx) id principal observed])
                                              observed)))
                      :render (fn [{:keys [slot-id state] :as observed}]
                                (swap! reader-events conj [:render observed])
                                (when-let [id @revoke-after-render]
                                  (revoke! id))
                                (let [ctx (ui/with-optimistic-operation-capabilities {} @caps)]
                                  (into [:section {:id (reservation/target-id slot-id)}
                                         [:span (name (:slot/status state))]
                                         (when @invalid-page-content? [:script "undeclared()"])]
                                        (keep #(view/operation-control ctx % observed) (:operation-ids original)))))}
              {:keys [backbone capabilities]} (reservation/prepare-backbone! inputs)
              _ (reset! caps capabilities)
              artifact (or *browser-artifact* (fixture/child-path dir "reservation.js"))
              _ (when-not *browser-artifact* (fixture/record-artifact! backbone artifact))
              ;; A downstream author edits one named rule, not the framework.
              ;; Refuse before starting a host, then restore the integer literal.
              broken (assoc-in catalog [:invariants :slot/at-most-one-claim :expression 2 1] "1")
              rejected (with-redefs [pilot/reservation-catalog (constantly broken)]
                         (try (reservation/prepare! (assoc inputs :artifact-path artifact))
                              nil
                              (catch clojure.lang.ExceptionInfo e e)))
              _ (is (= :gesso.assurance.rule-type/invalid-rule-type (:error/type (ex-data rejected))))
              _ (is (= :expected-nonnullable-integers (:reason (ex-data rejected))))
              _ (is (= [:invariants :slot/at-most-one-claim :expression] (:source-path (ex-data rejected))))
              _ (is (= [:invariants :slot/at-most-one-claim] (:rule-path (ex-data rejected))))
              _ (is (= [:expression] (:at (ex-data rejected))))
              _ (is (= :integer (:left-type (ex-data rejected))))
              _ (is (= :string (:right-type (ex-data rejected))))
              _ (is (some-> rejected ex-message (.contains ":slot/at-most-one-claim")))
              _ (is (some-> (:repair (ex-data rejected)) (.contains "integer operands")))
              _ (is (empty? @calls))
              {:keys [assembly compiled]} (reservation/prepare! (assoc inputs :artifact-path artifact))
              delegate (browser-shell compiled artifact)
              install (atom nil) seeds (atom 0)
              resolve-id (fn [ctx _] (case (:query-string ctx) "scope=s1" slot "scope=other" "other" nil))
              transport-options {:assembled-operations
                      {:authorize-request?
                       (fn [ctx]
                         (let [principal (who ctx)
                               command (protocol/wire->command (edn/read-string (get-in ctx [:form-params transport/command-parameter])))]
                           (swap! admissions conj {:principal principal :path (:uri ctx) :command command})
                           (when-let [credential @revoke-after-admission]
                             (when (and (= :actor/writer principal)
                                        (= (:cookie credential) (get-in ctx [:headers "cookie"])))
                               (revoke! (:session-id credential))
                               (reset! revoke-after-admission nil)))
                           (= :actor/writer principal)))}
                      :assembled-fragments {:resolve-id resolve-id}
                      :assembled-sse {:resolve-id resolve-id :sse-options {:keepalive-ms 50}
                                      :session-authorized? #(contains? #{:actor/writer :actor/reader} (who %))}}
              expected-effects (merge (select-keys inputs [:executors :principal-fn :authorized? :query :render])
                                      {:compiled compiled :transport-options transport-options})
              effects (atom nil)
              factory-nodes (atom [])
              seed-capture (atom nil)
              ;; Declare the persisted layout at private host acquisition,
              ;; before any policy factory, manifest or guarded seed.
              base-config (cond-> (merge transport-options {:xtdb-config {} :source-id physical/outbox-source-id :rules-context {}
                      :model-descriptors [{:entity-type physical/table
                                           :identity {:graph-key :slot/id}
                                           :version physical/version-keys
                                           :document-schema [:map {:closed true}
                                                             [:xt/id :string] [:revision :int]
                                                             [:created-at :string] [:updated-at :string]
                                                             [:status :string] [:claims :int] [:audit-tag :string]]}]
                      :worker-options (cond-> {:worker-id "reservation-installed" :poll-ms 20}
                                        *maintenance-reclaim?* (assoc :lease-millis 8000))
                      :live-options {:rules [{:when-topic :gesso-proving-reservation
                                              :expand (fn [_ change] [(select-keys change [:topic :id])])}]}
                      :http-jdk {}})
                            *selected-manifest?*
                            (assoc :live-options {} :assembled-publication (reservation/publication-selection))
                            *owned-policy?*
                            (assoc :owned-submission-policy-factory!
                                   (fn [node infrastructure]
                                     (swap! factory-nodes conj node)
                                     (physical/selected-submission-policy! node slot infrastructure))))
              config (assoc base-config :pre-traffic-check!
                      (fn check! [system]
                                            (reset! install (inventory/require-reservation-routes! system assembly delegate))
                                            (reset! effects (inventory/require-reservation-deployment! system assembly delegate expected-effects
                                                                                           (assoc base-config :pre-traffic-check! check!)))
                                            (swap! seeds inc)
                                            (let [node (:xtdb/connectable system)
                                                  provider (if *owned-policy?* (xtdb/adapter-connectable! node) node)
                                                  ctx {:biff.xtdb/node provider :xtdb/connectable provider}]
                                              (when *owned-policy?*
                                                (is (= :waiting-for-activation (:status (lifecycle/status (get system managed/handle-key)))))
                                                (is (= 0 (:cycles (lifecycle/status (get system managed/handle-key)))))
                                                (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/reservation-observer"}))))
                                                (is (= :open (:phase (xtdb/owned-submission-policy-state node (xtdb/current-submission-policy-token node))))))
                                              (let [establishment (when *selected-manifest?* (check-manifest! system))
                                                    result (if *owned-policy?*
                                                             (do (ingress-fixture/check-census! system assembly delegate true)
                                                                 (reset! seed-capture (ingress-fixture/capture-bootstrap! node ctx slot))
                                                                 (:result @seed-capture))
                                                             (physical/initialize-slot! ctx slot))
                                                    row (:row (read-slot! (:ctx result) slot))]
                                                (when establishment
                                                  (is (< (:manifest-tx-id establishment) (:tx-id (xtdb/tx-consistency (:tx-result result))))))
                                                (swap! samples conj (writer-sample writers/bootstrap result nil row))
                                                (when *owned-policy?*
                                                  (ingress-fixture/check-domain-call! node (peek @samples) (first (:calls @seed-capture))))
                                                (= :committed (:commit/status result))))))
              ;; Start a real smaller host, not a fabricated diagnostic. The
              ;; selected gate refuses before the initializer or traffic.
              _ (when-not *owned-reopen?*
                  (let [omitted (try (host/start! assembly delegate (dissoc config :assembled-sse))
                           (catch clojure.lang.ExceptionInfo e e))
              _ (when (map? omitted) (host/stop! omitted))
              report (:report (ex-data omitted))
              _ (is (= ::inventory/incomplete-installation (:error/type (ex-data omitted))))
              _ (is (= :matched (:host report)))
              _ (is (= #{[:example/reservation :stream-route :reservation-slot]} (:missing report)))
              _ (is (zero? @seeds))
              substituted-calls (atom 0)
              substituted (try (host/start! assembly delegate
                                            (assoc-in config [:assembled-operations :authorize-request?]
                                                      (fn [_] (swap! substituted-calls inc) true)))
                               (catch clojure.lang.ExceptionInfo e e))
              _ (when (map? substituted) (host/stop! substituted))
              _ (is (= ::inventory/effect-binding-mismatch (:error/type (ex-data substituted))))
              _ (is (= :unobserved-or-mismatched (get-in (ex-data substituted) [:report :bindings :dispatch])))
              _ (is (= 0 @seeds @substituted-calls))
              substituted-rule (try (host/start! assembly delegate
                                                 (assoc-in config [:live-options :rules 0 :expand]
                                                           (fn [_ _] (swap! substituted-calls inc) [])))
                                    (catch clojure.lang.ExceptionInfo e e))
              _ (when (map? substituted-rule) (host/stop! substituted-rule))
              _ (is (= ::inventory/deployment-binding-mismatch (:error/type (ex-data substituted-rule))))
              _ (is (= #{[:live-options :rules 0 :expand]}
                       (get-in (ex-data substituted-rule) [:report :config-callbacks :mismatched])))
              _ (is (= 0 @seeds @substituted-calls))
              _ (when *owned-policy?*
                  ;; A genuine pending intent and the original acquisition
                  ;; constructor are not authority outside the scheduled lineage.
                  (let [error (fixture/error-data
                               (fn [] (host/start! assembly delegate
                                  (assoc config :pre-traffic-check!
                                    (fn [system]
                                      (let [node (:xtdb/connectable system)
                                            provider (xtdb/adapter-connectable! node)
                                            ctx {:xtdb/connectable provider :biff.xtdb/node provider}
                                            _ (physical/initialize-slot! ctx slot)
                                            _ (physical/execute-slot! ctx slot :slot/reserve :durable-outbox)
                                            pending (xtdb/q node "SELECT * FROM gesso_live_outbox")
                                            now (Instant/now)
                                            claim {:intent-id (:xt/id (first pending)) :source-id physical/outbox-source-id
                                                   :worker-id "reservation-installed" :lease-id (random-uuid)
                                                   :now now :lease-until (.plusSeconds now 30)}
                                            before (frontier/query-options! node)
                                            attempted (xtdb/capture-tx-api-calls! #(lease/acquire-pending! node claim))]
                                        (is (= 1 (count pending)))
                                        (is (= :pending (:gesso.live.outbox/status (first pending))))
                                        (is (= :threw (:outcome attempted)))
                                        (is (= :submission-policy-refused (:reason (ex-data (:error attempted)))))
                                        (is (= [] (:events attempted)))
                                        (is (= before (frontier/query-options! node)))
                                        (is (= pending (xtdb/q node "SELECT * FROM gesso_live_outbox")))
                                        (is (= 0 (:cycles (lifecycle/status (get system managed/handle-key)))))
                                        false))))))]
                    (is (= :pre-traffic-check-not-accepted (:reason error))))
                  (doseq [node @factory-nodes]
                    (is (nil? (xtdb/current-submission-policy-token node)))
                    (is (= :owned-submission-retired (:reason (fixture/error-data #(xtdb/execute-tx! node [])))))))]
                    nil))
              installed-config (cond custody-fixture/*selected?* (custody-fixture/configure! config dir)
                                 *owned-reopen?*
                                 (assoc config :xtdb-config
                                        {:log [:local {:path (fixture/child-path dir "reservation-log")}]
                                         :storage [:local {:path (fixture/child-path dir "reservation-storage")}]})
                                 :else config)
              _ (when custody-fixture/*selected?*
                  (custody-fixture/check-acquisition! assembly delegate installed-config))
              captures (atom []) retained-cut (atom nil) predecessor-custody (atom nil) predecessor-premise (atom nil) pending (atom nil) reclaimed-worker (atom nil)
              system (host/start! assembly delegate installed-config)
              base (:base-url (get system host/listener-key))
              client (HttpClient/newHttpClient)
              ctx {:xtdb/connectable (:xtdb/connectable system)}
              send! (fn [credential path body]
                      (let [b (-> (HttpRequest/newBuilder (URI/create (str base path)))
                                  (.timeout (Duration/ofSeconds 15))
                                  (.header "cookie" (:cookie credential))
                                  (.header "x-gesso-proving-csrf" (:csrf-token credential)))]
                        (when body (.header b "content-type" "application/x-www-form-urlencoded")
                              (.POST b (HttpRequest$BodyPublishers/ofString body)))
                        (.send client (.build b) (HttpResponse$BodyHandlers/ofString))))
              reader-get! (fn [credential path requirement handler]
                            (let [b (-> (HttpRequest/newBuilder (URI/create (str base path)))
                                        (.timeout (Duration/ofSeconds 15))
                                        (.header "cookie" (:cookie credential)))
                                  header (progression-http/encode-request-progression requirement)]
                              (when header (.header b progression-http/request-header-name header))
                              (.send client (.build b) handler)))
              stream-path (str (get-in original [:surface :stream-route]) "?scope=s1")
              fragment-path (str (get-in original [:surface :fragment-route]) "?scope=s1")
              subscriptions #(:subscription-count (live-source/stats (:source (:gesso.live/system system))))
              fragment! #(send! % (str (get-in original [:surface :fragment-route]) "?scope=s1") nil)
              command! (fn [op suffix basis]
                         (protocol/command {:command-id (identity/command-id (str "installed-" suffix))
                                            :execution-id (identity/execution-id (str "execution-" suffix))
                                            :operation op :arguments {:slot-id slot} :observed-basis basis}))
              post! (fn [credential op command]
                      (send! credential (get-in original [:routes op :path])
                             (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))})))]
          (try
            (when *browser-artifact*
              (let [response (send! reader "/reservation-assets/runtime.js" nil)]
                (is (= 200 (.statusCode response)))
                (is (= "text/javascript; charset=utf-8"
                       (.orElse (.firstValue (.headers response) "content-type") "")))
                (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") "")))
                (is (= (slurp artifact :encoding "UTF-8") (.body response)))))
            (if *owned-reopen?*
              (do
                (is (= 1 @seeds))
                (when custody-fixture/*selected?* (custody-fixture/check! system))
                (is (= :matched (:status @effects)))
                (doseq [[op expected] [[:slot/reserve 1] [:slot/release 2]]]
                  (let [before (read-slot! ctx slot)
                        command (command! op (name op) (:basis before))
                        response (observe-owned-operation! system expected captures samples #(post! writer op command))]
                    (is (= 200 (.statusCode response)))
                    (is (= :confirmed (:resolution (settlement-of response))))
                    (is (= expected (get-in (read-slot! ctx slot) [:row :revision])))))
                (is (= :available (get-in (read-slot! ctx slot) [:state :slot/status])))
                (is (= 2 (count (intent-ids ctx))))
                (when *selected-manifest?*
                  (check-manifest! system)
                  (let [observe #(cut/observe! system assembly delegate slot @samples %)
                        report (observe @captures)
                        missing (observe (subvec @captures 1))
                        copied (observe (assoc @captures 0 (into {} (first @captures))))
                        duplicate (observe (conj @captures (first @captures)))]
                    (is (= :observed (:status report)) (pr-str report))
                    (is (= 3 (:domain-matched-count report)))
                    (is (= 4 (:worker-matched-count report)))
                    (is (true? (:manifest-matched? report)))
                    (is (true? (:schema-matched? report)))
                    (is (= 9 (count (:matched-transaction-ids report))))
                    (is (empty? (:unexplained-committed-ids report)) (pr-str report))
                    (is (= :not-established (:complete-writer-coverage report)))
                    (is (contains? (:unqualified-ingress report) :raw-provider))
                    (record-observation! [(restart-role) :cut]
                      (assoc (select-keys report [:status :domain-matched-count :worker-matched-count
                                                 :schema-matched? :manifest-matched? :complete-writer-coverage :authority])
                             :matched-count (count (:matched-transaction-ids report))
                             :unexplained-count (count (:unexplained-committed-ids report))))
                    (let [live (boundary/observe! system assembly delegate slot)
                          refusal (fixture/error-data #(boundary/require-writer-isolation! system assembly delegate slot))]
                      (is (= :matched (:owner live)))
                      (is (= (set (keys (ingress/reviewed-entry-points)))
                             (set (keys (:paths live))) (:open-duties live)))
                      (doseq [id [:adapter :manifest :reservation-bootstrap :reservation-operation :lease :acknowledgment]]
                        (is (= :selected-policy-boundary-present (get-in live [:paths id :status]))))
                      (is (= :raw-owner-access-present (get-in live [:paths :raw-provider :status])))
                      (is (= :not-selected-not-excluded (get-in live [:paths :mapped-initializer :status])))
                      (is (= :unqualified (get-in live [:paths :external-storage :status])))
                      (is (= :raw-provider-exclusion-not-established (:reason refusal)))
                      (is (= :blocked (:status live)))
                      (is (= :none (:authority live)))
                      (doseq [[owner selected-slot] [[(with-meta system {:copy true}) slot] [system "other"]]]
                        (let [error (fixture/error-data #(boundary/require-writer-isolation! owner assembly delegate selected-slot))]
                          (is (= :selected-owner-unobserved (:reason error)))
                          (is (every? #(= :unobserved (:status %)) (vals (get-in error [:report :paths])))))))
                    (is (= 2 (count (:unexplained-committed-ids missing))))
                    (is (= 1 (:invalid-capture-count copied)))
                    (is (= (:unexplained-committed-ids missing) (:unexplained-committed-ids copied)))
                    (is (= 2 (count (:duplicate-evidence-ids duplicate))))
                    (is (= (:unexplained-committed-ids missing) (:unexplained-committed-ids duplicate)))
                    (reset! predecessor-premise
                            (mapv #(select-keys % [:assumption :premise-fingerprint])
                                  (boundary/prepare-release-premises! system assembly delegate slot)))
                    (let [raw (raw-xt/execute-tx (:xtdb/connectable system)
                                [[:put-docs :reservation_unreviewed {:xt/id "outside" :value 1}]])
                          id (:tx-id (xtdb/tx-consistency raw))
                          after (observe @captures)]
                      (is (integer? id))
                      (is (= :observed (:status after)))
                      (is (= #{id} (:unexplained-committed-ids after)))
                      (is (= (:matched-transaction-ids report) (:matched-transaction-ids after)))
                      (record-observation! [(restart-role) :raw-bypass]
                        {:unexplained-count (count (:unexplained-committed-ids after))
                         :original-matches-preserved? (= (:matched-transaction-ids report) (:matched-transaction-ids after))})
                      ;; A second, valid DDL transaction is not a bootstrap
                      ;; declaration merely because it has the same grammar.
                      (let [ddl (raw-xt/execute-tx (:xtdb/connectable system)
                                  [["CREATE TABLE \"public\".\"reservation_unreviewed_schema\" (\"_id\", \"value\")"]])
                            ddl-id (:tx-id (xtdb/tx-consistency ddl))
                            observed (observe @captures)]
                        (is (integer? ddl-id))
                        (is (= :observed (:status observed)))
                        (is (true? (:schema-matched? observed)))
                        (is (= #{id ddl-id} (:unexplained-committed-ids observed)))
                        (is (= (:matched-transaction-ids report) (:matched-transaction-ids observed))))
                      (is (= :current-release-premises-matched
                             (:status (boundary/match-current-release-premises! system assembly delegate slot @predecessor-premise))))
                      (is (= :raw-provider-exclusion-not-established
                             (:reason (fixture/error-data #(boundary/require-writer-isolation! system assembly delegate slot @predecessor-premise)))))
                      (is (= :raw-provider-exclusion-not-established
                             (:reason (fixture/error-data #(boundary/require-writer-isolation! system assembly delegate slot)))))))
                  (let [node (:xtdb/connectable system)
                        descriptor (reservation/publication-descriptor)
                        ops [["ASSERT 0 = (SELECT COUNT(*) FROM gesso_publication_manifests WHERE _id = ?)" physical/outbox-source-id]
                             ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_live_outbox WHERE gesso$live$outbox$source_id = ?)" physical/outbox-source-id]
                             [:put-docs :gesso_publication_manifests {:xt/id physical/outbox-source-id :profile-version 1 :descriptor descriptor}]]
                        before (frontier/query-options! node)]
                    (doseq [bad [ops (subvec ops 1) (assoc-in ops [2 2 :descriptor] "foreign")]]
                      (let [attempt (xtdb/capture-tx-api-calls! #(xtdb/execute-tx! node bad))]
                        (is (= :threw (:outcome attempt)))
                        (is (= :submission-policy-refused (:reason (ex-data (:error attempt)))))
                        (is (empty? (:events attempt)))))
                    (is (= before (frontier/query-options! node))))))
              (do
            (is (= 1 @seeds))
            (is (= :matched (:status @effects)))
            (is (= :no-mapped-initializer (:initializer-scope @effects)))
            (is (= {:scope :matched :authorized? :matched :query :matched :render :matched}
                   (:reader-callbacks @effects)))
            (is (= :matched (get-in @effects [:config-callbacks :status])))
            (is (= :not-established (:complete-writer-coverage @effects)))
            (doseq [k [:authorized? :query :render]]
              (doseq [bad [(dissoc expected-effects k) (assoc expected-effects k (constantly nil))]]
                (let [error (fixture/error-data #(inventory/require-reservation-deployment!
                                                  system assembly delegate bad config))]
                  (is (= ::inventory/deployment-binding-mismatch (:error/type error)))
                  (is (= :unobserved-or-mismatched (get-in error [:report :reader-callbacks k]))))))
            (doseq [[field bad path] [[:unexpected (update-in config [:live-options :rules 0] dissoc :expand)
                                       [:live-options :rules 0 :expand]]
                                      [:missing (assoc-in config [:rules-context :extra] identity)
                                       [:rules-context :extra]]
                                      [:mismatched (assoc config :pre-traffic-check! (constantly true))
                                       [:pre-traffic-check!]]]]
              (let [error (fixture/error-data #(inventory/require-reservation-deployment!
                                                system assembly delegate expected-effects bad))]
                (is (= ::inventory/deployment-binding-mismatch (:error/type error)))
                (is (= #{path} (get-in error [:report :config-callbacks field])))))
            (doseq [[binding bad] [[:executor (assoc-in expected-effects [:executors :slot/reserve] (constantly nil))]
                                   [:principal (assoc expected-effects :principal-fn (constantly nil))]
                                   [:reader (assoc expected-effects :compiled (with-meta compiled {:foreign true}))]
                                   [:initializer (assoc expected-effects :mapped-policy {:initializer []})]]]
              (let [error (try (inventory/require-effect-bindings! system assembly delegate bad)
                               (catch clojure.lang.ExceptionInfo e e))]
                (is (= ::inventory/effect-binding-mismatch (:error/type (ex-data error))))
                (is (= :unobserved-or-mismatched (get-in (ex-data error) [:report :bindings binding])))))
            (is (= :selected-installation-matched (:status @install)))
            (is (= (:source-fingerprint original) (:source-fingerprint @install)))
            (is (= 4 (count (:required-routes @install))))
            (is (= (:required-routes @install) (:observed-routes @install)))
            (is (= #{:slot/reserve :slot/release} (:required-writer-operations @install)))
            (is (= #{} (:observed-writer-operations @install)))
            (is (= :required-unqualified (:bootstrap-writer @install)))
            (let [ingress (:writer-ingress @install)]
              (is (= :current (:owner ingress)))
              (is (= (if *owned-policy?* :other-registered :unregistered) (:adapter-policy ingress)))
              (is (= :unqualified (:bootstrap ingress)))
              (is (= #{:slot/reserve :slot/release} (:operation-executors ingress)))
              (is (every? (:explicit-config-callbacks ingress)
                          [[:pre-traffic-check!] [:live-options :rules 0 :expand]
                           [:assembled-operations :authorize-request?]]))
              (is (= :not-established (:continuous-mediation ingress)))
              (is (= :not-established (:callback-body-exclusion ingress))))
            (is (= :not-established (:writer-generation @install)))
            (is (= :not-established (:complete-writer-coverage @install)))
            (is (= :none (:authority @install)))
            (is (= :not-issued (:certificate @install)))
            (is (= :unobserved (:host (inventory/observe-reservation! (with-meta system {:copy true}) assembly delegate))))
            (is (= :unobserved (:host (inventory/observe-reservation! system assembly (constantly nil)))))
            (let [writer-page (send! writer "/reservation-observer" nil)
                  reader-page (send! reader "/reservation-observer" nil)
                  denied-page (send! revoked "/reservation-observer" nil)
                  asset (send! writer "/reservation-assets/runtime.js" nil)]
              (is (= 200 (.statusCode writer-page) (.statusCode reader-page) (.statusCode asset)))
              (is (= 403 (.statusCode denied-page)))
              (is (.contains (.body writer-page) "hx-post="))
              (is (not (.contains (.body reader-page) "hx-post=")))
              (is (= (slurp artifact :encoding "UTF-8") (.body asset))))
            ;; The initial page must apply the same content admission as
            ;; managed fragment responses, without banning shell asset scripts.
            (reset! invalid-page-content? true)
            (let [response (try (send! reader view/page-uri nil)
                                (finally (reset! invalid-page-content? false)))]
              (is (= 500 (.statusCode response)))
              (is (= "Invalid selected page content." (.body response)))
              (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") ""))))
            (is (= 200 (.statusCode (send! reader view/page-uri nil))))
            ;; The full document is a protected reader too. Revocation during
            ;; the original rendering must prevent disclosure, not merely
            ;; deny subsequent fragment requests.
            (let [late (issue! :actor/reader)]
              (reset! reader-events [])
              (reset! revoke-after-render (:session-id late))
              (let [response (try (send! late "/reservation-observer" nil)
                                  (finally (reset! revoke-after-render nil)))
                    [admit query render handoff :as events] @reader-events]
                (is (= 403 (.statusCode response)))
                (is (= "Denied" (.body response)))
                (is (= 4 (count events)))
                (is (= [:authorize "/reservation-observer" slot :actor/reader true] admit))
                (is (= [:query "/reservation-observer" slot :actor/reader] (subvec query 0 4)))
                (is (= :render (first render)))
                (is (identical? (peek query) (second render)))
                (is (= [:authorize "/reservation-observer" slot nil false] handoff))))
            (reset! reader-events [])
            (if *browser-observe!*
              (*browser-observe!*
               {:base base :artifact artifact :writer writer :reader reader
                :subscriptions subscriptions :admissions! #(deref admissions)
                :reader-events! #(deref reader-events)
                :writer-samples! #(filterv (comp (:operation-ids original) :path) @samples)
                :cut! (fn [] {:row (:row (read-slot! ctx slot))
                              :history (domain-history ctx) :intents (intent-ids ctx)
                              :calls @calls :refusals @refusals})
                :writer-report! #(writers/observe! system assembly delegate slot @samples)})
              (let [initial (read-slot! ctx slot)]
              (is (= :available (get-in initial [:state :slot/status])))
              ;; Writer is admitted, but the current business prestate refuses Release.
              (let [history (domain-history ctx) intents (intent-ids ctx)
                    durable-cut (reservation-cut ctx slot)
                    submitted (frontier/query-options! (:xtdb/connectable ctx))
                    command (command! :slot/release "wrong-state" (:basis initial))
                    response (post! writer :slot/release command)
                    settlement (settlement-of response)]
                (is (= 200 (.statusCode response)))
                (is (= :rejected (:resolution settlement)))
                (is (= "operation-precondition-not-met" (:reason settlement)))
                (is (= (:command-id command) (:command-id settlement)))
                (is (= (:execution-id command) (:execution-id settlement)))
                (is (nil? (:authoritative settlement)))
                (is (= [:slot/release] @calls))
                (is (= [[:slot/release :operation-precondition-not-met]] @refusals))
                (is (= (:row initial) (:row (read-slot! ctx slot))))
                (is (= history (domain-history ctx)))
                (is (= #{} intents (intent-ids ctx)))
                (is (= durable-cut (reservation-cut ctx slot)))
                (is (= submitted (frontier/query-options! (:xtdb/connectable ctx)))))
              ;; A valid session cannot choose a foreign scope through the
              ;; resolver. A revocation during rendering must suppress bytes
              ;; even after the original query and renderer have run.
              (let [fragment-route (get-in original [:surface :fragment-route])
                    stream-route (get-in original [:surface :stream-route])
                    late (issue! :actor/reader)]
                (reset! reader-events [])
                (doseq [route [fragment-route stream-route]]
                  (let [response (reader-get! reader (str route "?scope=other") nil (HttpResponse$BodyHandlers/ofString))]
                    (is (= 403 (.statusCode response)))
                    (is (not (str/includes? (.body response) (reservation/target-id slot))))))
                (is (= [[:authorize fragment-route "other" :actor/reader false]
                        [:authorize stream-route "other" :actor/reader false]] @reader-events))
                (is (= 0 (subscriptions)))
                (reset! reader-events [])
                (reset! revoke-after-render (:session-id late))
                (let [response (try (reader-get! late fragment-path nil (HttpResponse$BodyHandlers/ofString))
                                    (finally (reset! revoke-after-render nil)))
                      [admit query render handoff :as events] @reader-events]
                  (is (= 403 (.statusCode response)))
                  (is (= "Fragment request not admitted." (.body response)))
                  (is (= 4 (count events)))
                  (is (= [:authorize fragment-route slot :actor/reader true] admit))
                  (is (= [:query fragment-route slot :actor/reader] (subvec query 0 4)))
                  (is (= :render (first render)))
                  (is (identical? (peek query) (second render)))
                  (is (= [:authorize fragment-route slot nil false] handoff))))
              (reset! reader-events [])
              (let [before-sub (subscriptions)
                    denied-stream (reader-get! revoked stream-path nil (HttpResponse$BodyHandlers/ofString))
                    after-denial (subscriptions)
                    stream (reader-get! reader stream-path nil (HttpResponse$BodyHandlers/ofInputStream))
                    after-open (subscriptions)
                    _ (reset! reads [])
                    denied-fragment (reader-get! revoked fragment-path nil (HttpResponse$BodyHandlers/ofString))
                    denied-reads @reads]
                (is (some #{[:authorize (get-in original [:surface :stream-route]) slot :actor/reader true]} @reader-events))
                (is (some #{[:authorize (get-in original [:surface :fragment-route]) slot nil false]} @reader-events))
                (is (every? #(= :authorize (first %)) @reader-events))
                (with-open [input (BufferedReader. (InputStreamReader. (.body stream) StandardCharsets/UTF_8))]
                  (loop [before initial ops [:slot/reserve :slot/release]]
                    (when-let [op (first ops)]
                      (let [fragment (fragment! writer)
                            command (command! op (name op) (:basis before))
                            path (get-in original [:routes op :path])]
                        (is (= 200 (.statusCode fragment)))
                        (is (.contains (.body fragment) (str "hx-post=\"" path "\"")))
                        ;; The reader can see the Reserved slot, but cannot submit Release
                        ;; even when its business guard would permit the writer to do so.
                        (when (= :slot/release op)
                          (await-dispatch! (get system managed/handle-key) 1)
                          (let [history (domain-history ctx) intents (intent-ids ctx)
                                durable-cut (reservation-cut ctx slot)
                                submitted (frontier/query-options! (:xtdb/connectable ctx))
                                read-response (fragment! reader)
                                denied (post! reader op (command! op "reader" (:basis before)))]
                            (is (= :reserved (get-in before [:state :slot/status])))
                            (is (= 200 (.statusCode read-response)))
                            (is (.contains (.body read-response) "reserved"))
                            (is (not (.contains (.body read-response) "hx-post=")))
                            (is (= 403 (.statusCode denied)))
                            (is (= "Command request not admitted." (.body denied)))
                            (is (= [:slot/release :slot/reserve] @calls))
                            (is (= [[:slot/release :operation-precondition-not-met]] @refusals))
                            (is (= (:row before) (:row (read-slot! ctx slot))))
                            (is (= history (domain-history ctx)))
                            (is (= 1 (count intents)))
                            (is (= intents (intent-ids ctx)))
                            (is (= durable-cut (reservation-cut ctx slot)))
                            (is (= submitted (frontier/query-options! (:xtdb/connectable ctx))))))
                        (let [response (if *owned-policy?*
                                         (observe-owned-operation! system (if (= :slot/reserve op) 1 2) captures samples
                                                                   #(post! writer op command))
                                         (post! writer op command))
                              settlement (settlement-of response)
                              after (read-slot! ctx slot)]
                          (is (= 200 (.statusCode response)))
                          (is (= :confirmed (:resolution settlement)))
                          (is (= (:command-id command) (:command-id settlement)))
                          (is (= (:execution-id command) (:execution-id settlement)))
                          (is (= (:state after) (get-in settlement [:authoritative :projection])))
                          (is (= :matched-abstract-transition (:status (transition/require-transition! graph closure op (:state before) {} (:state after)))))
                          (is (= (inc (get-in before [:row :revision])) (get-in after [:row :revision])))
                          (is (= (get-in before [:row :audit-tag]) (get-in after [:row :audit-tag])))
                          (let [pending (future (next-publication! input))
                                payload (deref pending 25000 ::timeout)]
                            (when-not (map? payload)
                              (do (.close (.body stream))
                                  (throw (ex-info "Reservation publication missing." {:payload payload}))))
                            (check-publication-origin! ctx original slot (peek @samples) payload)
                            (let [requirement (progression/wire->requirement (:progression payload))
                                  _ (reset! reads [])
                                  _ (reset! reader-events [])
                                  response (reader-get! reader fragment-path requirement (HttpResponse$BodyHandlers/ofString))
                                  fragment-route (get-in original [:surface :fragment-route])
                                  [admit query render handoff :as events]
                                  (remove #(and (= :authorize (first %))
                                                (= (get-in original [:surface :stream-route]) (second %))) @reader-events)
                                  replacement (xml/parse (ByteArrayInputStream. (.getBytes (.body response) StandardCharsets/UTF_8)))]
                              (is (= 4 (count events)))
                              (is (= [:authorize fragment-route slot :actor/reader true] admit handoff))
                              (is (= [:query fragment-route slot :actor/reader] (subvec query 0 4)))
                              (is (= :render (first render)))
                              (is (identical? (peek query) (second render)))
                              (is (= (:state after) (:state (peek query))))
                              (swap! publications conj {:operation op :before (:state before) :settlement settlement
                                                        :payload payload :reads @reads
                                                        :fragment (assoc (reader-response response reader :reader) :replacement replacement)})))
                          (recur after (next ops))))))
                  (let [sample {:source-fingerprint (:source-fingerprint original) :slot slot
                                :stream (reader-response stream reader :reader)
                                :denied-stream (reader-response denied-stream revoked :anonymous)
                                :denied-fragment (assoc (reader-response denied-fragment revoked :anonymous) :body (.body denied-fragment))
                                :denied-reads denied-reads :subscriptions-before before-sub
                                :subscriptions-after-denial after-denial :subscriptions-after after-open
                                :publications @publications}
                        compare! acquisition/compare-acquisition!
                        report (compare! sample)
                        routes #{[:example/reservation :stream-route :reservation-slot]
                                 [:example/reservation :fragment-route :reservation-slot]}]
                    (reset! acquisition-report report)
                    (is (= (:operation-ids original) (:observed-publications report) (:observed-fragment-operations report)) (pr-str report))
                    (is (= routes (:observed-dispatch report) (:observed-denials report)) (pr-str report))
                    (is (= :not-observed (:browser-adoption report)))
                    (is (= :none (:authority report)))
                    (doseq [bad [(update sample :publications pop)
                                 (assoc-in sample [:publications 0 :payload :invalidation :id] "wrong")
                                 (update sample :publications conj (first @publications))]]
                      (is (contains? (:unobserved-dispatch (compare! bad)) [:example/reservation :stream-route :reservation-slot])))
                    (doseq [bad [(assoc-in sample [:publications 1 :fragment :progression-header] nil)
                                 (assoc-in sample [:publications 1 :reads] [])
                                 (assoc-in sample [:publications 1 :fragment :replacement :attrs :id] "wrong")]]
                      (is (= #{:slot/release} (:missing-fragment-operations (compare! bad)))))
                    (is (= routes (:unobserved-denials (compare! (assoc sample :denied-reads [{}] :subscriptions-after-denial 1))))))))
              (let [final (read-slot! ctx slot)]
                (is (= (:state initial) (:state final)))
                (is (= 2 (get-in final [:row :revision])))
                (is (= 0 (get-in final [:row :claims])))
                (is (= "preserved" (get-in final [:row :audit-tag])))
                (is (= [:slot/release :slot/reserve :slot/release] @calls))
                (is (= [[:actor/writer :slot/release] [:actor/writer :slot/reserve]
                        [:actor/reader :slot/release] [:actor/writer :slot/release]]
                       (mapv (fn [a] [(:principal a) (get-in a [:command :operation])]) @admissions)))
                (is (= 2 (count (intent-ids ctx)))))
              (when *owned-policy?*
                (await-dispatch! (get system managed/handle-key))
                (callbacks/check-ingress! {:node (:xtdb/connectable system) :snapshot! #(reservation-cut ctx slot)
                                           :basis (:basis (read-slot! ctx slot)) :writer writer :issue! issue!
                                           :revoke-after-admission revoke-after-admission :admissions admissions
                                           :principals principal-resolutions :calls calls :origins command-origins
                                           :send! send! :post! post! :command! command! :routes (:routes original)}))
              (let [observe #(writers/observe! system assembly delegate slot %)
                    required #{writers/bootstrap :slot/reserve :slot/release}
                    report (observe @samples)]
                (is (= [writers/bootstrap :slot/reserve :slot/release] (mapv :path @samples)))
                (is (= :observed (:retained-snapshot report)))
                (is (= (if *owned-policy?* :matched-selected-current :unobserved)
                       (:installed-policy-generation report)))
                (is (= :not-established (:generation-correspondence report)))
                (is (= required (:required-writers report) (:observed-writers report)) (pr-str report))
                (is (empty? (:missing-writers report)))
                (is (empty? (:unmatched-sample-indices report)))
                (is (= 0 (:unmatched-version-times report) (:unmatched-version-rows report) (:missing-version-rows report)) (pr-str report))
                (is (= (:source-fingerprint original) (:source-fingerprint report)))
                (is (= :not-established (:complete-writer-coverage report)))
                (is (= :none (:authority report)))
                (is (= :not-issued (:certificate report)))
                (let [id :operational-job/reservation-installed
                      offered {:lifecycle {:writer report :acquisition @acquisition-report}}
                      reviewed (jobs/review! {id offered})]
                  (is (original-lifecycle-matches? (:lifecycle offered)))
                  (is (= #{id} (:mismatched-jobs reviewed)))
                  (is (= #{:operational-job/claim-orders :operational-job/claim-acquisition :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery :operational-job/writer-isolation-lifecycle} (:missing-jobs reviewed)))
                  (is (= :not-performed (:qualification reviewed)))
                  (doseq [bad [(update offered :lifecycle dissoc :writer)
                               (update offered :lifecycle dissoc :acquisition)
                               (assoc-in offered [:lifecycle :writer :unmatched-version-times] 1)
                               (assoc-in offered [:lifecycle :writer :unmatched-version-rows] 1)
                               (assoc-in offered [:lifecycle :writer :missing-version-rows] 1)
                               (update-in offered [:lifecycle :writer] dissoc :unmatched-version-rows)
                               (update-in offered [:lifecycle :writer] dissoc :missing-version-rows)
                               (assoc-in offered [:lifecycle :acquisition :observed-publications] #{:slot/reserve})
                               (assoc-in offered [:lifecycle :acquisition :observed-denials] #{})
                               (assoc-in offered [:lifecycle :writer :source-fingerprint] "foreign")]]
                    (is (not (original-lifecycle-matches? (:lifecycle bad)))))
                  (when-not *owned-policy?*
                    (record-observation! [:writer] report)
                    (record-observation! [:acquisition] @acquisition-report)))
                (doseq [i (range 3)]
                  (let [missing (observe (into [] (keep-indexed #(when (not= i %1) %2)) @samples))]
                    (is (= #{(:path (nth @samples i))} (:missing-writers missing)))
                    (is (= 1 (:unmatched-version-times missing)))))
                (doseq [bad [(assoc-in @samples [1 :tx-id] (get-in @samples [2 :tx-id]))
                             (assoc-in @samples [1 :intents] [])
                             (assoc-in @samples [1 :commit-status] :aborted)
                             (assoc-in @samples [1 :after :audit-tag] "wrong")
                             (assoc-in @samples [1 :before :revision] 99)]]
                  (let [r (observe bad)]
                    (is (contains? (:missing-writers r) :slot/reserve))
                    (is (contains? (:unmatched-sample-indices r) 1))))
                (let [foreign (writers/observe! (with-meta system {:copy true}) assembly delegate slot @samples)]
                  (is (= required (:missing-writers foreign)))
                  (is (= :unavailable (:retained-snapshot foreign)))
                  (is (= :unobserved (:installed-policy-generation foreign))))
                (if *owned-policy?*
                  (let [node (:xtdb/connectable system)
                        handle (xtdb/adapter-connectable! node)
                        worker (get system managed/handle-key)
                        done (await-dispatch! worker)
                        rows (xtdb/q node "SELECT * FROM gesso_live_outbox")
                        before (frontier/query-options! node)
                        history (domain-history ctx)
                        attempted (xtdb/capture-tx-api-calls!
                                   #(xtdb/execute-tx! handle [[:put-docs physical/table (physical/initial-document "outside")]]))]
                    (is (= 2 (:total-dispatch-accepted done)))
                    (is (= 2 (count rows)))
                    (is (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) rows))
                    (is (= 3 (count @request-providers)))
                    (is (every? #(and (not (identical? node %)) (xtdb/same-connectable? node %)) @request-providers))
                    (is (= :threw (:outcome attempted)))
                    (is (= :submission-policy-refused (:reason (ex-data (:error attempted)))))
                    (is (= [] (:events attempted)))
                    (is (= before (frontier/query-options! node)))
                    (is (= history (domain-history ctx)))
                    (is (= [] (xtdb/q node "SELECT * FROM gesso_publication_manifests")))
                    (is (= 0 (:unmatched-version-rows (observe @samples))))
                    (record-observation! [:owned]
                      {:generation (:installed-policy-generation report)
                       :adapter-refusal (:reason (ex-data (:error attempted)))
                       :provider-api-calls (count (:events attempted))
                       :frontier-unchanged? (= before (frontier/query-options! node))
                       :acknowledged (:total-dispatch-accepted done)}))
                  (do
                ;; An extra row in the SAME physical transaction as a matched
                ;; operation used to vanish into the set of covered times.
                (let [before (:row (read-slot! ctx slot))
                      execute xtdb/execute-tx-from!
                      injected (atom 0)
                      result (with-redefs [xtdb/execute-tx-from!
                                           (fn [context ops & opts]
                                             (if (some #(and (= :put-docs (first %)) (= physical/table (second %))) ops)
                                               (do (swap! injected inc)
                                                   (apply execute context (conj (vec ops) [:put-docs physical/table (physical/initial-document "extra-slot")]) opts))
                                               (apply execute context ops)))]
                               (physical/execute-slot! (assoc ctx :biff.xtdb/node (:xtdb/connectable ctx)) slot :slot/reserve :durable-outbox))
                      after (:row (read-slot! (:ctx result) slot))
                      _ (swap! samples conj (writer-sample :slot/reserve result before after))
                      extra (observe @samples)]
                  (is (= 1 @injected))
                  (is (= :committed (:commit/status result)))
                  (is (= (physical/initial-document "extra-slot") (:row (read-slot! (:ctx result) "extra-slot"))))
                  (is (= required (:observed-writers extra)))
                  (is (empty? (:unmatched-sample-indices extra)))
                  (is (= 0 (:unmatched-version-times extra) (:missing-version-rows extra)) (pr-str extra))
                  (is (= 1 (:unmatched-version-rows extra)) (pr-str extra))
                  (is (not (original-lifecycle-matches? {:writer extra :acquisition @acquisition-report})))
                  (record-observation! [:unmediated-controls :same-transaction-unmatched-rows] (:unmatched-version-rows extra)))
                ;; Deliberately introduce a real, unobserved domain version
                ;; after the normal lifecycle. A complete selected path set
                ;; is not sufficient to explain even this table's history.
                (let [row (:row (read-slot! ctx slot))
                      receipt (xtdb/execute-tx! (:xtdb/connectable system)
                                               [[:put-docs physical/table (assoc row :audit-tag "outside")]])
                      extra (observe @samples)]
                  (is (some? (:tx-result receipt)))
                  (is (= required (:observed-writers extra)))
                  (is (= 1 (:unmatched-version-times extra)))
                  (is (= 2 (:unmatched-version-rows extra)) (pr-str extra))
                  (is (not (original-lifecycle-matches? {:writer extra :acquisition @acquisition-report})))
                  (record-observation! [:unmediated-controls :outside-unmatched-rows] (:unmatched-version-rows extra))
                  (is (= :not-established (:complete-writer-coverage extra)))))))))))
            (when *maintenance-reclaim?*
              (let [command (command! :slot/reserve "reclaim-after-lost-lease" (:basis (read-slot! ctx slot)))]
                (reset! reclaimed-worker
                        (maintenance-fixture/exercise-reclaim! system #(peek @samples)
                          #(post! writer :slot/reserve command)))))
            (when *pending-reopen?*
              (let [before (read-slot! ctx slot)
                    command (command! :slot/reserve "pending-before-reopen" (:basis before))
                    observed (ingress-fixture/capture-pending! (:xtdb/connectable system)
                               (get system managed/handle-key) #(peek @samples) #(post! writer :slot/reserve command))]
                (is (= 200 (.statusCode (get-in observed [:capture :result]))))
                (is (= :confirmed (:resolution (settlement-of (get-in observed [:capture :result])))))
                (reset! pending observed)))
            (when *owned-reopen?*
              (reset! retained-cut (reservation-cut ctx slot)))
            (when custody-fixture/*selected?*
              (reset! predecessor-custody (custody-fixture/check! system)))
            (finally (host/stop! system)))
          (when *owned-policy?*
            (let [node (:xtdb/connectable system)]
              (is (nil? (xtdb/current-submission-policy-token node)))
              (let [reason (:reason (fixture/error-data #(xtdb/execute-tx! node [])))]
                (is (= :owned-submission-retired reason))
                (when-not *owned-reopen?* (record-observation! [:owned :retired] reason)))
              (is (= :invalid-adapter-connectable (:reason (fixture/error-data #(xtdb/execute-tx! (first @request-providers) [])))))))
          (when-let [successor @reclaimed-worker]
            (maintenance-fixture/check-retired! successor))
          (when custody-fixture/*selected?*
            (is (= :local-custody-owner-not-current
                   (:reason (ex-data (custody-fixture/problem #(host/read-local-store-binding! system)))))))
          (when *selected-manifest?*
            (is (= :selected-owner-unobserved
                   (:reason (fixture/error-data #(boundary/match-current-release-premises! system assembly delegate slot @predecessor-premise))))))
          (when *owned-reopen?*
            (exercise-owned-reopen! system assembly delegate installed-config expected-effects
                                    slot @retained-cut @captures @seed-capture samples @predecessor-premise writer original command! @pending @predecessor-custody))
          (is (= @calls (mapv #(get-in % [:origin :operation]) @command-origins)))
          (is (= (count @calls) (count (remove nil? @principal-resolutions))))
          (is (= (if (and *owned-policy?* (not *owned-reopen?*) (not *browser-observe!*)) 2 0)
                 (count (filter nil? @principal-resolutions))))
          (is (every? #(= "actor/writer" (identity/raw-value %)) (remove nil? @principal-resolutions)))
          (doseq [[op {:keys [origin route principal-matches? invocation-matches?]}]
                  (map vector @calls @command-origins)]
            (is (= op (:operation origin) (:operation route)))
            (is (= (get-in original [:routes op :path]) (:uri route)))
            (is (= :matched-canonical-htmx-handoff (:evidence route)))
            (is (true? principal-matches?))
            (is (true? invocation-matches?)))
          (let [retired (inventory/observe-reservation! system assembly delegate)]
            (is (= :unobserved (:host retired)))
            (is (= 4 (count (:missing retired))))
            (is (= :incomplete-or-mismatched (:status retired)))
            (is (= :unavailable (:retained-snapshot (writers/observe! system assembly delegate slot @samples)))))))))))

(deftest installed-reserve-release-preserves-original-frame
  ;; The browser invokes this exact var with its own observation callback.
  ;; Keep that lane on the original browser fixture; the JVM job requires
  ;; all four independently executed installation variants and one marker.
  (if *browser-observe!*
    (exercise-installed!)
    (binding [*acceptance-observations* (atom {})]
      (exercise-installed!)
      (binding [*owned-policy?* true] (exercise-installed!))
      (binding [*owned-policy?* true *owned-reopen?* true *selected-manifest?* true]
        (exercise-installed!)
        (custody-fixture/exercise! exercise-installed!))
      (let [id :operational-job/reservation-installed
            offered {:lifecycle @*acceptance-observations*}]
        (is (= #{id} (:matched-jobs (jobs/review! {id offered}))) (pr-str offered))
        (doseq [role [:writer :acquisition :unmediated-controls :owned :restart :provisioned]]
          (is (= #{id} (:mismatched-jobs (jobs/review! {id (update offered :lifecycle dissoc role)})))))
        (observation/emit! id offered)))))
