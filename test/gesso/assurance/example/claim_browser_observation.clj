(ns gesso.assurance.example.claim-browser-observation
  "Explicit Chromium lane for the source-owned Claim host. Never substitute
   HTTP-only observations when Chromium fails to load the application."
  (:require [clojure.edn :as edn]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t :refer [is]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.claim-generation-fixture :as generation]
            [gesso.assurance.example.claim-browser-matrix-observation :as matrix-observation]
            [gesso.assurance.example.claim-recovery-fetch-observation :as recovery-fetch]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec]
            [clojure.xml :as xml])
  (:import [com.microsoft.playwright APIResponse BrowserContext Page Request Response Route Route$FulfillOptions]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.util Arrays]
           [java.util.function Consumer BooleanSupplier]))

(defn- capture-claim! [^Page page base]
  (let [responses (atom [])]
    (.onResponse page (reify Consumer
                        (accept [_ response]
                          (when (and (= (str base "/operations/request/claim") (.url ^Response response))
                                     (= "POST" (.method (.request ^Response response))))
                            (swap! responses conj response)))))
    responses))

(defn- request-command [^Request request]
  (let [encoded (get (codec/form-decode (.postData request)) transport/command-parameter)]
    (protocol/wire->command (edn/read-string encoded))))

(defn- capture-race! [^Page page base]
  (let [posts (atom [])
        failures (atom [])
        responses (capture-claim! page base)
        claim? (fn [^Request request]
                 (and (= (str base "/operations/request/claim") (.url request))
                      (= "POST" (.method request))))]
    (.onRequest page (reify Consumer
                       (accept [_ request]
                         (when (claim? request)
                           (swap! posts conj request)))))
    (.onRequestFailed page (reify Consumer
                             (accept [_ request]
                               (when (claim? request)
                                 (swap! failures conj (.failure ^Request request))))))
    {:posts posts :responses responses :failures failures}))

(defn- command-identity [command]
  (select-keys command [:command-id :execution-id :operation :arguments]))

(defn- check-race-posts! [captures results]
  (let [facts (into {} (map (fn [helper {:keys [posts responses]}]
                              [helper {:posts (mapv (comp command-identity request-command) @posts)
                                       :responses (count @responses)}])
                            ["helper-1" "helper-2"] captures))]
    (is (matrix-observation/race-posts-match? (mapv (comp command-identity :command) results) facts))
    facts))

(defn- finish-claim! [^Page page responses expected-action expected-resolution]
    (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @responses)))))
    (let [^Response response (first @responses)
          command (request-command (.request response))
          marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
          settled (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
      (is (= 200 (.status response)))
      (is (= (select-keys expected-action [:operation :arguments :observed-basis])
             (select-keys command [:operation :arguments :observed-basis])))
      (is (= (:command-id command) (:command-id settled)))
      (is (= (:execution-id command) (:execution-id settled)))
      (is (= expected-resolution (:resolution settled)))
      (chromium/wait-for-js! page "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'helper-1' && !document.getElementById('claim-request')")
      (chromium/wait-for-js! page "() => window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0")
      (is (= 1 (count @responses)))
      {:command command :settlement settled :http-status (.status response)}))

(defn- click-claim! [^Page page base expected-action]
  (let [responses (capture-claim! page base)]
    (.click (.locator page "#claim-request"))
    (finish-claim! page responses expected-action :confirmed)))

(def ^:dynamic *pending-reload-observation* nil)
(def ^:dynamic *require-initial-claim-read* false)

;; The held-command experiment starts with an acquired, usable Claim surface.
;; Observe the actual initial automatic read from before document navigation:
;; runtime attachment alone does not imply the HTMX request lock is free or
;; that the newly swapped button has been processed. Do not synthesize a click,
;; suppress an invalidation, retry a dropped POST, or alter the shared lock.
(def ^:private initial-claim-read-script
  "(() => {
     const reads = new Map();
     const owner = () => document.querySelector('[data-gesso-live-fragment=\"request-list-l1\"]');
     const target = () => document.getElementById('request-list-l1');
     document.addEventListener('htmx:beforeRequest', e => {
       const d = e.detail;
       if (owner() && d.elt === owner() && d.target === target() && d.xhr)
         reads.set(d.xhr, {completed:false, settled:false});
     });
     document.addEventListener('htmx:afterRequest', e => {
       const r = reads.get(e.detail.xhr);
       if (r) r.completed = e.detail.successful === true;
     });
     document.addEventListener('htmx:afterSettle', e => {
       const r = reads.get(e.detail.xhr);
       if (r && target() && e.target === target()) r.settled = true;
     });
     window.claimInitialReadReady = () => {
       const root = owner(), t = target(), button = document.getElementById('claim-request');
       return !!(root && t && button && root.contains(t) && t.contains(button) &&
         reads.size > 0 && [...reads.values()].every(r => r.completed && r.settled) &&
         !root.classList.contains('htmx-request') && !t.classList.contains('htmx-settling') &&
         !button.disabled);
     };
   })();")

(defn- await-initial-claim-read! [page]
  (chromium/wait-for-js! page "() => window.claimInitialReadReady?.() === true"))

(defn- pending-snapshot [page]
  (let [state (chromium/evaluate page "() => { const t = document.getElementById('request-list-l1'); return JSON.stringify({target:t?.id,status:t?.querySelector('[data-field=status]')?.textContent,helper:t?.querySelector('[data-field=helper]')?.textContent,active:window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length,controls:document.querySelectorAll('#claim-request').length}); }")]
    (json/read-str state :key-fn keyword)))

;; This is an observation-only trace of the held boundary.  A successful
;; matrix says nothing about whether the provisional state was ever visible.
;; No request parameters, storage contents or authority decisions are read.
(def ^:private pending-trace-script
  "() => {
     const trace = [];
     const snapshot = (phase, event) => {
       const t = document.getElementById('request-list-l1');
       let d;
       try { d = window.gessoLive?.diagnostics(); }
       catch (error) { return {phase, unavailable:String(error)}; }
       return {phase, status:t?.querySelector('[data-field=status]')?.textContent,
               helper:t?.querySelector('[data-field=helper]')?.textContent,
               provisional:t?.getAttribute('data-gesso-optimistic-provisional'),
               active:d?.optimistic?.['active-optimistic-executions']?.length,
               bridge:d?.['optimistic-htmx']?.['active-executions']?.length,
               element:event?.detail?.elt?.id ?? event?.target?.id ?? null,
               prevented:event?.defaultPrevented ?? null};
     };
     const record = (phase, event) => {
       if (trace.length < 64) trace.push(snapshot(phase, event));
     };
     for (const event of ['click','htmx:configRequest','htmx:beforeRequest','htmx:beforeSend',
                          'htmx:afterRequest','htmx:beforeSwap','htmx:afterSwap',
                          'htmx:beforeCleanupElement','htmx:sendError','htmx:responseError',
                          'htmx:timeout','gesso:live-invalidated']) {
       document.addEventListener(event, e => record(event,e));
     }
     const root = document.querySelector('[data-gesso-live-fragment]');
     const observer = new MutationObserver(() => record('fragment-mutation'));
     if (root) observer.observe(root, {subtree:true, childList:true, characterData:true,
                                       attributes:true, attributeFilter:['data-gesso-optimistic-provisional']});
     window.claimPendingTrace = () => ({events:trace.slice(), current:snapshot('sample'),
                                        capped:trace.length === 64});
     record('before-click');
   }")

(defn- pending-failure [phase {:keys [posts responses failures]} browser-cut cause]
  ;; Take the physical network cut before sampling the page, which can pump
  ;; additional Playwright events. Never mistake absence for no submission.
  (let [network {:posts (count @posts) :responses (count @responses)
                 :request-failures @failures}
        browser (try (browser-cut)
                     (catch Exception e {:unavailable (.getName (class e))
                                         :message (.getMessage e)}))]
    (ex-info "Claim pending boundary failed before release."
             {:phase phase :network network :browser browser
              :original-failure (ex-data cause)}
             cause)))

(def ^:private reload-stream-script
  "(() => {
     window.claimReloadArmed = false;
     document.addEventListener('htmx:sseError', e => {
       const root = document.querySelector('[data-gesso-live-fragment=\"request-list-l1\"]');
       const d = e.detail, source = d?.source;
       if (window.claimReloadArmed && root && e.target === root && source &&
           d.error?.type === 'error' && d.error.target === source &&
           source.url === new URL(root.getAttribute('sse-connect'), document.baseURI).href)
         console.info('GESSO-CLAIM-RELOAD-STREAM ' + source.url);
     });
   })();")

(defn pending-reload-diagnostics-match?
  "Accept only a clean reload or the old document's paired stream shutdown.
   Neither an arbitrary HTMX Event nor a failed new-document stream is enough."
  [base errors console failures]
  (let [url (str base "/streams/request-list?scope=l1")
        marker (str "GESSO-CLAIM-RELOAD-STREAM " url)
        old-abort {:old? true :method "GET" :url url :resource-type "eventsource"
                   :failure "net::ERR_ABORTED"}
        marker? #(and (= "info" (:type %)) (= marker (:text %))
                      (= (str base "/claim-observer") (:page-url %)))
        event? #(and (= "error" (:type %)) (= "Event" (:text %))
                     (= (str base "/claim-observer") (:page-url %))
                     (string? (:location %))
                     (str/starts-with? (:location %) (str base "/claim-assets/htmx.js:")))
        markers (filter marker? console)]
    (or (and (empty? errors) (empty? markers)
             (or (empty? failures) (= [old-abort] failures)))
        (and (= [old-abort] failures)
             (= 1 (count errors)) (= :console-error (:kind (first errors)))
             (event? (first errors))
             (= 1 (count markers))
             (let [relevant (filter #(or (event? %) (marker? %)) console)]
               (and (= 2 (count relevant)) (event? (first relevant))
                    (marker? (second relevant))))))))

(defn- prepare-reload-stream! [state context ^Page page]
  (swap! state assoc :context context :page page)
  (.addInitScript page reload-stream-script)
  (.onRequest page (reify Consumer
                     (accept [_ request]
                       (when (and (not (:armed? @state))
                                  (= "eventsource" (.resourceType ^Request request)))
                         (swap! state update :old-requests conj request)))))
  (.onRequestFailed page
    (reify Consumer
      (accept [_ request]
        (swap! state update :failures conj
               {:old? (boolean (and (:armed? @state)
                                     (some #(identical? request %) (:old-requests @state))))
                :method (.method ^Request request) :url (.url ^Request request)
                :resource-type (.resourceType ^Request request) :failure (.failure ^Request request)})))))

(defn- arm-reload-stream! [state]
  (let [{:keys [context page failures]} @state]
    (chromium/assert-clean! context)
    (when (seq failures)
      (throw (ex-info "Unexpected request failure before Claim reload." {:failures failures})))
    (chromium/evaluate page "() => { window.claimReloadArmed = true; }")
    (swap! state assoc :armed? true)))

(defn- check-pending-reload-clean! [base state context]
  (let [errors (chromium/browser-errors context)
        console (:console (chromium/diagnostics context))
        failures (:failures @state)]
    (when-not (and (:armed? @state)
                   (pending-reload-diagnostics-match? base errors console failures))
      (throw (ex-info "Unexpected diagnostics in settled Claim reload."
                      {:errors errors :console console :request-failures failures})))
    (when (or (seq errors) (seq failures))
      (prn {:claim-reload-stream-shutdown {:errors errors :request-failures failures}}))
    true))

(defn committed-reload-diagnostics-match?
  "Require the exact abandoned old-document POST. Any other failure must
   satisfy the existing paired old-stream shutdown contract."
  [base errors console failures]
  (let [post {:old? true :method "POST" :url (str base "/operations/request/claim")
              :resource-type "xhr" :failure "net::ERR_ABORTED"}]
    (and (= 1 (count (filter #{post} failures)))
         (pending-reload-diagnostics-match? base errors console
                                           (vec (remove #{post} failures))))))

(defn- check-committed-reload-clean! [base state context]
  (let [errors (chromium/browser-errors context)
        console (:console (chromium/diagnostics context))
        failures (:failures @state)]
    (when-not (and (:armed? @state)
                   (committed-reload-diagnostics-match? base errors console failures))
      (throw (ex-info "Unexpected diagnostics in committed Claim response-loss reload."
                      {:errors errors :console console :request-failures failures})))
    (prn {:claim-committed-reload-shutdown {:errors errors :request-failures failures}})
    true))

(defn- with-held-claim-read!
  "Hold one genuine pre-command HTTP response at the browser boundary. The
   ordinary Claim click must enter the bridge before this GET is delivered."
  [^Page page base act!]
  (let [url (str base "/fragments/request-list?scope=l1")
        held (atom nil)
        handler (reify Consumer
                  (accept [_ route]
                    (if @held
                      (.resume ^Route route)
                      (reset! held {:route route :response (.fetch ^Route route)}))))]
    (chromium/evaluate page "() => {
      const root = document.querySelector('[data-gesso-live-fragment]');
      const o = window.claimOverlap = {xhr:null, loads:0, refused:false, swaps:0, terminal:0};
      document.addEventListener('htmx:beforeRequest', e => {
        if (!o.xhr && e.detail?.elt === root) o.xhr = e.detail.xhr;
      });
      window.addEventListener('htmx:beforeOnLoad', e => {
        if (e.detail?.xhr === o.xhr) { o.loads++; o.refused = e.defaultPrevented; }
      });
      window.addEventListener('htmx:afterSwap', e => { if (e.detail?.xhr === o.xhr) o.swaps++; });
      window.addEventListener('htmx:afterRequest', e => { if (e.detail?.xhr === o.xhr) o.terminal++; });
    }")
    (.route page url handler)
    (try
      ;; An advisory lifecycle wakeup goes through the actual Live adapter.
      (chromium/evaluate page "() => window.dispatchEvent(new Event('online'))")
      (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (some? @held))))
      (let [^APIResponse response (:response @held)]
        (is (= 200 (.status response)))
        (is (str/includes? (.text response) ">open</span>"))
        (is (true? (chromium/evaluate page "() => !!window.claimOverlap.xhr && window.claimOverlap.terminal === 0")))
        (act! (fn []
                (.fulfill ^Route (:route @held) (doto (Route$FulfillOptions.) (.setResponse response)))
                (chromium/wait-for-js! page "() => window.claimOverlap.terminal === 1")
                (let [facts (json/read-str
                             (chromium/evaluate page "() => { const o = window.claimOverlap; return JSON.stringify({loads:o.loads,refused:o.refused,swaps:o.swaps,terminal:o.terminal}); }")
                             :key-fn keyword)]
                  (is (= {:loads 1 :refused true :swaps 0 :terminal 1} facts))
                  (prn {:claim-get-post-overlap facts})))))
      (finally
        (.unroute page url handler)
        (when-let [^APIResponse response (:response @held)] (.dispose response))))))

(defn- pending-claim! [^Page page base expected-action check-held! release! before-reload! deliver-read!]
  (let [{:keys [posts responses] :as capture} (capture-race! page base)
        observed *pending-reload-observation*
        requests posts assets (atom [])
        phase (volatile! :trace-install)
        before (when observed (pending-snapshot page))
        held (atom nil)
        _ (when observed
            (chromium/evaluate page "() => { window.claimPendingRoot = document.querySelector('[data-gesso-live-fragment]'); }")
            (.onResponse page (reify Consumer
                                (accept [_ response]
                                  (when (= (str base "/claim-assets/runtime.js") (.url ^Response response))
                                    (swap! assets conj response))))))
        pending-js "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'pending' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'unassigned' && window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 1"]
    (try
      (chromium/evaluate page pending-trace-script)
      (vreset! phase :click)
      (.click (.locator page "#claim-request"))
      (vreset! phase :provisional-visible)
      (chromium/wait-for-js! page pending-js)
      (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @posts)))))
      (is (= 1 (count @posts)))
      (is (empty? @responses))
      (vreset! phase :overlapping-read-delivery)
      (deliver-read!)
      (is (true? (chromium/evaluate page pending-js)))
      ;; The server independently observes the unchanged physical state
      ;; while the actual browser execution is visibly provisional.
      (vreset! phase :server-held)
      (let [server (check-held!)]
        (is (true? (chromium/evaluate page pending-js)))
        (is (empty? @responses))
        (when observed
          (reset! held {:snapshot (pending-snapshot page) :posts (count @requests)
                        :responses (count @responses) :server server
                        :stable-shell? (chromium/evaluate page "() => !!window.claimPendingRoot && window.claimPendingRoot === document.querySelector('[data-gesso-live-fragment]')")})))
      (catch Exception cause
        (throw (pending-failure @phase capture
                                #(chromium/evaluate page "() => window.claimPendingTrace()")
                                cause)))
      (finally (release!)))
    (let [result (finish-claim! page responses expected-action :confirmed)]
      (when observed
        (let [settled (pending-snapshot page)
              stable? (chromium/evaluate page "() => !!window.claimPendingRoot && window.claimPendingRoot === document.querySelector('[data-gesso-live-fragment]')")
              _ (before-reload!)
              navigation (.reload page)]
          (chromium/wait-for-js! page "() => !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0")
          (let [facts {:before before :held @held :settled settled :stable-shell? stable?
                       :reload {:status (.status ^Response navigation)
                                :snapshot (pending-snapshot page)
                                :posts (count @requests) :responses (count @responses)
                                :fresh-document? (chromium/evaluate page "() => typeof window.claimPendingRoot === 'undefined'")
                                :asset-statuses (mapv #(.status ^Response %) @assets)
                                :asset-matches? (and (= 1 (count @assets))
                                                     (Arrays/equals ^bytes (:bytes @observed) ^bytes (.body ^Response (first @assets))))}
                       :command (select-keys (:command result) [:command-id :execution-id :operation :arguments])
                       :http-status (:http-status result)}]
            (swap! observed assoc :facts facts)
            (swap! recovery/*command-control-facts* assoc :http-statuses [(:http-status result)]))))
      result)))

(def ^:dynamic *matrix-observations* nil)
(def ^:dynamic *reader-observation* nil)

(defn- diagnostic-cut [f]
  (try (f)
       (catch Exception e {:unavailable (.getName (class e)) :message (.getMessage e)})))

(defn- retain-race-failure! [phase captures server-observation]
  ;; Take the network cut before any further Playwright calls pump events.
  ;; Counts are observations, not proof that an unobserved request never ran.
  (when *matrix-observations*
    (let [network (into {} (for [[helper {:keys [posts responses failures]}] captures]
                            [helper {:posts (count @posts) :responses (count @responses)
                                     :request-failures @failures}]))]
      (swap! *matrix-observations* assoc :race-failure
             {:phase phase :network network
              :server-invocations (diagnostic-cut server-observation)}))))

(defn- stage! [id f]
  (if-not *matrix-observations*
    (f)
    (let [before @t/*report-counters*]
      (try
        (let [result (f)
              after @t/*report-counters*]
          (when-not (= (select-keys before [:fail :error])
                       (select-keys after [:fail :error]))
            (throw (ex-info "Matrix observation assertions failed." {:observation id})))
          (swap! *matrix-observations* update :completed conj id)
          result)
        (catch Throwable cause
          (swap! *matrix-observations* update :first-missing-observation #(or % id))
          (throw (ex-info "Claim browser matrix observation failed."
                          {:first-missing-observation (:first-missing-observation @*matrix-observations*)}
                          cause)))))))

(defn- page-phase! [principal phase f]
  (if-not *matrix-observations*
    (f)
    (let [before (select-keys @t/*report-counters* [:fail :error])
          record! (fn [kind]
                    (swap! *matrix-observations* update :page-failure
                           #(or % {:principal principal :phase phase :kind kind})))]
      (try
        (let [result (f)]
          (when-not (= before (select-keys @t/*report-counters* [:fail :error]))
            (record! :assertion)
            (throw (ex-info "Claim page phase assertions failed." {:phase phase})))
          result)
        (catch Throwable cause
          (record! :exception)
          (throw cause))))))

(defn- observe-page! [harness base bytes expected-action principal eligible? & [act! check-clean! prepare!]]
  (let [context (chromium/new-context! harness)
        responses (atom [])]
    (try
      ;; The installed fixture's trusted resolver uses these headers. The
      ;; separate contexts are not evidence of production authentication.
      (.setExtraHTTPHeaders ^BrowserContext (:context context)
                            {"fixture-principal" principal "fixture-gate" "yes"})
      (let [page (chromium/new-page! context)]
        (when prepare! (prepare! context page))
        (when (and eligible? *require-initial-claim-read*)
          (.addInitScript ^Page page initial-claim-read-script))
        (.onResponse ^Page page
                     (reify Consumer
                       (accept [_ response]
                         (when (= (str base "/claim-assets/runtime.js") (.url ^Response response))
                           (swap! responses conj response)))))
        (stage! [:page-ready principal]
          (fn []
            (let [response (page-phase! principal :navigation
                                        #(.navigate ^Page page (str base "/claim-observer")))]
              (page-phase! principal :document-response
                           #(is (= 200 (.status ^Response response)))))
            (page-phase! principal :runtime-initialization
                         #(chromium/wait-for-js! page "() => !!window.htmx && !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true"))
            (page-phase! principal :runtime-asset
              (fn []
                (is (= 1 (count @responses)))
                (when-let [^Response response (first @responses)]
                  (is (= 200 (.status response)))
                  (is (Arrays/equals ^bytes bytes ^bytes (.body response))))))
            (when (and eligible? *require-initial-claim-read*)
              (page-phase! principal :initial-read-settled #(await-initial-claim-read! page)))
            (page-phase! principal :application-state
              (fn []
                (chromium/wait-for-js! page "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'open'")
                (is (= "unassigned" (chromium/evaluate page "() => document.querySelector('#request-list-l1 [data-field=helper]').textContent")))
                (is (= (if eligible? 1 0) (.count (.locator ^Page page "#claim-request"))))
                (if eligible?
                  (let [button (.locator ^Page page "#claim-request")]
                    (is (.isVisible button))
                    (is (.isEnabled button))
                    (is (= "/operations/request/claim" (.getAttribute button "hx-post")))
                    (is (= expected-action (edn/read-string (.getAttribute button "data-gesso-live-optimistic")))))
                  (do
                    (is (zero? (.count (.locator ^Page page "[data-gesso-live-optimistic]"))))
                    (is (not (.contains (.content ^Page page) "boot-csrf")))))))
            true))
        (let [result (when act! (act! page))]
          (is (true? ((or check-clean! chromium/assert-clean!) context)))
          result))
      (catch Exception cause
        ;; The nested helper contexts are still owned here. Capture their
        ;; runtime/network errors even though the success-only clean check
        ;; was never reached. Do not overwrite the first race failure.
        (when (and *matrix-observations* (:race-failure @*matrix-observations*) eligible?)
          (swap! *matrix-observations* assoc-in [:race-failure :helper-contexts principal]
                 (diagnostic-cut #(select-keys (chromium/diagnostics context)
                                               [:console :web-errors :request-failures :page-crashes]))))
        (throw cause))
      (finally (chromium/close-context! context)))))

(defn observe! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true)
      (observe-page! harness base bytes expected-action "reader" false)
      (finally (chromium/stop! harness)))))

(defn submit! [base artifact-path expected-action]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true #(click-claim! % base expected-action))
      (finally (chromium/stop! harness)))))

(defn pending! [base artifact-path expected-action check-held! release!]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})
        reload (when *pending-reload-observation* (atom {:old-requests [] :failures []}))]
    (try
      (binding [*require-initial-claim-read* true]
        (observe-page! harness base bytes expected-action "helper-1" true
                       (fn [page]
                         (with-held-claim-read! page base
                           (fn [deliver-read!]
                             (pending-claim! page base expected-action check-held! release!
                                             (fn [] (arm-reload-stream! reload)) deliver-read!))))
                       (when reload (partial check-pending-reload-clean! base reload))
                       (when reload (partial prepare-reload-stream! reload))))
      (finally (release!) (chromium/stop! harness)))))

(defn- request-command [^Request request]
  (protocol/wire->command (edn/read-string (get (codec/form-decode (.postData request)) transport/command-parameter))))

(defn- missing-failure-origin [{:keys [injected-post reload-cut]} request]
  (cond
    (identical? injected-post request) :injected-post
    (some #(identical? request %) reload-cut) :reload-cut
    :else :unexpected))

(defn- prepare-missing-reload! [state _context ^Page page]
  (.addInitScript page reload-stream-script)
  (.onRequest page (reify Consumer
                     (accept [_ request] (swap! state update :active conj request))))
  (let [remove-request (fn [requests request]
                         (filterv #(not (identical? request %)) requests))]
    (.onRequestFinished page
      (reify Consumer
        (accept [_ request] (swap! state update :active remove-request request))))
    (.onRequestFailed page
      (reify Consumer
        (accept [_ request]
          (swap! state (fn [s]
                         (-> s
                             (update :active remove-request request)
                             (update :failures conj
                                     {:origin (missing-failure-origin s request)
                                      :method (.method ^Request request) :url (.url ^Request request)
                                      :resource-type (.resourceType ^Request request)
                                      :failure (.failure ^Request request)})))))))))

(defn- arm-missing-reload! [state page]
  (chromium/evaluate page "() => { window.claimReloadArmed = true; }")
  ;; No subsequent browser call before reload: retain only still-active
  ;; request identities from the original document at this exact cut.
  (swap! state #(assoc % :reload-cut (:active %))))

(defn missing-reload-diagnostics-match?
  "Require the injected POST and permit only exact old-document cancellations.
   The new document, unrelated failures and unpaired stream errors fail."
  [base errors console failures]
  (let [url (str base "/operations/request/claim")
        page (str base "/claim-observer")
        post {:origin :injected-post :url url :method "POST" :resource-type "xhr"
              :failure "net::ERR_ABORTED"}
        fragment {:origin :reload-cut :url (str base "/fragments/request-list?scope=l1")
                  :method "GET" :resource-type "xhr" :failure "net::ERR_ABORTED"}
        stream {:origin :reload-cut :url (str base "/streams/request-list?scope=l1")
                :method "GET" :resource-type "eventsource" :failure "net::ERR_ABORTED"}
        kind (fn [{:keys [kind type text location page-url]}]
               (when (and (= :console-error kind) (= "error" type) (= page page-url)
                          (string? text) (string? location))
                 (cond
                   (and (str/starts-with? location (str base "/claim-assets/htmx.js:"))
                        (contains? #{"htmx:afterRequest" "htmx:sendError" "htmx:sendAbort"} text))
                   (if (= "htmx:afterRequest" text) :after-request :send-failure)
                   (str/starts-with? location (str url ":"))
                   (case text
                     "Failed to load resource: net::ERR_ABORTED" :aborted-resource
                     "Failed to load resource: the server responded with a status of 403 (Forbidden)" :refused-resource
                     nil))))
        injected-errors (filter kind errors)
        shutdown-errors (remove kind errors)]
    (and (= 1 (count (filter #{post} failures)))
         (every? #{post fragment stream} failures)
         (every? #(<= % 1) (vals (frequencies failures)))
         (every? #(<= % 1) (vals (frequencies (map kind injected-errors))))
         (pending-reload-diagnostics-match?
          base shutdown-errors console
          (mapv #(-> % (dissoc :origin) (assoc :old? true)) (filter #{stream} failures))))))

(defn- check-missing-reload-diagnostics! [base state context]
  (let [errors (chromium/browser-errors context)
        {:keys [console request-failures]} (chromium/diagnostics context)
        failures (:failures @state)]
    (when-not (and (contains? @state :reload-cut)
                   (= request-failures (mapv #(dissoc % :origin) failures))
                   (missing-reload-diagnostics-match? base errors console failures))
      (throw (ex-info "Unexpected diagnostics in pre-delivery-loss recovery."
                      {:errors errors :console console :request-failures request-failures
                       :classified-failures failures})))
    (prn {:claim-missing-reload-shutdown {:errors errors :request-failures failures}})
    true))

(defn- reload-asset-matches? [expected statuses bodies]
  (and (= [200] statuses) (= 1 (count bodies))
       (Arrays/equals ^bytes expected ^bytes (first bodies))))

(defn unresolved-reload!
  "Independent committed-response-loss and pre-delivery-loss histories."
  [missing? base artifact-path expected-action check-cut! release! recover-mode! & [restart!]]
  (when (and missing? restart!)
    (throw (ex-info "Generation change requires a committed response-loss case." {})))
  (when (and generation/*successor-artifact* (not restart!))
    (throw (ex-info "Paired artifacts require a generation transition." {})))
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        successor-bytes (if generation/*successor-artifact*
                          (Files/readAllBytes (.toPath (io/file generation/*successor-artifact*)))
                          bytes)
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})
        storage-js "() => sessionStorage.getItem('gesso.example.claim.unresolved.v1')"
        notice-js "() => document.getElementById('claim-recovery-status')?.hidden === false"
        status (if missing? "open" "claimed")
        reload-state (when-not missing? (atom {:old-requests [] :failures []}))
        missing-state (when missing? (atom {:active [] :failures []}))]
    (try
      (binding [*require-initial-claim-read* true]
        (observe-page! harness base bytes expected-action "helper-1" true
          (fn [^Page page]
            (let [{:keys [posts responses] :as capture} (capture-race! page base)
                  assets (atom [])
                  intercepted (atom nil) url (str base "/operations/request/claim")
                  stored #(some-> (chromium/evaluate page storage-js) edn/read-string protocol/wire->command)
                  snapshot #(assoc (pending-snapshot page) :checkpoint (some-> (stored) protocol/command->wire)
                                   :notice? (chromium/evaluate page notice-js) :posts (count @posts) :responses (count @responses))]
              (when missing?
                (.route page url (reify Consumer (accept [_ route] (reset! intercepted route)))))
              (.onResponse page (reify Consumer
                                  (accept [_ response]
                                    (when (= (str base "/claim-assets/runtime.js") (.url ^Response response))
                                      (swap! assets conj response)))))
              (is (nil? (stored)))
              (is (false? (chromium/evaluate page notice-js)))
              (chromium/evaluate page "() => { window.claimOriginalDocument = document; }")
              (let [phase (volatile! :unresolved-trace-install)]
                (try
                  (chromium/evaluate page pending-trace-script)
                  (vreset! phase :unresolved-click)
                  (.click (.locator page "#claim-request"))
                  (vreset! phase :unresolved-post)
                  (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (boolean (and (seq @posts) (or (not missing?) @intercepted))))))
                  (vreset! phase :unresolved-provisional)
                  (chromium/wait-for-js! page "() => document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'pending'")
                  (catch Exception cause
                    (let [intercepted? (some? @intercepted)]
                      (throw (pending-failure @phase capture
                                              #(assoc (chromium/evaluate page "() => window.claimPendingTrace()")
                                                      :route-intercepted? intercepted?)
                                              cause))))))
              (let [command (request-command (first @posts))
                    server-before (check-cut! command)
                    held (snapshot)]
                (is (= (select-keys expected-action [:operation :arguments :observed-basis])
                       (select-keys command [:operation :arguments :observed-basis])))
                (is (= command (stored)))
                (is (= "pending" (:status held)))
                (is (= 1 (:active held) (:posts held)))
                (is (= 0 (:responses held)))
                (is (:notice? held))
                (when missing?
                  (is (= command (request-command (.request ^Route @intercepted))))
                  (swap! missing-state assoc :injected-post (.request ^Route @intercepted))
                  (.abort ^Route @intercepted "aborted")
                  (.unroute page url))
                (when reload-state
                  ;; Only the original, still-held command request belongs to
                  ;; this deliberate abandonment, never a recovery POST.
                  (swap! reload-state update :old-requests conj (first @posts))
                  (arm-reload-stream! reload-state))
                ;; Leave the old document while the response is held, preserving
                ;; this tab's same-origin session storage without injecting a checkpoint.
                ;; Only then release the server barrier and replace the physical owner.
                (when restart!
                  (.navigate page "about:blank")
                  (is (= "about:blank" (.url page)))
                  (is (zero? (count @responses)))
                  (release!)
                  (restart!))
                (when missing? (arm-missing-reload! missing-state page))
                (let [navigation (if restart! (.navigate page (str base "/claim-observer")) (.reload page))
                      _ (chromium/wait-for-js! page (str "() => !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === '" status "'"))
                      reload (assoc (snapshot) :http-status (.status ^Response navigation)
                                    :fresh-document? (chromium/evaluate page "() => typeof window.claimOriginalDocument === 'undefined'")
                                    :asset-statuses (mapv #(.status ^Response %) @assets)
                                    :asset-matches? (reload-asset-matches?
                                                      successor-bytes
                                                      (mapv #(.status ^Response %) @assets)
                                                      (mapv #(.body ^Response %) @assets)))]
                  (is (= 200 (:http-status reload)))
                  (is (:fresh-document? reload))
                  (is (= status (:status reload)))
                  (is (= 0 (:active reload) (:responses reload)))
                  (is (= 1 (:posts reload)))
                  (is (= command (stored)))
                  (is (.isVisible (.locator page "#claim-recovery-status")))
                  (is (:asset-matches? reload))
                  (when restart!
                    (is (= (str base "/claim-observer") (.url page)))
                    (is (= [200] (:asset-statuses reload)))
                    (is (= "helper-1" (:helper reload)))
                    (is (zero? (:controls reload))))
                  (release!)
                  (recover-mode!)
                  (let [button (.locator page "#claim-recover")]
                    (when missing? (recovery-fetch/install! page))
                    (is (.isVisible button))
                    (.click button)
                    (.waitForCondition page (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @responses)))))
                    (chromium/wait-for-js! page "() => document.getElementById('claim-recover')?.disabled === false")
                    (when-not missing?
                      (chromium/wait-for-js! page "() => sessionStorage.getItem('gesso.example.claim.unresolved.v1') === null && document.getElementById('claim-recovery-status')?.hidden === true"))
                    (let [^Response response (first @responses)
                          attempt (request-command (.request response))
                          settled (when-not missing?
                                    (let [marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))]
                                      (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))))
                          final (snapshot)
                          recovery-response {:status (.status response) :recovery-only (get (.headers (.request response)) "x-gesso-recovery-only")
                                             :body (when missing?
                                                     (recovery-fetch/body! page (.url response) (.postData (.request response))
                                                                           (.status response) (get (.headers response) "cache-control")))
                                             :cache-control (when missing? (get (.headers response) "cache-control"))}]
                      (is (= (if missing? 403 200) (:status recovery-response)))
                      (is (= attempt (request-command (second @posts))))
                      (is (= "true" (:recovery-only recovery-response)))
                      (is (= "no-store" (get (.headers response) "cache-control")))
                      (when-not missing?
                        (is (= "none" (get (.headers response) "hx-reswap")))
                        (is (= (:command-id attempt) (:command-id settled)))
                        (is (= (:execution-id attempt) (:execution-id settled))))
                      (is (= (dissoc command :execution-id) (dissoc attempt :execution-id)))
                      (is (not= (:execution-id command) (:execution-id attempt)))
                      (is (= 2 (:posts final)))
                      (is (= 1 (:responses final)))
                      (is (= (when missing? command) (stored)))
                      (is (= missing? (:notice? final)))
                      (when restart!
                        (is (= :already-incorporated (:resolution settled)))
                        (is (= "claimed" (:status final)))
                        (is (= "helper-1" (:helper final)))
                        (is (= 0 (:active final) (:controls final))))
                      (when missing?
                        (is (= "Command request not admitted." (:body recovery-response)))
                        (is (= "no-store" (:cache-control recovery-response))))
                      {:command command :recovery-command attempt :settlement settled
                       :held held :reload reload :final final :recovery-response recovery-response
                       :server-before server-before}))))))
          (if missing?
            (partial check-missing-reload-diagnostics! base missing-state)
            (partial check-committed-reload-clean! base reload-state))
          (if missing? (partial prepare-missing-reload! missing-state)
              (partial prepare-reload-stream! reload-state))))
      (finally (release!) (chromium/stop! harness)))))

(defn compete! [base artifact-path expected-action & [_host-observer]]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true
        (fn [^Page a]
          (observe-page! harness base bytes expected-action "helper-2" true
            (fn [^Page b]
              (let [ra (capture-race! a base) rb (capture-race! b base)]
                ;; Both pages are live before either command. The server
                ;; barrier holds the stale preparation until the winner commits.
                (.click (.locator b "#claim-request"))
                (.click (.locator a "#claim-request"))
                (let [results [(finish-claim! a (:responses ra) expected-action :confirmed)
                               (finish-claim! b (:responses rb) expected-action :rejected)]]
                  (check-race-posts! [ra rb] results)
                  results))))))
      (finally (chromium/stop! harness)))))

(defn refused-reload!
  "Lose the guarded loser's actual response, then recover it in the same tab."
  [base artifact-path expected-action {:keys [check-refusal-held! release-refusal! observe-refusal-recovery!]}]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]})
        storage-js "() => sessionStorage.getItem('gesso.example.claim.unresolved.v1')"
        notice-js "() => document.getElementById('claim-recovery-status')?.hidden === false"
        canonical-js "() => !!window.gessoLive && window.gessoLive.diagnostics()['optimistic-htmx']?.['attached?'] === true && document.querySelector('#request-list-l1 [data-field=status]')?.textContent === 'claimed' && document.querySelector('#request-list-l1 [data-field=helper]')?.textContent === 'helper-1' && !document.getElementById('claim-request') && window.gessoLive.diagnostics().optimistic['active-optimistic-executions'].length === 0"]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true
        (fn [^Page a]
          (observe-page! harness base bytes expected-action "helper-2" true
            (fn [^Page b]
              (let [ra (capture-race! a base) rb (capture-race! b base)
                    stored #(some-> (chromium/evaluate b storage-js) edn/read-string protocol/wire->command)]
                (is (nil? (stored)))
                (is (false? (chromium/evaluate b notice-js)))
                (chromium/evaluate b "() => { window.claimOriginalDocument = document; }")
                (.click (.locator b "#claim-request"))
                (.waitForCondition b (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @(:posts rb))))))
                (let [original (request-command (first @(:posts rb)))]
                  (is (= original (stored)))
                  (is (= (select-keys expected-action [:operation :arguments :observed-basis])
                         (select-keys original [:operation :arguments :observed-basis])))
                  (.click (.locator a "#claim-request"))
                  (let [winner (finish-claim! a (:responses ra) expected-action :confirmed)]
                    (check-refusal-held! original)
                    (is (empty? @(:responses rb)))
                    (is (= original (stored)))
                    (is (true? (chromium/evaluate b notice-js)))
                    (let [navigation (.reload b)]
                      (is (= 200 (.status ^Response navigation))))
                    (chromium/wait-for-js! b canonical-js)
                    (is (chromium/evaluate b "() => typeof window.claimOriginalDocument === 'undefined'"))
                    (is (= original (stored)))
                    (is (true? (chromium/evaluate b notice-js)))
                    (is (= 1 (count @(:posts rb))))
                    (is (empty? @(:responses rb)))
                    (release-refusal!)
                    [winner
                     (observe-refusal-recovery!
                      (fn []
                        (let [button (.locator b "#claim-recover")]
                          (is (.isVisible button))
                          (.click button)
                          (.waitForCondition b (reify BooleanSupplier (getAsBoolean [_] (boolean (seq @(:responses rb))))))
                          (chromium/wait-for-js! b "() => sessionStorage.getItem('gesso.example.claim.unresolved.v1') === null && document.getElementById('claim-recovery-status')?.hidden === true")
                          (chromium/wait-for-js! b canonical-js)
                          (let [^Response response (first @(:responses rb))
                                attempt (request-command (.request response))
                                marker (xml/parse (ByteArrayInputStream. (.getBytes (.text response) StandardCharsets/UTF_8)))
                                settled (protocol/wire->settlement (edn/read-string (get-in marker [:attrs :data-gesso-live-optimistic-settlement])))]
                            (is (= 200 (.status response)))
                            (is (= "true" (get (.headers (.request response)) "x-gesso-recovery-only")))
                            (is (= "no-store" (get (.headers response) "cache-control")))
                            (is (= "none" (get (.headers response) "hx-reswap")))
                            (is (= (dissoc original :execution-id) (dissoc attempt :execution-id)))
                            (is (not= (:execution-id original) (:execution-id attempt)))
                            (is (= (:command-id attempt) (:command-id settled)))
                            (is (= (:execution-id attempt) (:execution-id settled)))
                            (is (= :rejected (:resolution settled)))
                            (is (= :request/not-claimable (:outcome settled)))
                            (is (= {:status :claimed :helper "helper-1"} (get-in settled [:authoritative :projection])))
                            (is (= 2 (count @(:posts rb))))
                            (is (= attempt (request-command (second @(:posts rb)))))
                            (is (= 1 (count @(:responses rb))))
                            (is (nil? (stored)))
                            {:command original :recovery-command attempt :settlement settled :http-status (.status response)}))))])))))))
      (finally (release-refusal!) (chromium/stop! harness)))))

(defn- local-snapshot [^Page reader]
  (json/read-str
   (chromium/evaluate reader "() => {
     const note = document.getElementById('claim-local-note');
     return JSON.stringify({selected: document.getElementById('claim-selected-request').value,
       note: note.value, focus: document.activeElement.id,
       selection: [note.selectionStart, note.selectionEnd, note.selectionDirection],
       scroll: document.getElementById('claim-local-scroll').scrollTop});
   }") :key-fn keyword))

(defn- prepare-local-state! [^Page reader second?]
  ;; User-local interaction setup, not a continuity implementation. Do not
  ;; write local state after either authoritative response is released.
  (.selectOption (.locator reader "#claim-selected-request") "r1")
  (.fill (.locator reader "#claim-local-note") (if second? "second local note" "first local note"))
  (chromium/evaluate reader (if second?
    "() => { const n = document.getElementById('claim-local-note'); n.focus({preventScroll:true}); n.setSelectionRange(2, 7, 'backward'); document.getElementById('claim-local-scroll').scrollTop = 96; }"
    "() => { const n = document.getElementById('claim-local-note'); n.focus({preventScroll:true}); n.setSelectionRange(1, 5, 'forward'); document.getElementById('claim-local-scroll').scrollTop = 48; }"))
  (local-snapshot reader))

(def ^:private reader-settled-script
  "() => {
    const f = window.claimMatrix, current = document.getElementById('request-list-l1');
    const owners = f.requestOwners.slice(f.ownerStart);
    return owners.length === 1 && !!owners[0].xhr && owners[0].owner === f.root &&
      owners[0].target === f.previous && current !== f.previous &&
      f.settlements.some(s => s.xhr === owners[0].xhr && s.target === current);
  }")

(defn- observe-reader! [^Page reader base]
  (let [requests (atom []) responses (atom [])
        fragment-url (str base "/fragments/request-list?scope=l1")]
    (.onRequest reader (reify Consumer
                         (accept [_ request]
                           (when (= fragment-url (.url ^Request request))
                             (swap! requests conj request)))))
    (.onResponse reader (reify Consumer
                          (accept [_ response]
                            (when (= fragment-url (.url ^Response response))
                              (swap! responses conj response)))))
    (chromium/evaluate reader "() => {
      const root = document.querySelector('[data-gesso-live-fragment]');
      const target = document.getElementById('request-list-l1');
      const refresh = document.querySelector('button[data-gesso-live-refresh]');
      const invalidation = root.querySelector('[data-gesso-live-invalidation=request-list-l1]');
      window.claimMatrix = {root, target, refresh, invalidation, initialHTML: target.outerHTML, notices: [], captures: [], restores: [], requestOwners: [], settlements: []};
      document.addEventListener('htmx:beforeRequest', e => {
        const f = window.claimMatrix;
        if (e.detail?.elt === f.root || e.detail?.target?.id === 'request-list-l1')
          f.requestOwners.push({owner:e.detail.elt, target:e.detail.target, xhr:e.detail.xhr});
      });
      document.addEventListener('htmx:afterSettle', e => {
        const f = window.claimMatrix;
        if (e.detail?.xhr && e.target.id === 'request-list-l1')
          f.settlements.push({xhr:e.detail.xhr, target:e.target});
      });
      for (const [event, list] of [['captured', 'captures'], ['restored', 'restores']]) {
        root.addEventListener('gesso:live-continuity:' + event, e => {
          if (e.detail?.targetId === 'request-list-l1') window.claimMatrix[list].push({target: e.detail.target, count: e.detail.count});
        });
      }
      document.addEventListener('htmx:sseBeforeMessage', event => {
        if (event.detail?.elt?.getAttribute('data-gesso-live-invalidation') === 'request-list-l1')
          window.claimMatrix.notices.push(event.detail.data);
      });
    }")
    {:requests requests :responses responses :fragment-url fragment-url
     :local-before (prepare-local-state! reader false)}))

(defn- reader-snapshot [^Page reader]
  {:target (chromium/evaluate reader "() => document.getElementById('request-list-l1').id")
   :status (chromium/evaluate reader "() => document.querySelector('#request-list-l1 [data-field=status]').textContent")
   :helper (chromium/evaluate reader "() => document.querySelector('#request-list-l1 [data-field=helper]').textContent")})

(defn- refuse-wrong-target! [^Page reader {:keys [requests responses fragment-url]}]
  (let [target (:target (reader-snapshot reader))
        injected (atom nil)
        handler (reify Consumer
                  (accept [_ route]
                    (let [^Route route route
                          ^APIResponse response (.fetch route)]
                      (try
                        (let [body (.text response)
                              altered (matrix-observation/wrong-body! target body)]
                          (when @injected (throw (ex-info "Repeated wrong-target injection" {})))
                          (reset! injected {:source-status (.status response) :source-body body})
                          (.fulfill route (doto (Route$FulfillOptions.)
                                            (.setResponse response) (.setBody altered))))
                        (finally (.dispose response))))))]
    ;; Observe after the installed runtime's document listener. Do not
    ;; cancel an event or write to the target from the observing code.
    (chromium/evaluate reader "() => {
      const f = window.claimMatrix;
      f.wrong = {html: f.target.outerHTML, swaps: [], completed: 0};
      window.addEventListener('htmx:beforeSwap', e => {
        if (e.detail?.target !== f.target) return;
        const template = document.createElement('template');
        template.innerHTML = e.detail.serverResponse;
        f.wrong.swaps.push({target: e.detail.target.id,
          'response-target': template.content.firstElementChild?.id,
          'should-swap': e.detail.shouldSwap, prevented: e.defaultPrevented});
      });
      document.addEventListener('htmx:afterRequest', e => {
        if (e.detail?.elt === f.root) f.wrong.completed++;
      });
    }")
    (.route reader fragment-url handler)
    (try
      (.click (.locator reader "button[data-gesso-live-refresh='request-list-l1']"))
      (chromium/wait-for-js! reader "() => window.claimMatrix.wrong.completed === 1")
      (let [^Response response (first @responses)
            swap (json/read-str (chromium/evaluate reader "() => JSON.stringify(window.claimMatrix.wrong.swaps[0])") :key-fn keyword)
            facts (merge @injected {:response-status (.status response) :response-body (.text response)
                                    :method (.method (.request response))
                                    :header (.headerValue (.request response) progression-http/request-header-name)
                                    :observed-target (:response-target swap) :swap swap
                                    :counts [(count @requests) (count @responses)
                                             (chromium/evaluate reader "() => window.claimMatrix.wrong.swaps.length")]
                                    :preserved? (chromium/evaluate reader "() => {
                                      const f = window.claimMatrix;
                                      return f.target === document.getElementById('request-list-l1') &&
                                        f.target.outerHTML === f.wrong.html &&
                                        f.root === document.querySelector('[data-gesso-live-fragment]') &&
                                        f.refresh === document.querySelector('button[data-gesso-live-refresh]') &&
                                        !document.getElementById('request-list-l2');
                                    }")})]
        (is (= [1 1 1] (:counts facts)))
        (is (= {:target target :response-target matrix-observation/wrong-target
                :should-swap false :prevented true} swap))
        (is (true? (:preserved? facts)))
        facts)
      (finally (.unroute reader fragment-url handler)))))

(defn- refresh-with-continuity! [^Page reader {:keys [requests responses fragment-url]} expected-count second?]
  (when second? (prepare-local-state! reader true))
  (let [held (atom nil)
        handler (reify Consumer (accept [_ route] (reset! held route)))
        _ (chromium/evaluate reader "() => { const f = window.claimMatrix; f.previous = document.getElementById('request-list-l1'); f.captureStart = f.captures.length; f.restoreStart = f.restores.length; f.ownerStart = f.requestOwners.length;
          f.previousControls = ['claim-selected-request','claim-local-note','claim-local-scroll'].map(id => document.getElementById(id)); }")]
    (.route reader fragment-url handler)
    (try
      (.click (.locator reader "button[data-gesso-live-refresh='request-list-l1']"))
      (.waitForCondition reader (reify BooleanSupplier (getAsBoolean [_] (some? @held))))
      ;; Continue interacting during the actual in-flight refresh. Clicking
      ;; Refresh normally focuses its stable button; the note regains focus
      ;; while the response is held, before framework capture at beforeSwap.
      (chromium/evaluate reader "() => document.getElementById('claim-local-note').focus({preventScroll:true})")
      (let [before (local-snapshot reader)]
        (.resume ^Route @held)
        (.waitForCondition reader (reify BooleanSupplier (getAsBoolean [_] (= expected-count (count @responses)))))
        (chromium/wait-for-js! reader "() => window.claimMatrix.restores.length > window.claimMatrix.restoreStart")
        ;; Continuity restoration at afterSwap precedes HTMX's settle tasks.
        ;; Wait for this exact XHR and adopted node, not a prior settle event,
        ;; before treating its markup as stable for the next acquisition.
        (chromium/wait-for-js! reader reader-settled-script)
        (let [^Response response (nth @responses (dec expected-count))
              physical (json/read-str
                        (chromium/evaluate reader "() => {
                          const f = window.claimMatrix, current = document.getElementById('request-list-l1');
                          return JSON.stringify({
                            'stable-root?': f.root === document.querySelector('[data-gesso-live-fragment]'),
                            'stable-refresh?': f.refresh === document.querySelector('button[data-gesso-live-refresh]'),
                            'replaced-target?': current !== f.previous && !f.previous.isConnected,
                            'stable-invalidation?': !!f.invalidation && f.invalidation.isConnected &&
                              f.invalidation === f.root.querySelector('[data-gesso-live-invalidation=request-list-l1]'),
                            'replaced-controls?': f.previousControls.every((old, i) => {
                              const next = document.getElementById(['claim-selected-request','claim-local-note','claim-local-scroll'][i]);
                              return !!old && !!next && !old.isConnected && old !== next && current.contains(next);
                            }),
                            'request-owners': f.requestOwners.slice(f.ownerStart).map(x => ({
                              'owner-matches?':x.owner === f.root, 'target-matches?':x.target === f.previous})),
                            trigger: f.root.getAttribute('hx-trigger'),
                            captures: f.captures.slice(f.captureStart).map(x => ({count:x.count, 'target-matches?':x.target === f.previous})),
                            restores: f.restores.slice(f.restoreStart).map(x => ({count:x.count, 'target-matches?':x.target === current}))});
                        }") :key-fn keyword)
              after (local-snapshot reader)
              facts (merge physical {:before before :after after
                                     :method (.method (.request response)) :status (.status response)
                                     :counts [(count @requests) (count @responses)]
                                     :canonical (assoc (reader-snapshot reader) :claim-control-count (.count (.locator reader "#claim-request")))})]
          (is (= before after))
          (is (= [{:count 3 :target-matches? true}] (:captures facts) (:restores facts)))
          (is (every? true? (map facts [:stable-root? :stable-refresh? :replaced-target?
                                        :stable-invalidation? :replaced-controls?])))
          (is (= [{:owner-matches? true :target-matches? true}] (:request-owners facts)))
          (is (= [expected-count expected-count] (:counts facts)))
          (is (= "GET" (:method facts)))
          (is (= 200 (:status facts)))
          facts))
      (finally (.unroute reader fragment-url handler)))))

(defn- refuse-obsolete-target! [^Page reader {:keys [requests responses fragment-url]}]
  ;; Keep the obsolete node connected so its real HTMX event reaches the
  ;; installed document boundary. The observer never cancels the response.
  (let [held (atom nil)
        handler (reify Consumer
                  (accept [_ route]
                    (when @held (throw (ex-info "Repeated obsolete response interception" {})))
                    ;; Complete the real HTTP exchange before changing the DOM.
                    (reset! held {:route route :response (.fetch ^Route route)})))
        browser-cut (fn []
                      (merge {:counts [(count @requests) (count @responses)]}
                             (json/read-str
                              (chromium/evaluate reader "() => {
                                const o = window.claimMatrix.obsolete;
                                return JSON.stringify({'original-current?':o.original === document.getElementById('request-list-l1'),
                                  'xhr-bound?':!!o.xhr && o.bound,
                                  'xhr-status':o.xhr?.status, 'before-swaps':o.swaps.length,
                                  'after-swaps':o.afterSwaps, 'terminal-events':o.terminal});
                              }") :key-fn keyword)))
        before (reader-snapshot reader)]
    (chromium/evaluate reader "() => {
      const f = window.claimMatrix, original = document.getElementById('request-list-l1');
      const o = f.obsolete = {original, originalHTML: original.outerHTML,
        xhr: null, bound: false, swaps: [], afterSwaps: 0, terminal: 0,
        captureStart: f.captures.length, restoreStart: f.restores.length};
      window.addEventListener('htmx:beforeRequest', e => {
        if (!o.xhr && e.detail?.elt === f.root) {
          o.xhr = e.detail.xhr; o.bound = e.detail.target === original;
        }
      });
      window.addEventListener('htmx:beforeSwap', e => {
        if (e.detail?.xhr === o.xhr) o.swaps.push({'bound-target?':e.detail.target === original,
          'should-swap':e.detail.shouldSwap, prevented:e.defaultPrevented});
      });
      window.addEventListener('htmx:afterSwap', e => { if (e.detail?.xhr === o.xhr) o.afterSwaps++; });
      window.addEventListener('htmx:afterRequest', e => { if (e.detail?.xhr === o.xhr) o.terminal++; });
    }")
    (.route reader fragment-url handler)
    (try
      (.click (.locator reader "button[data-gesso-live-refresh='request-list-l1']"))
      (.waitForCondition reader (reify BooleanSupplier (getAsBoolean [_] (some? @held))))
      (let [^APIResponse upstream (:response @held)
            fetched {:status (.status upstream) :body (.text upstream)
                     :before-replacement (browser-cut)}]
        (is (= 200 (:status fetched)))
        (is (= [4 3] (get-in fetched [:before-replacement :counts])))
        (chromium/evaluate reader "() => {
          const f = window.claimMatrix, o = f.obsolete, old = o.original;
          const replacement = old.cloneNode(true);
          old.hidden = true; old.id = 'claim-obsolete-target';
          for (const el of old.querySelectorAll('[id]')) el.id = 'obsolete-' + el.id;
          old.after(replacement);
          o.replacement = replacement;
          o.replacementFacts = {'distinct-node?':replacement !== old,
            'original-connected?':old.isConnected,
            'replacement-current?':replacement === document.getElementById('request-list-l1'),
            'stable-parent?':replacement.parentElement === f.root,
            'unchanged-baseline-html?':replacement.outerHTML === o.originalHTML,
            'xhr-not-delivered?':!!o.xhr && o.xhr.status === 0 &&
              o.swaps.length === 0 && o.afterSwaps === 0 && o.terminal === 0};
          o.replacedBeforeResponse = Object.values(o.replacementFacts).every(v => v === true);
          o.oldHTML = old.outerHTML; o.newHTML = replacement.outerHTML;
        }")
        ;; Edit the replacement while the obsolete response is still held.
        ;; DOM attributes alone cannot establish preserved live input values,
        ;; focus, selection range or scroll position.
        (let [local-before (prepare-local-state! reader true)
              before-delivery (browser-cut)
              replacement-facts (json/read-str
                                 (chromium/evaluate reader "() => JSON.stringify(window.claimMatrix.obsolete.replacementFacts)")
                                 :key-fn keyword)]
          (is (every? true? (vals replacement-facts)) (pr-str replacement-facts))
          (.fulfill ^Route (:route @held) (doto (Route$FulfillOptions.) (.setResponse upstream)))
          (chromium/wait-for-js! reader "() => window.claimMatrix.obsolete.terminal === 1")
          (let [^Response response (nth @responses 3)
                physical (json/read-str
                          (chromium/evaluate reader "() => {
                            const f = window.claimMatrix, o = f.obsolete;
                            return JSON.stringify({'bound-original?':o.bound,
                              'replacement-before-response?':o.replacedBeforeResponse,
                              'original-unchanged?':o.original.isConnected && o.original.outerHTML === o.oldHTML,
                              'replacement-unchanged?':o.replacement === document.getElementById('request-list-l1') && o.replacement.outerHTML === o.newHTML,
                              'stable-root?':f.root === document.querySelector('[data-gesso-live-fragment]'),
                              'stable-refresh?':f.refresh === document.querySelector('button[data-gesso-live-refresh]'),
                              swap:o.swaps, 'after-swaps':o.afterSwaps, 'terminal-events':o.terminal,
                              'continuity-counts':[f.captures.length-o.captureStart,f.restores.length-o.restoreStart]});
                          }") :key-fn keyword)
                facts (merge physical {:method (.method (.request response)) :status (.status response)
                                       :response-body (.text response) :before before :after (reader-snapshot reader)
                                       :held-response (assoc fetched :before-delivery before-delivery
                                                             :same-bytes? (Arrays/equals ^bytes (.body upstream) ^bytes (.body response)))
                                       :local-before local-before :local-after (local-snapshot reader)
                                       :counts [(count @requests) (count @responses)]})]
            (is (= [{:bound-target? true :should-swap false :prevented true}] (:swap facts)))
            (is (every? true? (map facts [:bound-original? :replacement-before-response?
                                         :original-unchanged? :replacement-unchanged? :stable-root? :stable-refresh?])))
            (is (= [4 4] (:counts facts)))
            (is (= [0 0] (:continuity-counts facts)))
            (is (= 0 (:after-swaps facts)))
            (is (= before (:after facts)))
            (is (= local-before (:local-after facts)))
            (is (= 200 (:status facts)))
            (is (matrix-observation/held-response-matches? facts))
            facts)))
      (finally
        (when-let [^APIResponse response (:response @held)] (.dispose response))
        (.unroute reader fragment-url handler)
        ;; Remove only the test's obsolete node, after observing refusal.
        (chromium/evaluate reader "() => { const o = window.claimMatrix.obsolete; if (o?.replacement) o.original.remove(); }")))))

(defn- acquire-current-target! [^Page reader observations]
  (let [facts (refresh-with-continuity! reader observations 5 true)
        ^Response response (nth @(:responses observations) 4)
        replaced? (chromium/evaluate reader "() => { const o = window.claimMatrix.obsolete; return !o.replacement.isConnected && document.getElementById('request-list-l1') !== o.replacement; }")]
    (is (true? replaced?))
    (assoc facts :response-body (.text response) :replaced-current? replaced?)))

(defn- observe-second-notice! [^Page reader {:keys [requests responses]} emit!]
  ;; Deliver through the installed source/SSE route, never dispatch a DOM event
  ;; from the observer. A repeat notice need not entail a second mutation.
  (let [local-before (prepare-local-state! reader true)
        counts-before [(count @requests) (count @responses)]
        _ (chromium/evaluate reader "() => {
          const f = window.claimMatrix, target = document.getElementById('request-list-l1');
          f.probe = {target, html: target.outerHTML, owners: f.requestOwners.length,
                     captures: f.captures.length, restores: f.restores.length};
        }")
        probes (fn [] (->> (chromium/evaluate reader "() => window.claimMatrix.notices.slice()")
                           (map edn/read-string)
                           (filter #(= :claim-observation/continuity-probe
                                       (get-in % [:invalidation :change/kind]))) vec))
        before (count (probes))
        emitted (emit!)]
    (chromium/wait-for-js! reader "() => window.claimMatrix.notices.some(n => n.includes(':claim-observation/continuity-probe'))")
    (let [notices (probes)
          preserved? (chromium/evaluate reader "() => {
            const f = window.claimMatrix, p = f.probe;
            return p.target.isConnected && p.target === document.getElementById('request-list-l1') &&
              p.target.outerHTML === p.html && f.root === document.querySelector('[data-gesso-live-fragment]') &&
              f.refresh === document.querySelector('button[data-gesso-live-refresh]') &&
              f.invalidation === f.root.querySelector('[data-gesso-live-invalidation=request-list-l1]') &&
              p.owners === f.requestOwners.length && p.captures === f.captures.length && p.restores === f.restores.length;
          }")
          facts {:emitted emitted :notice (first notices) :probe-counts [before (count notices)]
                 :counts-before counts-before :counts-after [(count @requests) (count @responses)]
                 :preserved? preserved? :local-before local-before :local-after (local-snapshot reader)}]
      (is (= [0 1] (:probe-counts facts)))
      (is (= [2 2] (:counts-before facts) (:counts-after facts)))
      (is (true? preserved?))
      (is (= local-before (:local-after facts)))
      (is (= emitted (get-in facts [:notice :progression]) (get-in facts [:notice :invalidation :progression])))
      facts)))

(defn- refresh-reader! [^Page reader {:keys [requests responses local-before] :as observations} emit!]
  (let [initial (chromium/evaluate reader "() => document.querySelector('[data-gesso-live-fragment]').getAttribute('data-gesso-live-initial-progression')")
        retained #(chromium/evaluate reader "() => sessionStorage.getItem('gesso.example.claim.minimum-read.v1')")
        steps (atom [])
        observe-exchange! (fn [f]
                            (let [before (retained)
                                  result (f)
                                  ^Response response (peek @responses)]
                              (swap! steps conj {:request (.headerValue (.request response) progression-http/request-header-name)
                                                 :response (.headerValue response progression-http/response-header-name)
                                                 :before before :after (retained)})
                              result))
        advisory
        (stage! :reader-advisory
          (fn []
            (chromium/wait-for-js! reader "() => window.claimMatrix.notices.length > 0")
            (is (true? (chromium/evaluate reader "() => window.claimMatrix.target === document.getElementById('request-list-l1') && window.claimMatrix.target.querySelector('[data-field=status]').textContent === 'open' && window.claimMatrix.target.querySelector('[data-field=helper]').textContent === 'unassigned'")))
            (is (empty? @requests))
            (is (empty? @responses))
            (let [preserved? (chromium/evaluate reader "() => {
                    const f = window.claimMatrix;
                    return f.target.isConnected && f.target === document.getElementById('request-list-l1') &&
                      f.target.outerHTML === f.initialHTML &&
                      f.root === document.querySelector('[data-gesso-live-fragment]') &&
                      f.refresh === document.querySelector('button[data-gesso-live-refresh]') &&
                      f.invalidation === f.root.querySelector('[data-gesso-live-invalidation=request-list-l1]') &&
                      f.requestOwners.length === 0 && f.captures.length === 0 && f.restores.length === 0;
                  }")
                  notices (mapv edn/read-string (chromium/evaluate reader "() => window.claimMatrix.notices.slice()"))
                  local-after (local-snapshot reader)]
              (is (true? preserved?))
              (is (= local-before local-after))
              (doseq [event notices]
                (is (= {:topic :example/request-list :id "l1"}
                       (select-keys (:invalidation event) [:topic :id])))
                (is (= (:progression event) (get-in event [:invalidation :progression])))
                (progression/wire->requirement (:progression event)))
              {:notices notices :before (reader-snapshot reader) :requests-before (count @requests)
               :responses-before (count @responses) :advisory-preserved? preserved?
               :local-after-advisory local-after})))
        refused (stage! :reader-wrong-target-refused #(observe-exchange! (fn [] (refuse-wrong-target! reader observations))))
        adopted
        (stage! :reader-refresh-adopted
          (fn []
            (let [swap (observe-exchange! #(refresh-with-continuity! reader observations 2 false))
                  ^Response response (second @responses)
                  header (.headerValue (.request response) progression-http/request-header-name)
                  carried (progression-http/decode-request-progression header)]
              (is (every? #(progression/covers? carried (progression/wire->requirement (:progression %))) (:notices advisory)))
              (merge (select-keys swap [:method :status :stable-root? :stable-refresh? :replaced-target?])
                     {:header header :after (:canonical swap)
                      :requests-after (first (:counts swap)) :responses-after (second (:counts swap))
                      :first-swap swap}))))
        [second-notice second-swap]
        (stage! :reader-second-refresh-adopted
          (fn []
            (let [notice (observe-second-notice! reader observations emit!)
                  swap (observe-exchange! #(refresh-with-continuity! reader observations 3 false))
                  ^Response response (nth @responses 2)
                  header (.headerValue (.request response) progression-http/request-header-name)]
              (is (progression/covers? (progression-http/decode-request-progression header)
                                       (progression/wire->requirement (:emitted notice))))
              [(assoc notice :header header) swap])))
        obsolete (stage! :reader-obsolete-target-refused #(observe-exchange! (fn [] (refuse-obsolete-target! reader observations))))
        current (stage! :reader-current-refresh-adopted
                   (fn []
                     (let [result (observe-exchange! #(acquire-current-target! reader observations))]
                       (is (matrix-observation/reader-progression-matches?
                            "request-list-l1" {:header (:header adopted) :wrong-target refused
                                               :continuity {:second-notice second-notice}
                                               :progression-trace {:initial initial :steps @steps}}))
                       result)))]
    (when *reader-observation*
      (reset! *reader-observation*
              (merge (dissoc advisory :local-after-advisory) (dissoc adopted :first-swap)
                     {:wrong-target refused
                      :continuity {:before-competition local-before :after-advisory (:local-after-advisory advisory)
                                   :second-notice second-notice :swaps [(:first-swap adopted) second-swap]}
                      :obsolete-acquisition {:refused obsolete :current current}
                      :progression-trace {:initial initial :steps @steps}})))))

(defn matrix! [base artifact-path expected-action {:keys [subscription-count await-worker-ack! emit-continuity-notice! race-invocations]}]
  (let [bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        harness (stage! :chromium-launch #(chromium/start! {:args ["--no-sandbox" "--disable-dev-shm-usage"]}))]
    (try
      (observe-page! harness base bytes expected-action "helper-1" true
        (fn [^Page a]
          (observe-page! harness base bytes expected-action "helper-2" true
            (fn [^Page b]
              (observe-page! harness base bytes expected-action "reader" false
                (fn [^Page reader]
                  (let [ra (capture-race! a base) rb (capture-race! b base)
                        reader-observations (observe-reader! reader base)]
                    (stage! :three-subscriptions
                      (fn [] (.waitForCondition reader
                                (reify BooleanSupplier (getAsBoolean [_] (= 3 (subscription-count)))))))
                    (let [results (stage! :competing-settlements
                                    (fn []
                                      (let [phase (volatile! [:click "helper-2"])]
                                        (try
                                          (.click (.locator b "#claim-request"))
                                          (vreset! phase [:click "helper-1"])
                                          (.click (.locator a "#claim-request"))
                                          (vreset! phase [:settlement "helper-1"])
                                          (let [winner (finish-claim! a (:responses ra) expected-action :confirmed)
                                                _ (vreset! phase [:settlement "helper-2"])
                                                loser (finish-claim! b (:responses rb) expected-action :rejected)
                                                results [winner loser]]
                                            (vreset! phase :race-post-correspondence)
                                            (check-race-posts! [ra rb] results)
                                            results)
                                          (catch Exception cause
                                            (retain-race-failure! @phase {"helper-1" ra "helper-2" rb} race-invocations)
                                            (throw cause))))))]
                      (stage! :worker-acknowledgment
                        (fn [] (is (pos? (:total-dispatch-accepted (await-worker-ack!))))))
                      (refresh-reader! reader reader-observations emit-continuity-notice!)
                      ;; Keep capturing until the reader sequence finishes,
                      ;; so later duplicate posts cannot inherit the race.
                      (let [posts (check-race-posts! [ra rb] results)]
                        (when *matrix-observations*
                          (swap! *matrix-observations* assoc :race-posts posts)))
                      results))))))))
      (finally (chromium/stop! harness)))))

(def ^:private matrix-boundaries matrix-observation/boundaries)

(defn matrix-report
  "Diagnostic for the selected three-session history, not application admission."
  [{:keys [completed first-missing-observation page-failure race-failure]} counts]
  (let [prefix-count (count (take-while true? (map = matrix-boundaries completed)))
        next-boundary (get matrix-boundaries prefix-count)
        passed? (and (= matrix-boundaries completed) (nil? first-missing-observation) (nil? page-failure) (nil? race-failure)
                     (pos? (:test counts 0)) (pos? (:pass counts 0))
                     (zero? (+ (:fail counts 0) (:error counts 0))))]
    (cond-> {:completed completed :counts counts
     :status (if passed? :passed :incomplete)
     :first-missing-observation
     (when-not passed? (or next-boundary first-missing-observation
                           :installed-host-or-cleanup))
     :authority :none :certificate :not-issued}
      page-failure (assoc :page-failure page-failure)
      race-failure (assoc :race-failure race-failure))))

(defn run-observation!
  "Run an installed Chromium observation without terminating the owning JVM.
   Matrix and pending-reload yield separate paired source-bound facts."
  [artifact-path mode]
  (when-not (contains? #{nil "submit" "compete" "pending" "matrix" "pending-reload" "unresolved-reload" "missing-reload" "compatible-generation" "refused-reload"} mode)
    (throw (ex-info "Unknown browser qualification mode." {:mode mode})))
  (when-not (and artifact-path (.isFile (io/file artifact-path)))
    (throw (ex-info "Supply the actual compiled Claim browser artifact and its adjacent receipt." {})))
  (let [counts (ref t/*initial-report-counters*)
        observations (atom {:completed [] :first-missing-observation nil})
        reader (atom nil) race (atom nil) events (atom [])
        matrix? (= "matrix" mode)
        pending-reload? (= "pending-reload" mode)
        pending (atom (when pending-reload? {:bytes (Files/readAllBytes (.toPath (io/file artifact-path)))}))
        unresolved? (contains? #{"unresolved-reload" "missing-reload" "compatible-generation"} mode)
        unresolved (atom nil)
        receipt (when (or matrix? pending-reload? unresolved?) (build/verify-generated-artifact!
                                (entrypoint/compile-browser-assembly! (boot/browser-declaration)) artifact-path))]
    (binding [t/*report-counters* counts
              *matrix-observations* (when matrix? observations)
              *reader-observation* (when matrix? reader)
              *pending-reload-observation* (when pending-reload? pending)
              recovery/*command-control-facts* (when (or matrix? pending-reload?) race)
              recovery/*source-owned-claim-qualification-events* (when (or matrix? pending-reload? unresolved?) events)
              recovery/*unresolved-reload-facts* (when unresolved? unresolved)
              recovery/*source-owned-claim-artifact* artifact-path
              recovery/*source-owned-claim-browser-observer* (when (nil? mode) observe!)
              recovery/*source-owned-claim-browser-submit* (when (= "submit" mode) submit!)
              recovery/*source-owned-claim-compete* (case mode "compete" compete! "matrix" matrix! "refused-reload" refused-reload! nil)
              recovery/*source-owned-claim-response-loss* (when (= "refused-reload" mode) :loser)
              recovery/*source-owned-claim-advisory* (when (= "matrix" mode) :browser-matrix)
              recovery/*source-owned-claim-compatible-generation* (= "compatible-generation" mode)
              recovery/*source-owned-claim-unresolved-reload* (when (#{"unresolved-reload" "compatible-generation"} mode) (partial unresolved-reload! false))
              recovery/*source-owned-claim-missing-reload* (when (= "missing-reload" mode) (partial unresolved-reload! true))
              recovery/*source-owned-claim-pending* (when (#{"pending" "pending-reload"} mode) pending!)]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    (t/do-report (assoc @counts :type :summary))
    (let [report (when matrix? (matrix-report @observations @counts))
          facts (cond
                  unresolved? {:startup {:receipt receipt :counts @counts :events @events}
                               :recovery @unresolved}
                  pending-reload?
                  {:startup {:receipt receipt :counts @counts :events @events}
                   :command @race :pending-reload (:facts @pending)}
                  :else {:startup {:receipt receipt :counts @counts :events @events}
                   :matrix @observations :race @race :reader @reader})
          matched? (and (= :passed (:status report))
                        (matrix-observation/matches? (assoc (profile/describe!) :artifact-binding {:receipt receipt}) facts))]
      {:report report :facts facts :matched? (boolean matched?)
       :passed? (and (pos? (:test @counts)) (pos? (:pass @counts))
                     (zero? (+ (:fail @counts) (:error @counts)))
                     (or (nil? report) matched?))})))

(defn -main [& [artifact-path mode]]
  (let [{:keys [report facts matched? passed?]} (run-observation! artifact-path mode)]
    (when report (prn (assoc report :control-observations-matched? matched?)))
    (when matched?
      (doseq [id matrix-observation/control-ids]
        (controls/emit! :claim-job/browser-matrix id :boundary/browser-adoption (matrix-observation/outcome id) facts)))
    (shutdown-agents)
    (System/exit (if passed? 0 1))))
