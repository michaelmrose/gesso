(ns gesso.assurance.claim-generation-fixture
  "Selected cross-generation HTTP recovery, not a browser observation."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [is]]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [ring.util.codec :as codec])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.nio.file Files]
           [java.util Arrays]))

(def ^:private assets
  ["/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"])
(def ^:private tables
  #{:requests :request_assignments :memberships :gesso_commands
    :gesso_transition_evidence :gesso_initializations :gesso_publication_manifests})

(defn- rows [node]
  (into {} (map (fn [table]
                  [table (set (xtdb/q-from node (str "SELECT *, _system_from, _system_to FROM "
                                                   (name table) " FOR ALL SYSTEM_TIME")))])) tables))

(defn- request [base path]
  (-> (HttpRequest/newBuilder (URI/create (str base path)))
      (.timeout (Duration/ofSeconds 30))
      (.header "fixture-principal" "helper-1")))

(defn- get-assets! [client base]
  (into {} (for [path assets
                 :let [r (.send client (.build (request base path)) (HttpResponse$BodyHandlers/ofByteArray))]]
             (do (is (= 200 (.statusCode r)))
                 (is (pos? (alength ^bytes (.body r))))
                 [path (.body r)]))))

(defn- post! [client base path wire gate]
  (.send client (-> (request base path)
                    (.header "fixture-gate" gate)
                    (.header "x-gesso-proving-csrf" "boot-csrf")
                    (.header "x-gesso-recovery-only" "true")
                    (.header "content-type" "application/x-www-form-urlencoded")
                    (.POST (HttpRequest$BodyPublishers/ofString
                            (codec/form-encode {transport/command-parameter (pr-str wire)})))
                    .build)
         (HttpResponse$BodyHandlers/ofString)))

(defn- await-successor-cycle! [worker]
  ;; The newly activated worker can append acquisition/acknowledgment
  ;; transactions. A retained-log sample requires a stable processed cut,
  ;; not a race against that first cycle. Never retry a failed observation.
  (let [deadline (+ (System/nanoTime) 30000000000)]
    (loop []
      (let [{:keys [status cycles in-cycle? stop-requested?] :as state}
            (lifecycle/status worker)]
        (cond
          (and (= :idle status) (pos? cycles) (false? in-cycle?)
               (false? stop-requested?) (nil? (:cursor state))) state
          (or stop-requested?
              (not (#{:starting :waiting-for-activation :running :idle} status))
              (>= (System/nanoTime) deadline))
          (throw (ex-info "Successor worker did not complete its initial scan."
                          (select-keys state [:status :cycles :in-cycle? :stop-requested?])))
          :else (do (Thread/sleep 10) (recur)))))))

(def ^:dynamic *successor-artifact* nil)
(def ^:dynamic *incompatible-artifact* nil)

(defn- artifact-bytes [path]
  (Files/readAllBytes (.toPath (io/file path))))

(defn replace-owner!
  "Retire the predecessor and reopen its original HTTP origin and retained
   store. Return the exact successor; the caller must stop it. This is an
   explicit compatible same-build restart by default. The opt-in paired
   build job supplies a separately verified, same-manifest successor artifact.
   Neither path establishes changed-decoder compatibility."
  [running options]
  (let [old (:system running)
        old-node (:xtdb/connectable old)
        old-token (xtdb/current-submission-policy-token old-node)
        old-worker (get old managed/handle-key)
        listener (get old host/listener-key)
        base (:base-url listener)
        before (rows old-node)
        predecessor-path (:artifact-path options)
        successor-path (or *successor-artifact* predecessor-path)
        expected (when *successor-artifact*
                   (let [manifest (entrypoint/compile-browser-assembly! (boot/browser-declaration))
                         prior (build/verify-generated-artifact! manifest predecessor-path)
                         next (build/verify-generated-artifact! manifest successor-path)]
                     (when-not (and (= prior (:browser-receipt running))
                                    (= (:stamp prior) (:stamp next))
                                    (not (Files/isSameFile (.toPath (io/file predecessor-path))
                                                           (.toPath (io/file successor-path)))))
                       (throw (ex-info "Paired generation artifacts do not correspond." {})))
                     next))]
    (with-open [client (HttpClient/newHttpClient)]
      (let [retained-assets (get-assets! client base)]
        (when expected
          (is (Arrays/equals ^bytes (retained-assets "/claim-assets/runtime.js")
                             ^bytes (artifact-bytes predecessor-path))))
        (boot/stop! running)
        (is (= :stopped (:status (lifecycle/status old-worker))))
        (is ((:drained? listener)))
        (is (nil? (xtdb/current-submission-policy-token old-node)))
        (let [next (boot/start! (-> options
                                   (assoc :http-port (:port listener) :artifact-path successor-path)
                                   (assoc-in [:worker-options :worker-id] "compatible-successor")))
              system (:system next)
              node (:xtdb/connectable system)
              successor-base (get-in system [host/listener-key :base-url])]
          (try
            (when-not (= base successor-base)
              (throw (ex-info "Successor changed browser origin." {:old base :new successor-base})))
            (is (= base successor-base))
            (is (not (identical? old-node node)))
            (is (not= (lifecycle/lifecycle-reference old-worker)
                      (lifecycle/lifecycle-reference (get system managed/handle-key))))
            (is (some? (xtdb/current-submission-policy-token node)))
            (is (not (identical? old-token (xtdb/current-submission-policy-token node))))
            (is (= 503 (:status ((:biff.ring/handler old) {:request-method :post :uri "/operations/request/claim"}))))
            (is (= (get-in running [:installation :initialization-root])
                   (get-in next [:installation :initialization-root])))
            (is (= (or expected (:browser-receipt running)) (:browser-receipt next)))
            (is (= (get-in running [:installation :source-fingerprint])
                   (get-in next [:installation :source-fingerprint])))
            (is (= before (rows node)))
            (let [served (get-assets! client successor-base)]
              (doseq [asset assets]
                (is (Arrays/equals ^bytes (if (and expected (= asset "/claim-assets/runtime.js"))
                                            (artifact-bytes successor-path)
                                            (retained-assets asset))
                                   ^bytes (served asset)) asset)))
            (await-successor-cycle! (get system managed/handle-key))
            next
            (catch Throwable error
              (try (boot/stop! next) (catch Throwable cleanup (.addSuppressed error cleanup)))
              (throw error))))))))

(defn exercise!
  "Recover a committed, unsettled original command on a newly activated
   compatible owner. A version mutation tests the refusal boundary, not a
   historical incompatible binary. check! consumes the actual settlement."
  [running options path original-wire recovery-command invocations submission-mode check!]
  (let [old (:system running)
        before (rows (:xtdb/connectable old))
        calls @invocations
        old-wire (protocol/command->wire recovery-command)
        ;; Only the attempt identity changes; the retained command binding
        ;; was produced from the original rendered action before commitment.
        wire (assoc original-wire :execution-id (:execution-id old-wire))]
    (is (= old-wire wire))
    (is (= (dissoc original-wire :execution-id) (dissoc wire :execution-id)))
    (is (not= (:execution-id original-wire) (:execution-id wire)))
    (with-open [client (HttpClient/newHttpClient)]
      (let [next (replace-owner! running options)
            system (:system next)
            node (:xtdb/connectable system)
            base (get-in system [host/listener-key :base-url])]
        (try
          (let [page (.send client (.build (request base "/claim-observer")) (HttpResponse$BodyHandlers/ofString))
                worker (get system managed/handle-key)
                cut (await-successor-cycle! worker)
                retained (coverage/observe-local-processed-retained-clocked-inputs! node)
                after-cut (lifecycle/status worker)]
            (is (= :idle (:status cut) (:status after-cut)))
            (is (= (:cycles cut) (:cycles after-cut)))
            (is (false? (:in-cycle? after-cut)))
            (is (false? (:stop-requested? after-cut)))
            (is (= 200 (.statusCode page)))
            (is (.contains (.body page) "data-field=\"status\">claimed<"))
            (is (.contains (.body page) "data-field=\"helper\">helper-1<"))
            (is (.contains (.body page) "id=\"claim-recover\""))
            (is (not (.contains (.body page) "id=\"claim-request\"")))
            (is (= :observed (:status retained))
                (pr-str (select-keys retained [:status :reason :message-id :field :decode-reason])))
            (reset! submission-mode :reconcile)
            (doseq [version ["2" "4"]]
              (let [r (post! client base path (assoc wire :protocol-version version) "yes")]
                (is (= 400 (.statusCode r)))
                (is (= "Command request not admitted." (.body r)))
                (is (= "no-store" (.orElse (.firstValue (.headers r) "cache-control") "")))
                (is (= calls @invocations))
                (is (= before (rows node)))))
            (is (= 403 (.statusCode (post! client base path wire "no"))))
            (let [r (post! client base path wire "yes")]
              (is (= 200 (.statusCode r)))
              (is (= calls @invocations))
              (is (= before (rows node)))
              (is (= retained (coverage/observe-local-processed-retained-clocked-inputs! node)))
              (check! node {:status (.statusCode r) :body (.body r)} retained)))
          (finally (boot/stop! next)))))))
