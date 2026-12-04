(ns gesso.assurance.claim-incompatible-generation-test
  "Physical generation change with an intentionally incompatible request gate.
   May select independently compiled same-manifest artifacts. This is
   not an incompatible historical runtime binary."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [clojure.xml :as xml]
            [gesso.assurance.claim-generation-fixture :as generation]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [ring.util.codec :as codec])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]))

(defn- request [base path]
  (-> (HttpRequest/newBuilder (URI/create (str base path)))
      (.timeout (Duration/ofSeconds 30))
      (.header "fixture-principal" "helper-1")))

(defn- rendered! [client base]
  (let [response (.send client (.build (request base "/claim-observer")) (HttpResponse$BodyHandlers/ofString))
        button (re-find #"<button\b[^>]*id=\"claim-request\"[^>]*>.*?</button>" (.body response))]
    (is (= 200 (.statusCode response)))
    (when-not button (throw (ex-info "Missing rendered Claim action" {})))
    (let [attrs (:attrs (xml/parse (ByteArrayInputStream. (.getBytes ^String button StandardCharsets/UTF_8))))]
      {:path (:hx-post attrs) :headers (json/read-str (:hx-headers attrs))
       :action (edn/read-string (:data-gesso-live-optimistic attrs))})))

(defn- command [rendered id attempt]
  (protocol/command (assoc (select-keys (:action rendered) [:operation :arguments :observed-basis])
                           :command-id id :execution-id (identity/execution-id attempt))))

(defn- post-wire! [client base rendered wire recovery?]
  (let [req (request base (:path rendered))]
    (doseq [[k v] (:headers rendered)] (.header req k v))
    (when recovery? (.header req "x-gesso-recovery-only" "true"))
    (.send client (-> req (.header "fixture-gate" "yes")
                      (.header "content-type" "application/x-www-form-urlencoded")
                      (.POST (HttpRequest$BodyPublishers/ofString
                              (codec/form-encode {transport/command-parameter (pr-str wire)})))
                      .build)
           (HttpResponse$BodyHandlers/ofString))))

(defn- refuse! [status response]
  (is (= status (.statusCode response)))
  (is (= "Command request not admitted." (.body response)))
  (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") ""))))

(deftest obsolete-rendered-action-refused-by-successor-gate
  (binding [recovery/*source-owned-claim-artifact* (or recovery/*source-owned-claim-artifact*
                                                     (System/getenv "GESSO_CLAIM_GENERATION_ARTIFACT"))]
    (with-redefs-fn
      {#'recovery/check-source-owned-boot!
       (fn [options winner before invocations _ submission-mode & _]
         (let [old (boot/start! options)
               base (get-in old [:system host/listener-key :base-url])
               old-gate (:authorize-request? options)
               old-node (get-in old [:system :xtdb/connectable])
               current-token "successor-csrf"
               gate-observations (atom [])
               successor-options (assoc options
                                         :csrf-for (constantly current-token)
                                         :authorize-request?
                                         (fn [ctx]
                                           (let [token (get-in ctx [:headers "x-gesso-proving-csrf"])
                                                 admitted? (and (= current-token token)
                                                                (true? (old-gate (assoc-in ctx [:headers "x-gesso-proving-csrf"] "boot-csrf"))))]
                                             (swap! gate-observations conj [token admitted?])
                                             admitted?)))]
           (try
             (with-open [client (HttpClient/newHttpClient)]
               (let [obsolete (rendered! client base)
                     obsolete-cmd (command obsolete (identity/command-id "obsolete-generation-action") "obsolete-attempt")
                     obsolete-wire (protocol/command->wire obsolete-cmd)
                     prior (coverage/observe-local-processed-retained-replay-inputs! old-node)
                     successor (generation/replace-owner! old successor-options)]
                 (try
                   (let [system (:system successor)
                         node (:xtdb/connectable system)
                         current (rendered! client base)
                         cut (coverage/observe-local-processed-retained-replay-inputs! node)
                         current-cmd (command current (:command-id winner) "current-generation-attempt")
                         unchanged! (fn []
                                      (is (= cut (coverage/observe-local-processed-retained-replay-inputs! node)))
                                      (is (= [before] (xtdb/q-from node "SELECT * FROM requests")))
                                      (is (empty? (xtdb/q-from node "SELECT * FROM gesso_commands")))
                                      (is (empty? (xtdb/q-from node "SELECT * FROM request_assignments")))
                                      (is (empty? @invocations)))]
                     (is (= :observed (:status prior) (:status cut)))
                     (is (= prior cut))
                     (is (= {"x-gesso-proving-csrf" "boot-csrf"} (:headers obsolete)))
                     (is (= {"x-gesso-proving-csrf" current-token} (:headers current)))
                     (is (= (:path obsolete) (:path current) "/operations/request/claim"))
                     (is (= (select-keys (:action obsolete) [:operation :arguments])
                            (select-keys (:action current) [:operation :arguments])))
                     (is (not= (:command-id obsolete-cmd) (:command-id current-cmd)))
                     (refuse! 403 (post-wire! client base obsolete obsolete-wire false))
                     (unchanged!)
                     (refuse! 403 (post-wire! client base obsolete obsolete-wire true))
                     (unchanged!)
                     ;; Mutate only the captured wire version. Even refreshed
                     ;; request credentials cannot admit an unsupported format.
                     ;; These probes are not historical decoder executions.
                     (doseq [version ["2" "4"] recovery? [false true]]
                       (refuse! 400 (post-wire! client base (assoc obsolete :headers (:headers current))
                                                (assoc obsolete-wire :protocol-version version) recovery?))
                       (unchanged!))
                     (is (= [["boot-csrf" false] ["boot-csrf" false]] @gate-observations))
                     ;; Refreshing request authorization must not convert an
                     ;; unknown old recovery-only command into a submission.
                     (reset! submission-mode :reconcile)
                     (try
                       (let [wire (protocol/command->wire
                                   (assoc obsolete-cmd :execution-id (identity/execution-id "obsolete-recovery")))]
                         (is (= (dissoc obsolete-wire :execution-id) (dissoc wire :execution-id)))
                         (refuse! 403 (post-wire! client base (assoc obsolete :headers (:headers current)) wire true)))
                       (unchanged!)
                       (finally (reset! submission-mode :submit)))
                     (is (= [["boot-csrf" false] ["boot-csrf" false] [current-token true]] @gate-observations))
                     (let [r (post-wire! client base current (protocol/command->wire current-cmd) false)
                           settled (@#'recovery/settlement! {:status (.statusCode r) :body (.body r)})]
                       (@#'recovery/check-boot-claim-correlation! node cut before (:action current) invocations current-cmd settled nil)
                       (is (= [current-token true] (last @gate-observations)))
                       (is (= 1 (count @invocations)))))
                   (finally (boot/stop! successor)))))
             (finally (boot/stop! old)))))}
      #(recovery/check-source-owned-claim-startup-with-recorded-artifact!))))
