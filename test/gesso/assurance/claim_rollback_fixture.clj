(ns gesso.assurance.claim-rollback-fixture
  "Retained-store rollback to the previously accepted Claim artifact."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.http-operation :as transport]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [ring.util.codec :as codec])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.time Duration]
           [java.util Arrays]))

(defn- snapshot [node tables]
  {:rows (into {} (map (fn [table] [table (set (xtdb/q-from node (str "SELECT *, _system_from, _system_to FROM " (name table) " FOR ALL SYSTEM_TIME")))])) tables)
   :schema (into #{} (filter #(contains? (set (map name tables)) (:table-name %)))
                 (xtdb/q-from node "SELECT table_name, column_name, data_type FROM information_schema.columns WHERE table_schema = 'public'"))})

(defn- request [base path]
  (-> (HttpRequest/newBuilder (URI/create (str base path)))
      (.timeout (Duration/ofSeconds 30))
      (.header "fixture-principal" "helper-1")))

(defn- post! [client base command gate]
  (.send client (-> (request base "/operations/request/claim")
                    (.header "fixture-gate" gate)
                    (.header "x-gesso-proving-csrf" "boot-csrf")
                    (.header "content-type" "application/x-www-form-urlencoded")
                    (.POST (HttpRequest$BodyPublishers/ofString
                            (codec/form-encode {transport/command-parameter (pr-str (protocol/command->wire command))})))
                    .build) (HttpResponse$BodyHandlers/ofString)))

(defn exercise!
  "Stop a committed host whose response was lost; reject an invalid candidate
   and reopen the original store with the original supported artifact. check!
   consumes the actual recovery response while the new owner remains live."
  [running options recovery-command invocations submission-mode check!]
  (let [old (:system running) node (:xtdb/connectable old)
        old-token (xtdb/current-submission-policy-token node)
        tables (into #{:gesso_commands :request_assignments :gesso_transition_evidence
                       :gesso_initializations :gesso_publication_manifests} (map second) (:initializer options))
        before (snapshot node tables)
        calls @invocations
        artifact (get-in running [:installation :artifact])
        root (get-in running [:installation :initialization-root])
        bytes (Files/readAllBytes (.toPath (io/file (:artifact-path options))))
        start host/start!]
    (is (seq (:schema before)))
    (is (= (set (map name tables)) (set (map :table-name (:schema before)))))
    (boot/stop! running)
    (is (nil? (xtdb/current-submission-policy-token node)))
    (is (= :stopped (:status (lifecycle/status (get old managed/handle-key)))))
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
    (let [checks (atom 0)
          retained (atom nil)
          restored (with-redefs [host/start!
                                 (fn [assembly delegate config]
                                   (let [qualify! (:pre-traffic-check! config)]
                                     (start assembly delegate
                                            (assoc config :pre-traffic-check!
                                                   (fn [system]
                                                     (let [new-node (:xtdb/connectable system)
                                                           token (xtdb/current-submission-policy-token new-node)]
                                                       (is (true? (qualify! system)))
                                                       (is (not (identical? node new-node)))
                                                       (is (some? token))
                                                       (is (not (identical? old-token token)))
                                                       (is (= :open (:phase (xtdb/owned-submission-policy-state new-node token))))
                                                       (is (= before (snapshot new-node tables)))
                                                       (is (zero? (:cycles (lifecycle/status (get system managed/handle-key)))))
                                                       (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
                                                       (let [history (coverage/observe-local-processed-retained-replay-inputs! new-node)]
                                                         (is (= :observed (:status history)) (pr-str (select-keys history [:status :reason])))
                                                         (reset! retained history))
                                                       (swap! checks inc)
                                                       true))))))]
                     (boot/start! options))
          new-node (get-in restored [:system :xtdb/connectable])
          base (get-in restored [:system host/listener-key :base-url])]
      (try
        (is (= 1 @checks))
        (is (= root (get-in restored [:installation :initialization-root])))
        (is (= artifact (get-in restored [:installation :artifact])))
        (is (= (:candidate-report running) (:candidate-report restored)))
        (is (= 503 (:status ((:biff.ring/handler old) {:uri "/claim-observer"}))))
        (is (nil? (xtdb/current-submission-policy-token node)))
        (with-open [client (HttpClient/newHttpClient)]
          (let [asset (.send client (.build (request base "/claim-assets/runtime.js")) (HttpResponse$BodyHandlers/ofByteArray))
                page (.send client (.build (request base "/claim-observer")) (HttpResponse$BodyHandlers/ofString))]
            (is (= 200 (.statusCode asset) (.statusCode page)))
            (is (Arrays/equals ^bytes bytes ^bytes (.body asset)))
            (is (.contains (.body page) "data-field=\"status\">claimed<"))
            (is (not (.contains (.body page) "id=\"claim-request\""))))
          (reset! submission-mode :reconcile)
          (is (= 403 (.statusCode (post! client base recovery-command "no"))))
          (let [result (post! client base recovery-command "yes")]
            (is (= 200 (.statusCode result)))
            (is (= calls @invocations))
            (is (= before (snapshot new-node tables)))
            (check! new-node {:status (.statusCode result) :body (.body result)} @retained)))
        (finally (boot/stop! restored))))))
