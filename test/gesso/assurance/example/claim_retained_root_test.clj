(ns gesso.assurance.example.claim-retained-root-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-claim-deployment :as deployment]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.initialization :as initialization]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.outbox.schema :as schema]
            [gesso.live.outbox.writer-policy :as policy]
            [gesso.model.inductive-plan :as induction])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- snapshot [node]
  (into {:ledger (set (frontier/q-from! node "SELECT _id, committed, system_time FROM xt.txs"))}
        (for [table ["requests" "memberships" "request_assignments" "gesso_commands"
                     "gesso_transition_evidence" "gesso_live_outbox"
                     "gesso_initializations" "gesso_publication_manifests"]]
          [table (set (frontier/q-from! node (str "SELECT *, _system_from FROM " table)))])))

(defn- page-status! [system]
  (with-open [client (HttpClient/newHttpClient)]
    (.statusCode (.send client
                       (-> (HttpRequest/newBuilder
                            (URI/create (str (get-in system [host/listener-key :base-url]) "/claim-observer")))
                           (.header "fixture-principal" "helper-1")
                           (.timeout (Duration/ofSeconds 10)) .GET .build)
                       (HttpResponse$BodyHandlers/ofString)))))

(defn- observe-root! [owner options]
  (let [system (:system owner)
        node (:xtdb/connectable system)
        token (xtdb/current-submission-policy-token node)
        {:keys [admission initializer source-id]} options
        checked (induction/check-mapped-initialization! admission initializer)
        {:keys [root observation] :as activated} (policy/activated-policy-root node admission token)
        descriptor (:descriptor root)
        establishment (manifest/check-retained-establishment! node source-id descriptor)
        installation (get-in owner [:installation :initialization-root])
        fields [:catalog-fingerprint :case-fingerprint :initialization-fingerprint]
        durable (snapshot node)]
    (is (deployment/reference-installation-matches? initializer source-id checked (:installation owner)))
    (let [config (get system host/config-key)
          mapped (:mapped-writer-policy config)
          server (get-in owner [:assembly :operation-acquisition-assembly :execution-assembly :server])]
      (is (identical? (:principal-fn options) (:principal-fn server)))
      (is (identical? (:authorize-request? options) (get-in config [:assembled-operations :authorize-request?])))
      (is (identical? admission (:admission mapped)))
      (is (identical? (:observe! options) (:observe! mapped)))
      (is (= initializer (:initializer mapped))))
    (is (some? token))
    (is (identical? admission (:gesso.live.outbox.host/mapped-admission system)))
    (is (identical? token (:gesso.live.outbox.host/mapped-policy-token system)))
    (is (= :open (:phase (xtdb/owned-submission-policy-state node token))))
    (is (= initializer (:initializer root)))
    (is (= source-id (:source-id observation)))
    (is (= (select-keys checked fields) (select-keys observation fields)))
    (is (= observation (select-keys installation (keys observation))))
    (is (= :matched (:manifest-envelope observation) (:initialization-envelope observation)))
    (is (= (:manifest-tx-id observation) (:manifest-tx-id establishment)))
    (is (= #{(initialization/marker source-id checked)}
           (set (map #(dissoc % :xt/system-from) (get durable "gesso_initializations")))))
    (is (= #{(:manifest-row establishment)} (get durable "gesso_publication_manifests")))
    (doseq [id [(:manifest-tx-id observation) (:initialization-tx-id observation)]]
      (is (= 1 (count (filter #(and (= id (:xt/id %)) (true? (:committed %))) (:ledger durable))))))
    (is (< (:manifest-tx-id observation) (:initialization-tx-id observation)))
    (is (= 200 (page-status! system)))
    {:node node :token token :activated activated :durable durable}))

(defn- expected-schema-ops []
  ;; Independently fix the model columns for this Claim fixture, retaining
  ;; the public infrastructure schema contract.
  (let [tables (into (schema/infrastructure-table-columns)
                     {"memberships" ["_id" "active" "created_at" "revision" "updated_at"]
                      "request_assignments" ["_id" "created_at" "helper" "request$location_id"
                                             "request_id" "revision" "updated_at"]
                      "requests" ["_id" "created_at" "request$location_id" "revision"
                                  "status" "updated_at"]})]
    (mapv (fn [[table columns]]
            [(str "CREATE TABLE \"public\".\"" table "\" ("
                  (str/join ", " (map #(str "\"" % "\"") columns)) ")")])
          tables)))

(defn- check-first-submissions! [options checked initial events]
  (let [{:keys [source-id initializer]} options
        {:keys [root observation]} (:activated initial)
        calls (filterv #(= :invoked (:phase %)) events)
        returned (into {} (map (juxt :call-id :tx-result))
                       (filter #(= :returned (:phase %)) events))
        ids (mapv #(-> (get returned (:call-id %)) xtdb/tx-consistency :tx-id) calls)
        schema-id (first ids)]
    (is (= 3 (count calls) (count returned)))
    (is (= (expected-schema-ops) (:tx-ops (first calls))))
    (is (= 1 (count (filter #(and (= schema-id (:xt/id %)) (true? (:committed %)))
                            (get-in initial [:durable :ledger])))))
    (is (and (integer? schema-id) (< schema-id (:manifest-tx-id observation))))
    (is (= [["ASSERT 0 = (SELECT COUNT(*) FROM gesso_publication_manifests WHERE _id = ?)" source-id]
            ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_live_outbox WHERE gesso$live$outbox$source_id = ?)" source-id]
            [:put-docs :gesso_publication_manifests
             {:xt/id source-id :profile-version 1 :descriptor (:descriptor root)}]]
           (:tx-ops (second calls))))
    (is (= (initialization/transaction source-id initializer (:tables checked) checked)
           (:tx-ops (nth calls 2 nil))))
    (is (= [(:manifest-tx-id observation) (:initialization-tx-id observation)]
           (subvec ids 1)))))

(defn- exercise! [options invocations]
  (let [{:keys [admission initializer]} options
        changed (assoc-in initializer [0 2 :created-at] "different-root")
        checked (induction/check-mapped-initialization! admission initializer)
        alternative (induction/check-mapped-initialization! admission changed)
        first-start (xtdb/capture-tx-api-calls! #(boot/start! options))]
    (when (= :threw (:outcome first-start)) (throw (:error first-start)))
    (let [owner (:result first-start)
          initial (try
                    (let [initial (observe-root! owner options)]
                      (check-first-submissions! options checked initial (:events first-start))
                      initial)
                    (finally (boot/stop! owner)))
          retired (:system owner)]
      (is (nil? (xtdb/current-submission-policy-token (:node initial))))
      (is (nil? (policy/activated-policy-root (:node initial) admission (:token initial))))
      (is (= :stopped (:status (lifecycle/status (get retired managed/handle-key)))))
      (is (= 503 (:status ((:biff.ring/handler retired) {:request-method :get :uri "/claim-observer"}))))
      ;; This is a genuinely admissible alternative abstract Init, not a
      ;; malformed candidate or a substituted diagnostic report.
      (is (= (:state checked) (:state alternative)))
      (is (not= (:initialization-fingerprint checked) (:initialization-fingerprint alternative)))
      (let [built (atom [])
            original policy/build-policy!
            failure (with-redefs [policy/build-policy!
                                  (fn [node config infrastructure]
                                    (let [p (original node config infrastructure)]
                                      (swap! built conj [node config]) p))]
                      (xtdb/capture-tx-api-calls! #(boot/start! (assoc options :initializer changed))))]
        (when (= :returned (:outcome failure)) (boot/stop! (:result failure)))
        (is (= :threw (:outcome failure)))
        (is (= :gesso.live.outbox/checked-startup-failed (:error/type (ex-data (:error failure)))))
        (is (= :drained (:rollback/status (ex-data (:error failure)))))
        (is (= :initialization-evidence-mismatch (:reason (ex-data (ex-cause (:error failure))))))
        (is (empty? (:events failure)))
        (is (= 1 (count @built)))
        (is (= changed (get-in @built [0 1 :initializer])))
        (is (identical? admission (get-in @built [0 1 :admission])))
        (is (nil? (xtdb/current-submission-policy-token (ffirst @built)))))
      (let [reopen (xtdb/capture-tx-api-calls! #(boot/start! options))]
        (when (= :threw (:outcome reopen)) (throw (:error reopen)))
        (let [successor (:result reopen)]
          (try
            (is (empty? (:events reopen)))
            (let [current (observe-root! successor options)]
              (is (not (identical? (:node initial) (:node current))))
              (is (not (identical? (:token initial) (:token current))))
              (is (= (:activated initial) (:activated current)))
              (is (= (:durable initial) (:durable current)))
              (is (empty? @invocations)))
            (finally (boot/stop! successor))))))))

(deftest claim-owned-startup-binds-initializer-to-retained-root
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options _winner _before invocations & _] (exercise! options invocations))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
