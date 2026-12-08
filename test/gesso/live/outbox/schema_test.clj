(ns gesso.live.outbox.schema-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.schema :as schema]
            [gesso.live.outbox.initialization :as init]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.model.command-resolution :as resolution]
            [gesso.choreo.identity :as identity]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]))

(deftest schema-declaration-preserves-guarded-intent-insertion
  (with-open [node (xtn/start-node {})]
    (let [id (random-uuid)
          prepared (outbox/prepare!
                    {:intent-ids [id] :source-id "schema-test"
                     :operation :request/claim :purpose :gesso.live/refresh}
                    [{:topic :request :id "r1" :change/kind :updated}])
          ops (conj (:guard-ops prepared) (:tx-op prepared))
          rows #(xt/q node "SELECT * FROM gesso_live_outbox")
          result (schema/declare! node)]
      (is (integer? (get-in result [:consistency :tx-id])))
      (is (= [] (rows)))
      ;; Even columns not yet populated by a lease or acknowledgment must
      ;; resolve on an empty table. A nonexistent column would throw.
      (is (= [] (xt/q node (str "SELECT gesso$live$outbox$lease_until, "
                                "gesso$live$outbox$dispatch_receipt_id, "
                                "gesso$live$outbox$dispatch_adapter FROM gesso_live_outbox"))))
      (xtdb/execute-tx! node ops)
      (let [before (rows)
            capture (xtdb/capture-tx-api-calls!
                     (fn []
                       (try (xtdb/execute-tx! node ops)
                            (catch xtdb.api.error.Conflict e
                              (is (= :xtdb/assert-failed (:xtdb.error/code (ex-data e))))))))
            failed (first (filter #(= :threw (:phase %)) (:events capture)))
            anomaly (get-in capture [:xtdb-anomalies (:call-id failed)])]
        (is (= (:intents prepared) before))
        (is (= :returned (:outcome capture)))
        (is (= "xtdb.api.error.Conflict" (:exception-class failed)))
        (is (= :xtdb/assert-failed (:code anomaly)))
        (is (= :cognitect.anomalies/conflict (:category anomaly)))
        (is (= 0 (:failed-operation-index anomaly)))
        (is (integer? (get-in anomaly [:transaction-key :tx-id])))
        (is (= before (rows)))
        (schema/declare! node)
        (is (= before (rows)))))))

(deftest infrastructure-declaration-supports-empty-guards-and-initialization
  (with-open [node (xtn/start-node {})]
    (let [checked (zipmap [:catalog-fingerprint :case-fingerprint :initialization-fingerprint]
                          (repeat (str "sha256:" (apply str (repeat 64 "a")))))
          source "schema-infrastructure"
          binding {:command-id (identity/command-id "command-1")
                   :principal (identity/principal "principal-1")
                   :operation :request/claim :arguments {}}
          slot (resolution/principal-operation-slot-assertion binding)
          record (resolution/command-record binding {:status :claimed} "t1")
          queries ["SELECT gesso$live$outbox$source_id FROM gesso_live_outbox"
                   "SELECT gesso$command$binding, gesso$command$status FROM gesso_commands"
                   "SELECT profile_version, catalog_fingerprint, case_fingerprint, initialization_fingerprint FROM gesso_initializations"
                   "SELECT profile_version, descriptor FROM gesso_publication_manifests"
                   "SELECT envelope_profile, envelope_fingerprint, poststate_fingerprint FROM gesso_transition_evidence"]]
      (is (= 5 (count (schema/infrastructure-declaration-ops))))
      (is (integer? (get-in (schema/declare-infrastructure! node) [:consistency :tx-id])))
      (doseq [query queries] (is (= [] (xt/q node query)) query))
      (is (false? (init/initialized? node source checked)))
      (is (nil? (manifest/require-compatible! node source "descriptor")))
      (let [observed (init/initialize-and-readback! node source [] #{} checked)]
        (is (integer? (:receipt-tx-id observed)))
        (is (= {} (:document-rows observed)))
        (is (= [] (:journal-rows observed))))
      (is (true? (init/initialized? node source checked)))
      (xtdb/execute-tx! node [slot [:put-docs resolution/command-entity-type record]])
      (is (= [record] (xt/q node "SELECT * FROM gesso_commands")))
      (is (= :xtdb/assert-failed
             (try (xtdb/execute-tx! node [slot]) nil
                  (catch xtdb.api.error.Conflict e (:xtdb.error/code (ex-data e))))))
      (schema/declare-infrastructure! node)
      (is (= [record] (xt/q node "SELECT * FROM gesso_commands")))
      (is (= [(init/marker source checked)] (xt/q node "SELECT * FROM gesso_initializations")))
      (is (nil? (manifest/require-compatible! node source "descriptor")))
      (is (= :publication-manifest-mismatch
             (try (manifest/require-compatible! node source "different") nil
                  (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))))

(deftest infrastructure-declaration-does-not-bypass-submission-policy
  (with-open [node (xtn/start-node {})]
    (let [seen (atom [])
          before (:latest-submitted-msg-ids (xt/status node))
          release (xtdb/register-submission-policy!
                   node (fn [envelope] (swap! seen conj envelope) false))]
      (try
        (is (= :submission-policy-refused
               (try (schema/declare-infrastructure! node) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
        (is (= [(schema/infrastructure-declaration-ops)] (mapv :tx-ops @seen)))
        (is (= [:execute-tx] (mapv :api @seen)))
        (is (= before (:latest-submitted-msg-ids (xt/status node))))
        (finally (release))))))
