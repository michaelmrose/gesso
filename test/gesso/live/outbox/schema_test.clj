(ns gesso.live.outbox.schema-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.schema :as schema]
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
