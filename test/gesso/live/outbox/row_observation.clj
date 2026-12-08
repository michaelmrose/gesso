(ns gesso.live.outbox.row-observation
  "Shared physical outbox test observation; never a write or settlement."
  (:require [xtdb.api :as xt]))

(defn row [node id]
  ;; XTDB 2.2.0-beta1 may invalidate a prepared SELECT * plan when a
  ;; concurrent acknowledgment adds receipt fields. Retry only the typed
  ;; read-plan conflict; never retry a transaction or fabricate a row.
  (loop [remaining 8]
    (let [attempt (try {:rows (xt/q node ["SELECT * FROM gesso_live_outbox WHERE _id = ?" id])}
                       (catch xtdb.api.error.Conflict e {:error e}))]
      (if-let [error (:error attempt)]
        (if (and (pos? remaining)
                 (= :prepared-query-out-of-date (:xtdb.error/code (ex-data error))))
          (do (Thread/sleep 30) (recur (dec remaining)))
          (throw error))
        (first (:rows attempt))))))
