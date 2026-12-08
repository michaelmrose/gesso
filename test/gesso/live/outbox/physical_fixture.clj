(ns gesso.live.outbox.physical-fixture
  "Explicit schema preparation for physical outbox tests. Keep raw nodes
   for schema, provider-history and initialization tests."
  (:require [gesso.live.outbox.schema :as schema]
            [xtdb.node :as xtn]))

(defn start-outbox-node!
  "Acquire a fresh node with only the outbox table declared. No seed rows,
   implicit schema on writes or changes to the production writer policy.
   The caller owns the returned node and must close it."
  []
  (let [node (xtn/start-node {})]
    (try
      (schema/declare! node)
      node
      (catch Throwable failure
        (try
          (.close ^java.lang.AutoCloseable node)
          (catch Throwable close-error
            (.addSuppressed failure close-error)))
        (throw failure)))))
