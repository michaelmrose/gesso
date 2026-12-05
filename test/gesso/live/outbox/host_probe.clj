(ns gesso.live.outbox.host-probe
  "Trusted test instrumentation at the actual pre-traffic invocation. Not a
   host configuration option or an independent qualification mechanism."
  (:require [gesso.live.outbox.host :as host]))

(defn start-observed! [start assembly handler config startup-checks observe!]
  (let [selected (:pre-traffic-check! config)
        invoke @#'host/invoke-pre-traffic-check!]
    (with-redefs-fn
      {#'host/invoke-pre-traffic-check!
       (fn [check! system]
         (if (identical? selected check!)
           (observe! system #(invoke check! %))
           (invoke check! system)))}
      #(apply start assembly handler config startup-checks))))
