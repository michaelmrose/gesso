(ns gesso.live.outbox.activation
  "Owner-local admission fence shared by the installed host and its worker.
   Neither portable diagnostics nor copied decisions can open this fence."
  (:require [gesso.live.consistency.xtdb :as xtdb]))

(defn- generation-open? [generation]
  (or (nil? generation)
      (let [{:keys [node token]} generation]
        (and (some? node) (some? token)
             (= :open (:phase (xtdb/owned-submission-policy-state node token)))))))

(defn new-owner
  "Create a one-use activation owner. Only the host retains the transition
   functions. A mapped host supplies its exact installed node/token; nil is
   reserved for hosts without a mapped writer. Loss of that generation is
   terminal. Phase reads admit new calls/cycles, not leases on every later
   physical effect: already-entered work retains normal cooperative drain."
  []
  (let [state (atom {:phase :starting})]
    {:phase (fn []
              (locking state
                (let [{:keys [phase generation]} @state]
                  (if (and (= :open phase) (not (generation-open? generation)))
                    (do (reset! state {:phase :retired}) :retired)
                    phase))))
     :activate! (fn [generation]
                  (locking state
                    (when-not (and (= :starting (:phase @state))
                                   (generation-open? generation))
                      (throw (ex-info "Host activation not admitted."
                                      {:error/type :gesso.live.outbox/invalid-host
                                       :reason :activation-generation-not-current})))
                    (reset! state {:phase :open :generation generation})
                    true))
     :retire! (fn []
                (locking state
                  (reset! state {:phase :retired})
                  nil))}))
