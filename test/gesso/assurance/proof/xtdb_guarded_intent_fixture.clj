(ns gesso.assurance.proof.xtdb-guarded-intent-fixture
  "Prepare the opt-in guarded intent schema before any gateway observation."
  (:require [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.proof.xtdb-gateway-atomic-write-intent :as intent]
            [gesso.live.outbox.schema :as schema]))

(defn with-proving-application!
  "Use the original physical Reservation application. Declare the generated
   intent table before invoking the test callback, with no audit seed rows.
   The original gateway still owns all intent writes and their assertions."
  [f]
  (physical/with-proving-application!
   (fn [app]
     (schema/ensure-owned-schema!
      (:node app)
      {intent/intent-table ["_id" "revision" "created_at" "updated_at"
                            "intent_kind" "application_command_count"
                            "intent_scope"]})
     (f app))))
