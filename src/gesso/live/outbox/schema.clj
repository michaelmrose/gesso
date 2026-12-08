(ns gesso.live.outbox.schema
  "XTDB 2.2.1 declaration of the Live outbox's physical columns.
   Declare before the first guarded write or discovery read, at the host's
   schema-initialization boundary. This is not seed or migration evidence."
  (:require [clojure.string :as str]
            [gesso.live.consistency.xtdb :as xtdb]))

(def ^:private columns
  ;; Every field written by intent construction, acquisition and acknowledgment.
  ;; Temporal system columns are supplied by XTDB, not declared here.
  ["_id"
   "gesso$live$outbox$type" "gesso$live$outbox$version"
   "gesso$live$outbox$status" "gesso$live$outbox$source_id"
   "gesso$live$outbox$operation" "gesso$live$outbox$purpose"
   "gesso$live$outbox$topic" "gesso$live$outbox$subject_id"
   "gesso$live$outbox$change_kind" "gesso$live$outbox$command_id"
   "gesso$live$outbox$lease_id" "gesso$live$outbox$lease_owner"
   "gesso$live$outbox$lease_until"
   "gesso$live$outbox$dispatch_receipt_id" "gesso$live$outbox$dispatch_adapter"])

(defn declaration-ops
  "Pure, fixed SQL declaration. No caller-supplied identifiers or dummy rows."
  []
  [[(str "CREATE TABLE gesso_live_outbox (" (str/join ", " columns) ")")]])

(defn declare!
  "Execute the schema declaration through the normal XTDB adapter, waiting
   for its indexed result. Invoke explicitly before installing an admitted
   writer policy; this function does not bypass an installed policy."
  [node]
  (xtdb/execute-tx! node (declaration-ops)))
