(ns gesso.live.outbox.physical-fixture
  "Explicit schema preparation for physical outbox tests. Keep raw nodes
   for schema, provider-history and initialization tests."
  (:require [gesso.live.outbox.schema :as schema]
            [xtdb.node :as xtn]))

(defn- start-prepared-node!
  [prepare!]
  (let [node (xtn/start-node {})]
    (try
      (prepare! node)
      node
      (catch Throwable failure
        (try
          (.close ^java.lang.AutoCloseable node)
          (catch Throwable close-error
            (.addSuppressed failure close-error)))
        (throw failure)))))

(defn start-outbox-node!
  "Acquire a fresh node with only the outbox table declared. No seed rows,
   implicit schema on writes or changes to the production writer policy.
   The caller owns the returned node and must close it."
  []
  (start-prepared-node! schema/declare!))

(defn start-model-node!
  "Acquire a fresh node with framework tables and explicitly declared
   fixture model columns, using the production owned-schema boundary.
   The caller owns the returned node and must close it."
  [model-columns]
  (start-prepared-node! #(schema/ensure-owned-schema! % model-columns)))

(defn start-inductive-claim-node!
  "Prepare the v1252 Claim model used by the physical induction and
   diagnostic correspondence fixtures, including the interference table.
   No domain rows are seeded; observations begin after schema preparation."
  []
  (start-model-node!
    {:requests ["_id" "request$status" "request$version"
                "request$score" "request$note"]
     :unrelated ["_id"]}))

(defn start-controlled-document-node!
  "Declare the document model shared by the controlled frame and write
   accounting probes, including their deliberate interference fields.
   The caller owns the node; no documents are seeded."
  []
  (start-model-node!
    {:document ["_id" "doc$rev" "doc$created" "doc$updated" "doc$value"
                "doc$locked" "doc$free" "doc$more" "doc$fixed"
                "doc$lock" "doc$secret" "doc$new"]}))

(def request-status-descriptor
  "Conventional request model used by the trusted HTTP/outbox fixtures.
   Host startup declares its schema before serving the initial empty view."
  {:entity-type :requests
   :identity {:graph-key :request/id}
   :version {:revision-key :revision :created-at-key :created-at
             :updated-at-key :updated-at}
   :document-schema [:map [:xt/id :string] [:status :keyword]
                     [:revision {:optional true} :int]
                     [:created-at {:optional true} :string]
                     [:updated-at {:optional true} :string]]})

(defn start-optimistic-claim-node!
  "Prepare the request and membership schemas for the resolved-operation
   settlement and correspondence probes before any command-record read.
   No domain or command records are seeded."
  []
  (start-model-node!
    {:requests ["_id" "revision" "created_at" "updated_at" "owner"]
     :memberships ["_id" "revision" "created_at" "updated_at" "active"]}))
