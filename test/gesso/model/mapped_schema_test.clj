(ns gesso.model.mapped-schema-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as model]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.schema :as infrastructure]
            [gesso.model.mapped-schema :as schema]
            [gesso.model.tx :as tx]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]))

(def ^:private source
  {:catalog (model/catalog) :target-map model/target-map
   :document-effects model/document-effects
   :residual-assertion-derivations (model/residual-assertion-derivations)
   :publication-derivations (model/publication-derivations)
   :auxiliary-tables #{:gesso_live_outbox}})

(def ^:private request
  {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
   :request/location-id "l1"})
(defn- member [id]
  {:xt/id id :active true :revision 0 :created-at "t0" :updated-at "t0"})
(def ^:private seed
  [[:put-docs :requests request]
   [:put-docs :memberships (member "helper-1") (member "helper-2")]])

(deftest derive-claim-physical-columns-from-original-model
  (let [expected {:memberships ["_id" "active" "created_at" "revision" "updated_at"]
                  :requests ["_id" "created_at" "request$location_id" "revision" "status" "updated_at"]
                  :request_assignments ["_id" "created_at" "helper" "request$location_id" "request_id" "revision" "updated_at"]}
        columns (schema/table-columns! source seed)]
    (is (= expected columns))
    (is (= (schema/declaration-ops source seed)
           (schema/declaration-ops (update-in source [:catalog :operations] #(vec (reverse %)))
                                   (vec (reverse seed)))))
    (is (= 3 (count (schema/declaration-ops source seed))))
    (is (not (contains? columns :gesso_commands)))
    (is (not (contains? (schema/table-columns! source []) :gesso_live_outbox)))
    (is (some #{"helper"} (get (schema/table-columns! source []) :request_assignments)))))

(deftest declared-columns-support-actual-empty-guards-and-seed
  (with-open [node (xtn/start-node {})]
    (infrastructure/declare-infrastructure! node)
    (is (integer? (get-in (schema/declare! node source seed) [:consistency :tx-id])))
    (is (= [] (xt/q node "SELECT helper, request$location_id, updated_at FROM request_assignments")))
    (is (= [] (xt/q node "SELECT active, revision, updated_at FROM memberships")))
    (xtdb/execute-tx! node (into [(tx/format-assertion (tx/assert-document-absent :request_assignments "primary-r1"))] seed))
    (is (= [request] (xt/q node "SELECT * FROM requests")))
    (is (= #{(member "helper-1") (member "helper-2")} (set (xt/q node "SELECT * FROM memberships"))))
    (is (= [] (xt/q node "SELECT * FROM request_assignments")))
    (schema/declare! node source seed)
    (is (= [request] (xt/q node "SELECT * FROM requests")))))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest refuse-incomplete-or-unsafe-mappings
  (is (= :invalid-model-catalog (reason #(schema/table-columns! (assoc source :document-effects {}) seed))))
  (is (= :invalid-model-catalog (reason #(schema/table-columns! (update source :auxiliary-tables conj :unknown_table) seed))))
  (is (= :undeclared-model-table (reason #(schema/table-columns! source (conj seed [:put-docs :unknown {:xt/id "x"}])))))
  (is (= :invalid-seed (reason #(schema/table-columns! source [[:delete-docs :requests "r1"]]))))
  (is (= :invalid-model-field (reason #(schema/table-columns! source (assoc-in seed [0 2 :_id] "wrong")))))
  (is (= :invalid-model-table (reason #(schema/table-columns! (assoc-in source [:target-map :membership/one 1] :gesso_live_outbox) seed))))
  (is (= :invalid-publication-target
         (reason #(schema/table-columns! (assoc-in source [:publication-derivations (model/alternative-id "helper-1" :accept) :contributions 0 :target] [:document :unknown "r1"]) seed)))))
