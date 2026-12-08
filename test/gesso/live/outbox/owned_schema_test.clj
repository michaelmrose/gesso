(ns gesso.live.outbox.owned-schema-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.host-test :as fixture]
            [gesso.live.outbox.schema :as schema]
            [gesso.live.application-preflight.fixture :as application]
            [gesso.model.descriptor-schema-test :as descriptor-fixture]
            [gesso.model.tx :as model-tx]
            [gesso.model.inductive-plan :as inductive]
            [gesso.model.mapped-schema :as mapped]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]))

(deftest owned-schema-before-host-writer-and-traffic
  (#'fixture/setup
   (fn [assembly handler]
     (let [observations (atom [])
           config (assoc (#'fixture/config)
                         :owned-submission-policy-factory!
                         (fn [node _]
                           (swap! observations conj (xt/q node "SELECT * FROM gesso_commands"))
                           (constantly false))
                         :pre-traffic-check! (fn [_] true))
           system (host/start! assembly handler config)]
       (try
         (is (= [[]] @observations))
         (is (= 200 (:status ((:biff.ring/handler system) {:uri "/"}))))
         (is (= [] (xt/q (:xtdb/connectable system) "SELECT * FROM gesso_publication_manifests")))
         (finally (host/stop! system)))))))

(deftest registered-mapped-schema-and-restart
  (let [source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admission (inductive/build-inductive-mapped-admission! source)
        seed [[:put-docs :requests {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0"
                                    :request/location-id "l1"}]
              [:put-docs :memberships {:xt/id "helper-1" :active true :revision 0 :created-at "t0" :updated-at "t0"}
               {:xt/id "helper-2" :active true :revision 0 :created-at "t0" :updated-at "t0"}]]
        columns (inductive/mapped-table-columns! admission seed)]
    (is (= (mapped/table-columns! (assoc source :catalog (get-in source [:inductive-source :catalog])) seed) columns))
    (is (thrown? clojure.lang.ExceptionInfo (inductive/mapped-table-columns! (constantly true) seed)))
    (application/with-temp-dir
      (fn [root]
        (let [config {:log [:local {:path (str root "/log")}]
                      :storage [:local {:path (str root "/storage")}]}
              before (with-open [node (xtn/start-node config)]
                       (schema/ensure-owned-schema! node columns)
                       (is (= [] (xt/q node "SELECT helper, updated_at FROM request_assignments")))
                       (is (= [] (xt/q node "SELECT * FROM gesso_commands")))
                       (xtdb/execute-tx! node seed)
                       (:latest-submitted-msg-ids (xtdb/status node)))]
          (with-open [node (xtn/start-node config)]
            (schema/ensure-owned-schema! node columns)
            (is (= before (:latest-submitted-msg-ids (xtdb/status node))))
            (is (= "r1" (:xt/id (first (xt/q node "SELECT * FROM requests")))))))))))

(deftest incomplete-existing-schema-refuses-before-writing
  (with-open [node (xtn/start-node {})]
    (xtdb/execute-tx! node [["CREATE TABLE gesso_commands (_id)"]])
    (let [before (:latest-submitted-msg-ids (xtdb/status node))
          problem (try (schema/ensure-owned-schema! node {}) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :existing-schema-incomplete (:reason problem)))
      (is (= "gesso_commands" (:table problem)))
      (is (= before (:latest-submitted-msg-ids (xtdb/status node)))))))

(deftest invalid-schema-cannot-replace-infrastructure-or-inject-sql
  (with-open [node (xtn/start-node {})]
    (let [before (:latest-submitted-msg-ids (xtdb/status node))]
      (doseq [columns [{:gesso_commands ["_id"]}
                       {:probe ["_id" "bad\"column"]}
                       {:foreign/probe ["_id"]}
                       {:probe ["name"]}]]
        (is (= :invalid-owned-model-schema
               (try (schema/ensure-owned-schema! node columns) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
      (is (= before (:latest-submitted-msg-ids (xtdb/status node)))))))

(deftest conventional-model-schema-before-admission
  (#'fixture/setup
   (fn [assembly handler]
     (let [descriptor @#'descriptor-fixture/descriptor
           doc @#'descriptor-fixture/doc
           observed (atom [])
           config (assoc (#'fixture/config)
                         :model-descriptors [descriptor]
                         :owned-submission-policy-factory!
                         (fn [node _]
                           (swap! observed conj
                                  (xt/q node "SELECT widget$note, widget$private FROM widget_item"))
                           (constantly false))
                         :pre-traffic-check! (constantly true))
           system (host/start! assembly handler config)]
       (try
         (is (= [[]] @observed))
         (is (= 200 (:status ((:biff.ring/handler system) {:uri "/"}))))
         (is (= [] (xt/q (:xtdb/connectable system) "SELECT * FROM widget_item")))
         (finally (host/stop! system)))
       (let [system (host/start! assembly handler
                                 (assoc (#'fixture/config) :model-descriptors [descriptor]))]
         (try
           (let [node (:xtdb/connectable system)]
             (xtdb/execute-tx! node [(model-tx/format-assertion
                                      (model-tx/assert-document-absent :widget-item "w1"))
                                     [:put-docs :widget-item doc]])
             (is (= [doc] (xt/q node "SELECT * FROM widget_item"))))
           (finally (host/stop! system))))))))

(deftest invalid-conventional-schema-refuses-before-node-acquisition
  (#'fixture/setup
   (fn [assembly handler]
     (let [descriptor @#'descriptor-fixture/descriptor
           calls (atom 0)]
       (with-redefs [xtn/start-node (fn [& _] (swap! calls inc)
                                     (throw (AssertionError. "unexpected node acquisition")))]
         (doseq [changes [{:model-descriptors []}
                          {:model-descriptors [descriptor descriptor]}
                          {:model-descriptors [(assoc descriptor :entity-type :gesso_commands)]}
                          {:model-descriptors [(dissoc descriptor :identity)]}
                          {:model-descriptors [descriptor] :mapped-writer-policy {}}]]
           (is (thrown? clojure.lang.ExceptionInfo
                        (host/start! assembly handler (merge (#'fixture/config) changes)))))
         (is (zero? @calls)))))))
