(ns gesso.assurance.reference-claim-temporal-boundary-test
  "Physical readback characterization, not an admitted Claim trajectory.
   Raw writes deliberately bypass managed writer policy."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-recovery-invariant :as invariant]
            [xtdb.api :as xt]
            [xtdb.node :as xtn])
  (:import [java.time Clock Instant ZoneOffset]))

(deftest pinned-claim-shaped-rows-at-intervening-valid-time-boundary
  (let [t (Instant/parse "2026-01-01T00:00:00Z")
        at #(.plusSeconds t %)
        start (at 5)
        end (at 6)
        before (.minusMillis start 1)
        open {:xt/id "r1" :status :open :revision 0}
        claimed (assoc open :status :claimed :revision 1)
        assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"}
        replacement (assoc assignment :helper "helper-2")
        memberships [{:xt/id "helper-1" :active true}
                     {:xt/id "helper-2" :active true}]
        tables #{:requests :request_assignments :memberships}
        put (fn [table doc]
              [:put-docs {:into table :valid-from start :valid-to end} doc])
        expected (fn [request assignment]
                   {:requests {"r1" request}
                    :request_assignments (if assignment {"primary-r1" assignment} {})
                    :memberships (into {} (map (juxt :xt/id identity)) memberships)})]
    (with-open [node (xtn/start-node {:log [:in-memory {:instant-src (Clock/fixed t ZoneOffset/UTC)}]})]
      (let [basis! (fn [] {:snapshot-token (#'invariant/snapshot-token! (xt/q node "SHOW SNAPSHOT_TOKEN"))
                           :current-time start})
            read! (fn [basis system valid]
                    (#'invariant/read-physical-visible! node basis tables system valid))]
        (xt/execute-tx node [["CREATE TABLE requests (_id, status, revision)"]
                             ["CREATE TABLE request_assignments (_id, request_id, helper)"]
                             ["CREATE TABLE memberships (_id, active)"]]
                       {:system-time (at -1)})
        (xt/execute-tx node [[:put-docs :requests open]
                             (into [:put-docs :memberships] memberships)] {:system-time t})
        (xt/execute-tx node [(put :requests claimed) (put :request_assignments assignment)]
                       {:system-time (at 1)})
        (let [pinned (basis!)]
          (is (= (expected open nil) (read! pinned (at 1) before)))
          (is (= (expected claimed assignment) (read! pinned (at 1) start)))
          (is (= (expected open nil) (read! pinned (at 1) end)))
          ;; An authoritative provider write occurs exactly at the valid-time
          ;; boundary, altering only the selected assignment's helper.
          (let [tx (xt/execute-tx node [(put :request_assignments replacement)] {:system-time start})
                fresh (basis!)
                ledger ["SELECT _id FROM xt.txs WHERE _id = ?" (:tx-id tx)]]
            (is (not= (:snapshot-token pinned) (:snapshot-token fresh)))
            (is (nil? (#'invariant/confirm-basis! node pinned)))
            (is (empty? (xt/q node ledger pinned)))
            (is (= [{:xt/id (:tx-id tx)}] (xt/q node ledger fresh)))
            (doseq [[valid rows] [[before (expected open nil)]
                                  [start (expected claimed assignment)]
                                  [end (expected open nil)]]]
              (is (= rows (read! pinned (at 1) valid)))
              (is (= rows (read! fresh (at 1) valid))))
            (is (= (expected open nil) (read! fresh start before)))
            (is (= (expected claimed replacement) (read! fresh start start)))
            (is (= (expected claimed replacement) (read! fresh start (.minusMillis end 1))))
            (is (= (expected open nil) (read! fresh start end)))))))))
