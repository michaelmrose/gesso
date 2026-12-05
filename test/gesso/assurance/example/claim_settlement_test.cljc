(ns gesso.assurance.example.claim-settlement-test
  (:require [gesso.assurance.example.claim-settlement :as selected]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.choreo.identity :as identity]
            [gesso.live.progression :as progression]
            #?(:clj [clojure.test :refer [deftest is]]
               :cljs [cljs.test :refer-macros [deftest is]])))

(deftest selected-settlement-shape-and-correlation
  (let [command (protocol/command {:operation selected/operation :arguments selected/arguments
                                   :command-id (identity/command-id "claim")
                                   :execution-id (identity/execution-id "attempt")})
        basis {:gesso.live.consistency.xtdb/type :gesso.live.consistency.xtdb/basis
               :gesso.live.consistency.xtdb/version 1 :database "xtdb"
               :tx-id "9223372036854775807" :snapshot-token "opaque-token"}
        settlement (protocol/settlement {:command-id (:command-id command) :execution-id (:execution-id command)
                                         :resolution :confirmed :outcome :request/claimed
                                         :authoritative (protocol/authoritative {:basis basis :presence :present
                                                                                 :projection {:status :claimed :helper "helper-1"}})})]
    (is (selected/accepts? command settlement))
    (is (= (progression/requirement basis) (selected/refresh-requirement command settlement)))
    (is (selected/accepts? command (protocol/wire->settlement (protocol/settlement->wire settlement))))
    (doseq [resolution [:confirmed :reconciled :already-incorporated]]
      (is (selected/accepts? command (assoc settlement :resolution resolution))))
    (is (selected/accepts? command (assoc settlement :resolution :rejected :outcome :request/not-claimable)))
    (doseq [bad [(assoc settlement :resolution :failed)
                 (assoc settlement :outcome :request/not-claimable)
                 (assoc settlement :execution-id (identity/execution-id "foreign"))
                 (assoc settlement :command-id (identity/command-id "foreign"))
                 (dissoc settlement :authoritative)
                 (assoc-in settlement [:authoritative :presence] :absent)
                 (assoc-in settlement [:authoritative :projection] {:status :claimed})
                 (assoc-in settlement [:authoritative :projection] {:status :claimed :helper "foreign"})
                 (assoc-in settlement [:authoritative :projection] {:status :open :helper "helper-1"})
                 (assoc-in settlement [:authoritative :projection :extra] true)
                 (assoc-in settlement [:authoritative :basis :tx-id] 42)
                 (assoc-in settlement [:authoritative :basis :tx-id] "01")
                 (assoc-in settlement [:authoritative :basis :database] "foreign")
                 (assoc-in settlement [:authoritative :basis :snapshot-token] "")]]
      (is (not (selected/accepts? command bad)))
      (is (nil? (selected/refresh-requirement command bad))))
    (is (not (selected/accepts? (assoc command :arguments {:request-id "r2"}) settlement)))
    (is (selected/projection? {:status :open}))
    (is (selected/projection? {:status :open :helper nil}))))
