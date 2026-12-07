(ns gesso.assurance.operational-external-writer-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-external-writer :as external]
            [gesso.assurance.operational-database-owner :as owner]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.live.outbox.host :as host])
  (:import [java.net InetAddress ServerSocket]))

(deftest external-readiness-requires-original-owner-and-host-evidence
  (let [assessment {:requirements (requirements/describe!)}
        verdict {:scope :release-scope/operational :assessment assessment
                 :workspace-custody :independently-qualified :qualified-duties #{}}
        qualify #(-> (#'admission/qualify-operational-candidate! % {}) :prepared-writer-premises)]
    (is (external/original-duty? assessment))
    (with-redefs-fn {#'admission/qualify-operational! (constantly verdict)
                     #'run/managed-execution-matched? (constantly true)
                     #'admission/original-claim-deployment-matched? (constantly true)
                     #'admission/original-host-lifecycle-matched? (constantly true)
                     #'admission/original-claim-writers-matched? (constantly false)
                     #'owner/prepared? (constantly true)
                     #'external/prepared? (constantly true)}
      (fn []
        (is (= #{owner/duty external/duty} (qualify assessment)))
        (is (= #{} (:qualified-duties (#'admission/qualify-operational-candidate! assessment {}))))
        (doseq [bad [(update-in assessment [:requirements :writer-premises] dissoc external/premise)
                     (assoc-in assessment [:requirements :writer-premises external/premise :dependencies] #{})
                     (update-in assessment [:requirements :required-evidence] disj external/duty)
                     (update-in assessment [:requirements :required-evidence] disj owner/duty)
                     (update-in assessment [:requirements :writer-premises] dissoc owner/premise)]]
          (is (not (contains? (qualify bad) external/duty))))
        (doseq [v [#'admission/original-host-lifecycle-matched? #'admission/original-claim-deployment-matched?
                   #'external/prepared? #'run/managed-execution-matched?]]
          (with-redefs-fn {v (constantly false)} #(is (not (contains? (qualify assessment) external/duty)))))
        (with-redefs-fn {#'admission/qualify-operational! (constantly (assoc verdict :workspace-custody :unqualified))}
          #(is (= #{} (qualify assessment))))))))

(deftest selected-effective-provider-refuses-unreviewed-network-boundaries
  (let [resolved (#'host/mapped-provider-config! {:server {:host (InetAddress/getByName "127.0.0.1") :port 0 :read-only-port -1}})
        cut (#'host/external-provider-cut! resolved)]
    (is (= {:address "127.0.0.1" :port 0 :read-only-port -1 :flight-sql :disabled :remote-extensions :none} cut))
    (doseq [bad [{:server {:host "*"}} {:xtdb.pgwire/server {:host "*"}} {:server nil}
                 {:server {:port -1}} {:flight-sql {:port 0}}]]
      (is (thrown? clojure.lang.ExceptionInfo (#'host/external-provider-cut! (#'host/mapped-provider-config! bad)))))
    (doseq [mutate! [(fn [c] (.setRemotes c {"foreign" (Object.)}))
                     (fn [c] (.setLogClusters c {"foreign" (Object.)}))]]
      (let [candidate (#'host/mapped-provider-config! {})]
        (mutate! candidate)
        (is (thrown? clojure.lang.ExceptionInfo (#'host/external-provider-cut! candidate)))))
    (.setHost (.getServer resolved) (InetAddress/getByName "0.0.0.0"))
    (is (thrown? clojure.lang.ExceptionInfo (#'host/external-provider-cut! resolved)))
    (doseq [v [#'host/observe-external-provider! #'host/read-external-writer-binding!]]
      (with-redefs-fn {v (constantly {})} #(is (not (external/prepared? {})))))))

(deftest actual-listener-comparison-rejects-wildcard-closed-and-wrong-ports
  (with-open [socket (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))
              wildcard (ServerSocket. 0 1 (InetAddress/getByName "0.0.0.0"))]
    (let [node {:system {:xtdb.pgwire/server {:read-write {:accept-socket socket}}}}
          port (.getLocalPort socket)
          check! #'host/actual-provider-listener!]
      (is (= port (check! node :read-write 0 port "127.0.0.1")))
      (is (= port (check! node :read-write port port "127.0.0.1")))
      (is (= -1 (check! node :read-only -1 -1 "127.0.0.1")))
      (is (= port (check! {:system {:xtdb.pgwire/server {:read-only {:accept-socket socket}}}}
                          :read-only 0 port "127.0.0.1")))
      (doseq [[candidate role configured actual address]
              [[node :read-write 0 -1 "127.0.0.1"]
               [node :read-write 0 port "127.0.0.2"]
               [node :read-write -1 -1 "127.0.0.1"]
               [node :read-only 0 port "127.0.0.1"]
               [(assoc-in node [:system :xtdb.pgwire/server :read-write :accept-socket] wildcard)
                :read-write 0 (.getLocalPort wildcard) "127.0.0.1"]]]
        (is (thrown? clojure.lang.ExceptionInfo (check! candidate role configured actual address))))
      (.close socket)
      (is (thrown? clojure.lang.ExceptionInfo (check! node :read-write 0 port "127.0.0.1"))))))
