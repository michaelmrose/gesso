(ns gesso.assurance.operational-database-owner-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-database-owner :as owner]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.writer-isolation-requirements :as writer]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.local-custody :as custody]))

(deftest owner-readiness-is-not-live-qualification
  (let [floor (requirements/describe!)
        assessment {:requirements floor}
        options {:source-id "selected" :writer-isolation {:premise-ids (set (map first (writer/specifications)))}}
        verdict {:scope :release-scope/operational :assessment assessment
                 :workspace-custody :independently-qualified :qualified-duties #{}}
        qualify #(-> (#'admission/qualify-operational-candidate! % options) :prepared-writer-premises)]
    (is (owner/original-duty? assessment))
    (with-redefs-fn {#'admission/qualify-operational! (constantly verdict)
                     #'run/managed-execution-matched? (constantly true)
                     #'admission/original-claim-deployment-matched? (constantly true)
                     #'owner/prepared? #(= options %)}
      (fn []
        (is (= #{owner/duty} (qualify assessment)))
        (is (= #{} (:qualified-duties (#'admission/qualify-operational-candidate! assessment options))))
        (is (= #{} (qualify (update-in assessment [:requirements :writer-premises] dissoc owner/premise))))
        (is (= #{} (qualify (assoc-in assessment [:requirements :writer-premises owner/premise :dependencies] #{:foreign}))))
        (is (= #{} (qualify (update-in assessment [:requirements :required-evidence] disj owner/duty))))
        (doseq [v [#'run/managed-execution-matched? #'admission/original-claim-deployment-matched? #'owner/prepared?]]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs-fn {#'admission/qualify-operational! (constantly (assoc verdict :workspace-custody :unqualified))}
          #(is (= #{} (qualify assessment))))))))

(deftest owner-preparation-requires-original-declaration
  (let [options {:source-id "selected" :writer-isolation {:premise-ids (set (map first (writer/specifications)))}
                 :local-custody {:uid 1000 :gid 1000 :network-namespace "net:[1]"}}
        network (assoc (:local-custody options) :confinement :matched :topology :loopback-only :external-exclusion :not-established)]
    (with-redefs [host/observe-deployment-store! (constantly network)]
      (is (= :not-observed (:live-binding (owner/prepare! options))))
      (is (not (owner/prepared? (dissoc options :source-id))))
      (is (not (owner/prepared? (update-in options [:writer-isolation :premise-ids] disj owner/premise)))))
    (with-redefs [host/observe-deployment-store! (constantly (assoc network :uid 0))]
      (is (not (owner/prepared? options))))))

(deftest storage-premise-refuses-replaced-original-observers
  (doseq [v [#'host/observe-deployment-store! #'host/read-local-store-binding! #'custody/require-store!]]
    (with-redefs-fn {v (constantly {})}
      (fn []
        (is (not (owner/storage-prepared? {})))
        (is (= :storage-writer-observer-replaced
               (try (owner/require-storage-live! {} {} {}) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))))))
