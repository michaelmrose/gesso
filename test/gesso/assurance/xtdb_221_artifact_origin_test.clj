(ns gesso.assurance.xtdb-221-artifact-origin-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-xtdb-artifact-origin :as origin]
            [gesso.assurance.reference-xtdb-provider-contract :as contract]
            [gesso.assurance.reference-xtdb-provider-trust :as trust]))

(deftest newer-provider-cannot-inherit-reviewed-origin-or-trust
  (let [loader (clojure.lang.RT/baseLoader)
        resource (#'origin/resource-origin! "xtdb/node.clj")
        api (#'origin/resource-origin! "xtdb/api.clj")
        new-marker (Class/forName "xtdb.indexer.SourceLogTxIndexer" false loader)
        report (origin/observe!)]
    (is (= resource (#'origin/class-origin! new-marker)))
    (is (= "2.2.0-beta1" (:version contract/reviewed-provider)))
    (doseq [[id file] [["com.xtdb/xtdb-api" api] ["com.xtdb/xtdb-core" resource]]]
      (is (not= (get-in contract/reviewed-provider [:artifacts id])
                (#'origin/digest file))))
    (is (= :not-established (:status report)))
    (is (= :provider-artifact-digest-mismatch (:reason report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))
    (is (not (contains? report :artifacts)))
    (is (= report (origin/derive! nil nil nil nil nil)))
    (let [prepared (trust/prepare! nil nil nil nil nil)]
      (is (= :not-established (:status prepared)))
      (is (= :unqualified-open-provider-contract (:reason prepared)))
      (is (not (contains? prepared :handle)))
      (is (= :not-performed (:premise-acceptance prepared))))))

(deftest reviewed-markers-resolve-lazily-and-fail-closed
  (is (= "xtdb.api.DataSource" (.getName ^Class (#'origin/marker-class! "xtdb.api.DataSource"))))
  (is (= :reviewed-provider-marker-unavailable
         (try (#'origin/marker-class! "xtdb.indexer.TxIndexer")
              (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
  (let [calls (atom [])]
    (with-redefs [origin/marker-class! (fn [name] (swap! calls conj name) (throw (AssertionError. "unreviewed marker")))]
      (is (= :provider-artifact-digest-mismatch (:reason (origin/observe!))))
      (is (empty? @calls)))))
