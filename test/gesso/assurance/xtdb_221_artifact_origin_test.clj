(ns gesso.assurance.xtdb-221-artifact-origin-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-xtdb-artifact-origin :as origin]
            [gesso.assurance.reference-xtdb-provider-contract :as contract]
            [gesso.assurance.reference-xtdb-provider-trust :as trust]))

;; Exact historical descriptor from v3577, before the v3674 migration.
(def ^:private beta-provider
  {:version "2.2.0-beta1"
   :artifacts {"com.xtdb/xtdb-api" "0d9a36af73d52041fdf182d9d1da6bf5369cc954b58000c8c77f63cbc58775b9"
               "com.xtdb/xtdb-core" "e81b66a71af40ebf921cfcacfc52906ca9550734adfd1d34cf7870e5d1a24804"}
   :scope :embedded-single-node-mapped-claim-fragment})

(deftest current-provider-origin-does-not-establish-trust
  (let [loader (clojure.lang.RT/baseLoader)
        resource (#'origin/resource-origin! "xtdb/node.clj")
        api (#'origin/resource-origin! "xtdb/api.clj")
        new-marker (Class/forName "xtdb.indexer.SourceLogTxIndexer" false loader)
        report (origin/observe!)]
    (is (= resource (#'origin/class-origin! new-marker)))
    (is (= "2.2.1" (:version contract/reviewed-provider)))
    (doseq [[id file] [["com.xtdb/xtdb-api" api] ["com.xtdb/xtdb-core" resource]]]
      (is (= (get-in contract/reviewed-provider [:artifacts id])
             (#'origin/digest file)))
      (is (not= (get-in beta-provider [:artifacts id]) (#'origin/digest file))))
    (is (= :matched-selected-local-artifact-origins (:status report)))
    (is (= contract/reviewed-provider (:provider report)))
    (is (= :not-established (:provider-correspondence report) (:loaded-provider-identity report)))
    (is (= :not-performed (:proof-discharge report) (:premise-acceptance report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))
    (is (= :provider-origin-or-contract-mismatch (:reason (origin/derive! nil nil nil nil nil))))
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
  ;; Substitute both historical descriptor bindings to exercise the real
  ;; artifact mismatch check, not merely the replaced-boundary refusal.
  (let [calls (atom [])]
    (with-redefs-fn {#'contract/reviewed-provider beta-provider
                     #'origin/target beta-provider
                     #'origin/marker-class! (fn [name] (swap! calls conj name) (throw (AssertionError. "unreviewed marker")))}
      (fn []
        (let [report (origin/observe!)]
          (is (= :not-established (:status report)))
          (is (= :provider-artifact-digest-mismatch (:reason report)))
          (is (= :none (:authority report)))
          (is (= :not-issued (:certificate report)))
          (is (not (contains? report :artifacts)))
          (is (= report (origin/derive! nil nil nil nil nil)))
          (is (empty? @calls)))))))
