(ns gesso.assurance.writer-isolation-requirements-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.writer-isolation-requirements :as requirements]))

(deftest canonical-five-requirements-preserve-original-assumption-identities
  (let [qualify #(keyword "gesso.assurance.reference-writer-isolation" (name %))
        owner (qualify :database-owner-binding)
        local (qualify :in-process-writer-exclusion)
        external (qualify :external-writer-exclusion)
        storage (qualify :storage-and-log-writer-exclusion)
        lifecycle (qualify :lifecycle-isolation)
        scope {:deployment-id :fixture/deployment :database-id :fixture/database
               :isolation-boundary :fixture/owner}
        subject {:kind :runtime :id (:deployment-id scope) :interface scope}
        profile :declared-external-writer-isolation-v1
        original (fn [id proposition dependencies]
                   (assumption/describe-assumption
                    {:id id :subject subject :scope {:kind :runtime :id (:deployment-id scope)}
                     :proposition [(qualify proposition)] :parameters {}
                     :semantic-context {:profile profile} :dependencies dependencies
                     :origin :environment :implementation-boundary (:isolation-boundary scope)}))
        expected [(original owner :declared-owner-and-database-match-actual-protected-store #{})
                  (original local :no-unmediated-raw-alternate-biff-or-diagnostic-writers #{owner})
                  (original external :no-unmediated-external-provider-or-network-writers #{owner})
                  (original storage :no-unmediated-storage-log-or-restore-mutation #{owner})
                  (original lifecycle :exclusion-through-acquisition-activation-operation-drain-and-close
                            #{owner local external storage})]
        actual (requirements/describe! assumption/describe-assumption subject profile (:isolation-boundary scope))]
    (is (= expected actual))
    (is (= 5 (count (set (map :premise-fingerprint actual)))))
    (is (every? #(= :open (:discharge-state %)) actual))
    (is (every? true? (map not= (map :premise-fingerprint actual)
                           (map :premise-fingerprint
                                (requirements/describe! assumption/describe-assumption
                                                        (assoc-in subject [:interface :database-id] :fixture/other)
                                                        profile (:isolation-boundary scope))))))))
