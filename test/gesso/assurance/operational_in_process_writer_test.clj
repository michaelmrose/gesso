(ns gesso.assurance.operational-in-process-writer-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-in-process-writer :as local]
            [gesso.assurance.operational-database-owner :as owner]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.reference-writer-code :as code]
            [gesso.assurance.reference-writer-classification :as classification]))

(deftest in-process-readiness-requires-original-dependency-and-writer-evidence
  (let [assessment {:requirements (requirements/describe!)}
        verdict {:scope :release-scope/operational :assessment assessment
                 :workspace-custody :independently-qualified :qualified-duties #{}}
        qualify #(-> (#'admission/qualify-operational-candidate! % {}) :prepared-writer-premises)]
    (is (local/original-duty? assessment))
    (with-redefs-fn {#'admission/qualify-operational! (constantly verdict)
                     #'run/managed-execution-matched? (constantly true)
                     #'admission/original-claim-deployment-matched? (constantly true)
                     #'admission/original-claim-writers-matched? (constantly true)
                     #'owner/prepared? (constantly true)
                     #'local/prepared? (constantly true)}
      (fn []
        (is (= #{owner/duty local/duty} (qualify assessment)))
        (is (= #{} (:qualified-duties (#'admission/qualify-operational-candidate! assessment {}))))
        (doseq [bad [(update-in assessment [:requirements :writer-premises] dissoc local/premise)
                     (assoc-in assessment [:requirements :writer-premises local/premise :dependencies] #{})
                     (update-in assessment [:requirements :required-evidence] disj local/duty)
                     (update-in assessment [:requirements :required-evidence] disj owner/duty)
                     (update-in assessment [:requirements :writer-premises] dissoc owner/premise)]]
          (is (not (contains? (qualify bad) local/duty))))
        (doseq [v [#'admission/original-claim-writers-matched? #'local/prepared?
                   #'owner/prepared? #'run/managed-execution-matched?]]
          (with-redefs-fn {v (constantly false)} #(is (not (contains? (qualify assessment) local/duty)))))
        (with-redefs-fn {#'admission/qualify-operational! (constantly (assoc verdict :workspace-custody :unqualified))}
          #(is (= #{} (qualify assessment))))))))

(deftest captured-code-cut-refuses-altered-source-or-observer
  (let [cut (local/prepare!)]
    (is (= :selected-in-process-writer-code-v2 (get-in cut [:code :profile])))
    (is (= :not-established (get-in cut [:code :writer-exclusion])))
    (is (= cut (local/require-current! cut)))
    (is (thrown? clojure.lang.ExceptionInfo (local/require-current! (update cut :reviewed-sources dissoc (first (keys (:reviewed-sources cut)))))))
    (is (thrown? clojure.lang.ExceptionInfo (local/require-current! (assoc-in cut [:code :classpath-sha256] "foreign"))))
    (doseq [v [#'code/observe! #'classification/checked-reviewed-sources!]]
      (with-redefs-fn {v (constantly {})} #(is (not (local/prepared?)))))))
