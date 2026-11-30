(ns gesso.assurance.example.claim-profile-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-requirements :as original]))

(defn- proposed-jobs [inventory]
  ;; Synthetic job declarations, not actual job mappings or execution receipts.
  (mapv (fn [[id _]] {:id (keyword "fixture-job" (name id)) :controls #{id}})
        (:controls inventory)))

(deftest original-denominator-independent-of-job-selection
  (let [p (profile/describe!)
        source (original/describe! (model/model-source))
        jobs (proposed-jobs p)
        all (profile/job-coverage! jobs)
        missing-id :claim-control/wrong-target
        reduced (profile/job-coverage! (filterv #(not (contains? (:controls %) missing-id)) jobs))
        empty-selection (profile/job-coverage! [])]
    (is (= 1 (:version p)))
    (is (= profile/profile-id (:profile-id p)))
    (is (= (:source-fingerprint source) (:source-fingerprint p)))
    (is (= (:application-id source) (:application-id p)))
    (is (= (set (keys (:requirements source))) (into #{} (mapcat :source-keys) (vals (:requirements p)))))
    (is (= 9 (count (:requirements p))))
    (is (= 21 (count (:controls p))))
    (doseq [[id {:keys [controls]}] (:requirements p)]
      (is (= #{:positive :negative} (set (map #(get-in p [:controls % :kind]) controls))))
      (is (every? #(= id (get-in p [:controls % :requirement])) controls)))
    (is (= :mapped-only (:status all)))
    (is (= :not-performed (:qualification all)))
    (is (= :incomplete-job-coverage (:status reduced)))
    (is (= #{missing-id} (:missing-controls reduced)))
    (is (= {:claim-check/browser #{missing-id}} (:uncovered-requirements reduced)))
    (is (= (set (keys (:controls p))) (:missing-controls empty-selection)))
    (is (= (set (keys (:requirements p))) (set (keys (:uncovered-requirements empty-selection)))))
    (doseq [report [all reduced empty-selection]]
      (is (= (select-keys p [:profile-fingerprint :source-fingerprint :requirements :controls])
             (select-keys report [:profile-fingerprint :source-fingerprint :requirements :controls])))
      (is (= :none (:authority report)))
      (is (= :not-issued (:certificate report))))))

(deftest malformed-or-extraneous-job-inventory-does-not-qualify
  (let [p (profile/describe!) jobs (proposed-jobs p)
        extra (profile/job-coverage! (conj jobs {:id :fixture-job/extra :controls #{:unknown/control}}))]
    (is (= :incomplete-job-coverage (:status extra)))
    (is (= #{:unknown/control} (:unexpected-controls extra)))
    (doseq [bad [(conj jobs (first jobs))
                 [{:id :fixture-job/fake :controls #{}}]
                 [{:id :fixture-job/fake :controls #{:claim-control/wrong-target} :status :passed}]
                 {:jobs jobs :requirements {}}]]
      (is (thrown? clojure.lang.ExceptionInfo (profile/job-coverage! bad))))))
