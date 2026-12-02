(ns gesso.assurance.example.claim-profile-selection-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-source-inventory :as source]))

(def request {:profile-id profile/profile-id :artifact-path "target/claim.js"})

(deftest freeze-original-denominator-and-selected-entrypoints
  (let [plan (selection/freeze! request)
        report (:selection plan)
        config (selection/shard-config! plan "/checkout/gesso")
        units (into {} (map (juxt #(get-in % [:unit :profile-job-id]) identity)) (:jobs config))]
    (is (= plan (edn/read-string (pr-str plan)) (selection/require-current! plan)))
    (is (= plan (selection/freeze! request)))
    (is (= 21 (count (:controls report))))
    (is (= (source/describe!) (:source-inventory report)))
    (is (= 52 (count (get-in report [:source-inventory :entries]))))
    (is (= (:profile-fingerprint (profile/describe!)) (:profile-fingerprint report)))
    (is (= (:source-fingerprint (profile/describe!)) (:source-fingerprint report)))
    (is (= :incomplete-selection (:selection-status report)))
    (is (= :not-started (:execution plan)))
    (is (= :not-performed (:qualification report)))
    (is (= :none (:authority report)))
    (is (= 11 (count units)))
    (is (= jobs/required-lanes (set (keys (:runtimes config)))))
    (is (= #{:version :project-root :runtimes :jobs} (set (keys config))))
    (doseq [job (:jobs report)]
      (let [unit (units (:id job))]
        (is (= (:command job) (:command unit)))
        (is (every? string? (:command unit)))
        (is (= (:plan-fingerprint plan) (get-in unit [:unit :plan-fingerprint])))
        (is (= #{:id :gate :runtime :unit :command :depends-on :timeout-ms :requires} (set (keys unit))))))
    (is (= ["clojure" "-M:outbox-browser" "-m" "gesso.assurance.example.claim-browser-observation" "target/claim.js" "matrix"]
           (:command (units :claim-job/browser-matrix))))
    (is (= #{} (:missing-controls report)))))

(deftest selection-does-not-rewrite-requirements-or-admit-altered-config
  (let [full (selection/freeze! request)
        small (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{:claim-job/requirements}})
        empty-plan (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{}})]
    (is (= 1 (count (get-in small [:selection :jobs]))))
    (is (= (source/describe!) (get-in full [:selection :source-inventory])
           (get-in small [:selection :source-inventory]) (get-in empty-plan [:selection :source-inventory])))
    (is (= (get-in full [:selection :controls]) (get-in small [:selection :controls]) (get-in empty-plan [:selection :controls])))
    (is (= (get-in full [:selection :profile-fingerprint]) (get-in small [:selection :profile-fingerprint])))
    (is (not= (:plan-fingerprint full) (:plan-fingerprint small)))
    (is (= 19 (count (get-in small [:selection :missing-controls]))))
    (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! empty-plan "/checkout/gesso")))
    (doseq [altered [(assoc-in full [:selection :source-fingerprint] "foreign")
                     (update-in full [:selection :controls] dissoc :claim-control/wrong-target)
                     (assoc-in full [:selection :jobs 0 :command] ["true"])
                     (assoc-in full [:request :artifact-path] "target/other.js")
                     (assoc full :execution :passed)]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! altered "/checkout/gesso"))))
    (let [original (jobs/jobs)]
      (with-redefs [jobs/jobs #(assoc-in original [0 :command] ["different-entry"])]
        (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! full "/checkout/gesso")))))
    (doseq [bad [(dissoc request :artifact-path) (assoc request :artifact-path "/outside.js")
                 (assoc request :artifact-path "../outside.js") (assoc request :artifact-path "target//claim.js")
                 (assoc request :profile-id :claim-profile/unknown) (assoc request :jobs [])]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/freeze! bad))))))
