(ns gesso.assurance.example.claim-profile-jobs-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]))

(defn- all-ids [] (set (map :id (jobs/jobs))))

(deftest selected-job-routes-do-not-redefine-the-profile
  (let [all (all-ids)
        available (zipmap jobs/required-lanes (repeat {:status :available}))
        full (jobs/selection! all available)
        removed (jobs/selection! (disj all :claim-job/browser-matrix :claim-job/browser-framework) available)
        blocked (jobs/selection! all (assoc available :chromium {:status :unavailable :reason "Navigation policy"}))
        unseen (jobs/selection! all {})]
    (is (= (count all) (count (jobs/jobs))))
    (is (= #{} (:missing-lanes full)))
    (is (= #{} (:missing-controls full)))
    (is (= #{:claim-control/wrong-target} (:supporting-controls full)))
    (is (= :ready-to-dispatch (:selection-status full)))
    (is (= #{:chromium} (:missing-lanes removed)))
    (is (every? (:missing-controls removed) #{:claim-control/strict-browser-settlement :claim-control/explicit-refresh :claim-control/wrong-target}))
    (is (= #{} (:missing-lanes blocked)))
    (is (= {:chromium {:status :unavailable :reason "Navigation policy"}} (:blocked-observers blocked)))
    (is (= jobs/required-lanes (set (keys (:blocked-observers unseen)))))
    (is (every? #(= :unobserved (:status %)) (vals (:blocked-observers unseen))))
    (doseq [r [full removed blocked unseen]]
      (is (= (:profile-fingerprint (profile/describe!)) (:profile-fingerprint r)))
      (is (= :not-performed (:qualification r)))
      (is (= :none (:authority r))))))

(deftest lane-omission-is-distinct-from-observer-unavailability
  (let [all (all-ids)
        lanes (into {} (map (juxt :lane :id)) (jobs/jobs))]
    (doseq [lane jobs/required-lanes]
      (let [ids (into #{} (comp (remove #(= lane (:lane %))) (map :id)) (jobs/jobs))
            omitted (jobs/selection! ids {lane {:status :available}})
            unavailable (jobs/selection! all {lane {:status :unavailable :reason "Missing dependency or observer"}})]
        (is (= #{lane} (:missing-lanes omitted)))
        (is (= #{} (:missing-lanes unavailable)))
        (is (= :unavailable (get-in unavailable [:blocked-observers lane :status])))
        (is (contains? lanes lane))))
    (doseq [[ids observers] [[#{:unknown/job} {}]
                            [all {:unknown {:status :available}}]
                            [all {:typed {:status :unavailable}}]
                            [all {:typed {:status :passed}}]]]
      (is (thrown? clojure.lang.ExceptionInfo (jobs/selection! ids observers))))))

(deftest job-entrypoints-refer-to-existing-sources
  (let [inventory (into {} (map (juxt :id identity)) (jobs/jobs))]
    (doseq [{:keys [namespace lane]} (vals inventory)]
      (let [root (if (= :aleph lane) "integration" "test")
            path (str root "/" (str/replace (str namespace) #"[.-]" {"." "/" "-" "_"}) ".clj")]
        (is (.isFile (io/file path)) path)))
    (is (= ["clojure" "-J-Djava.io.tmpdir=/tmp" "-M:test:formal" "-n"
            "gesso.assurance.example.claim-bounded-recife-test"]
           (:command (inventory :claim-job/bounded))))
    (is (= ["clojure" "-M:typed" "-m" "gesso.assurance.example.claim-static-check"]
           (:command (inventory :claim-job/static))))
    (is (= ["clojure" "-M:aleph-integration" "-m" "gesso.assurance.example.claim-aleph-check"]
           (:command (inventory :claim-job/aleph))))
    (is (= ["clojure" "-M:outbox-browser" "-m" "gesso.assurance.example.claim-browser-observation" :claim-artifact-path "matrix"]
           (:command (inventory :claim-job/browser-matrix))))
    (is (= ["bb" "test:browser:integration"] (:command (inventory :claim-job/browser-framework))))))

(deftest strict-inventory-is-independent-of-control-coverage
  (let [inventory (jobs/jobs)
        all jobs/required-job-ids
        available (zipmap jobs/required-lanes (repeat {:status :available}))
        support :claim-job/browser-framework
        omitted (jobs/selection! (disj all support) available)]
    (is (= all (all-ids)))
    (is (= #{} (:missing-controls omitted) (:missing-lanes omitted)))
    (is (= all (:required-job-ids omitted)))
    (is (= #{support} (:missing-job-ids omitted)))
    (is (= :incomplete-selection (:selection-status omitted)))
    (doseq [drift [(filterv #(not= support (:id %)) inventory)
                   (conj inventory (first inventory))
                   (conj inventory (assoc (first inventory) :id :claim-job/unreviewed))]]
      (with-redefs [jobs/jobs (constantly drift)]
        (is (thrown? clojure.lang.ExceptionInfo (jobs/selection! (set (map :id drift)) available)))))))
