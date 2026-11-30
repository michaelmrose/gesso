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
    (is (= #{:claim-control/aleph-delivery :claim-control/wrong-target} (:missing-controls full)))
    (is (= (:missing-controls full) (:supporting-controls full)))
    (is (= :incomplete-selection (:selection-status full)))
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
    (is (= ["clojure" "-M:test:formal" "-n" "gesso.assurance.example.claim-bounded-recife-test"]
           (:command (inventory :claim-job/bounded))))
    (is (= ["clojure" "-M:typed" "-m" "gesso.assurance.typed-admission-boundary-check"]
           (:command (inventory :claim-job/static))))
    (is (= ["clojure" "-M:aleph-integration" "-m" "gesso.live.outbox.http-aleph-qualification-main"]
           (:command (inventory :claim-job/aleph))))
    (is (= ["clojure" "-M:outbox-browser" "-m" "gesso.assurance.example.claim-browser-observation" :claim-artifact-path "matrix"]
           (:command (inventory :claim-job/browser-matrix))))
    (is (= ["bb" "test:browser:integration"] (:command (inventory :claim-job/browser-framework))))))
