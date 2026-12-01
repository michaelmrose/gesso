(ns gesso.assurance.operational-acquisition-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-acquisition-inventory :as inventory]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]))

(def stream [:example/two-helper-claim :stream-route :request-list])
(def fragment [:example/two-helper-claim :fragment-route :request-list])
(def routes #{stream fragment})

(deftest installed-reader-dispatch-and-acquisition
  (let [sample (atom nil)]
    (binding [fixture/*source-owned-claim-advisory* :refresh
              fixture/*source-owned-claim-acquisition-observer* #(reset! sample %)]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (let [s @sample compare! inventory/compare-acquisition! report (compare! s)]
      (is (= routes (:required-dispatch report) (:observed-dispatch report) (:observed-denials report)))
      (is (empty? (:unobserved-dispatch report)))
      (is (empty? (:unobserved-denials report)))
      (is (= :not-observed (:browser-adoption report)))
      (is (= :none (:authority report)))
      (is (= :not-issued (:certificate report)))
      (let [id :operational-job/claim-acquisition
            offered {id {:reader {:acquisition report}}}
            reviewed (jobs/review! offered)]
        (observation/emit! id (get offered id))
        (is (= #{id} (:matched-jobs reviewed)))
        (is (= #{:operational-job/claim-orders :operational-job/reservation-installed :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery} (:missing-jobs reviewed)))
        (is (= :not-performed (:qualification reviewed)))
        (is (= #{id} (:mismatched-jobs
                      (jobs/review! (assoc-in offered [id :reader :acquisition :observed-denials] #{}))))))
      ;; Alter captured observations, not the installed provider.
      (doseq [bad [(assoc s :source-fingerprint "foreign")
                   (assoc-in s [:stream :payload :invalidation :id] "wrong")
                   (assoc-in s [:stream :payload :invalidation :topic] :request)
                   (assoc-in s [:stream :response :path] "/wrong")
                   (assoc-in s [:stream :response :principal] "other")
                   (assoc-in s [:stream :subscriptions-after] 0)
                   (assoc-in s [:stream :payload :progression] nil)]]
        (is (= routes (:unobserved-dispatch (compare! bad)))))
      (doseq [bad [(assoc-in s [:fragment :response :progression-header] nil)
                   (assoc-in s [:fragment :response :query] "scope=wrong")
                   (assoc-in s [:fragment :reads] [])
                   (assoc-in s [:fragment :reads 0 :result :rows] [])
                   (assoc-in s [:fragment :replacement :attrs :id] "wrong")
                   (assoc-in s [:fragment :response :status] 403)]]
        (is (= #{stream} (:observed-dispatch (compare! bad))))
        (is (= #{fragment} (:unobserved-dispatch (compare! bad)))))
      (is (= #{stream} (:observed-denials (compare! (assoc-in s [:fragment :denied-reads] [{}])))))
      (is (= #{fragment} (:observed-denials (compare! (assoc-in s [:stream :subscriptions-after-denial] 1)))))
      (is (= routes (:unobserved-dispatch (compare! {}))))
      (is (= routes (:unobserved-denials (compare! {})))))))
