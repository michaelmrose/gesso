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
  (let [sample (atom nil) reconnect (atom nil)]
    (binding [fixture/*source-owned-claim-advisory* :refresh
              fixture/*source-owned-claim-acquisition-observer* #(reset! sample %)]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (binding [fixture/*source-owned-claim-advisory* :reconnect
              fixture/*source-owned-claim-acquisition-observer* #(reset! reconnect %)]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (let [s @sample compare! inventory/compare-acquisition! report (compare! s)]
      (is (= routes (:required-dispatch report) (:observed-dispatch report) (:observed-denials report)))
      (is (empty? (:unobserved-dispatch report)))
      (is (empty? (:unobserved-denials report)))
      (is (= :not-observed (:browser-adoption report)))
      (is (= :none (:authority report)))
      (is (= :not-issued (:certificate report)))
      (let [id :operational-job/claim-acquisition
            reconnect-report (inventory/compare-reconnect! @reconnect)
            offered {id {:reader {:acquisition report} :reconnect reconnect-report}}
            reviewed (jobs/review! offered)]
        (is (= :not-observed (:browser-adoption reconnect-report)))
        (is (= #{id} (:mismatched-jobs (jobs/review! (update offered id dissoc :reconnect)))))
        (doseq [bad [(assoc @reconnect :source-fingerprint "foreign")
                     (assoc-in @reconnect [:reconnect :worker-counts 1] 99)
                     (assoc-in @reconnect [:reconnect :dispatches 0 :receipt-id] (random-uuid))
                     (assoc-in @reconnect [:reconnect :dispatches 0 :lease-id] (random-uuid))
                     (assoc-in @reconnect [:reconnect :outbox-after] #{})
                     (update-in @reconnect [:reconnect :dispatches] pop)
                     (assoc-in @reconnect [:reconnect :fragment :reads 0 :minimum] nil)
                     (assoc-in @reconnect [:reconnect :interests 1 :subscription-count] 1)
                     (assoc-in @reconnect [:reconnect :interests 4 :indexed-scope-count] 1)
                     (assoc-in @reconnect [:reconnect :denied-stream :status] 200)
                     (assoc-in @reconnect [:reconnect :reopened-stream :principal] "other")
                     (update @reconnect :reconnect dissoc :revoked)
                     (assoc-in @reconnect [:reconnect :revoked :stream :status] 200)
                     (assoc-in @reconnect [:reconnect :revoked :fragment :principal] "other")
                     (assoc-in @reconnect [:reconnect :revoked :fragment :status] 200)
                     (assoc-in @reconnect [:reconnect :revoked :reads] ["/fragments/request-list"])
                     (assoc-in @reconnect [:reconnect :revoked :interest :subscription-count] 1)
                     (assoc-in @reconnect [:reconnect :dispatch-stats] [nil nil])
                     (update-in @reconnect [:reconnect :dispatch-stats 1 :attempted-count] inc)
                     (assoc-in @reconnect [:reconnect :fragment :response :progression-header] "old")
                     (assoc-in @reconnect [:reconnect :fragment :reads] [])
                     (assoc-in @reconnect [:reconnect :fragment :denied-reads] [{}])
                     (assoc-in @reconnect [:reconnect :fragment :replacement :attrs :id] "foreign")]]
          (is (thrown? clojure.lang.ExceptionInfo (inventory/compare-reconnect! bad))))
        (when (= #{id} (:matched-jobs reviewed))
          (observation/emit! id (get offered id)))
        (is (= #{id} (:matched-jobs reviewed)))
        (is (= #{:operational-job/claim-orders :operational-job/reservation-installed :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery :operational-job/writer-isolation-lifecycle} (:missing-jobs reviewed)))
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
      (doseq [bad [(dissoc s :advisory)
                   (assoc-in s [:advisory :initial-reads] [])
                   (assoc-in s [:advisory :initial-reads 0 :basis] (get-in s [:settlement :authoritative :basis]))
                   (assoc-in s [:advisory :initial-reads 0 :rows] [{:status :claimed :helper "helper-1"}])
                   (assoc-in s [:advisory :fragment-reads] [{}])
                   (assoc-in s [:advisory :effects] [[:fragment/refresh {}]])
                   (assoc-in s [:advisory :inflight] {})
                   (assoc-in s [:advisory :queued-refresh?] true)
                   (assoc-in s [:advisory :queued-requirements] #{})
                   (assoc-in s [:fragment :prior] (get-in s [:fragment :replacement]))
                   (assoc-in s [:fragment :response :progression-header] nil)
                   (assoc-in s [:fragment :response :query] "scope=wrong")
                   (assoc-in s [:fragment :reads] [])
                   (assoc-in s [:fragment :reads 0 :result :rows] [])
                   (assoc-in s [:fragment :reads 0 :result :basis] (get-in s [:advisory :initial-reads 0 :basis]))
                   (update s :fragment dissoc :coordination)
                   (assoc-in s [:fragment :coordination :bound :inflight :requirements] #{})
                   (assoc-in s [:fragment :coordination :bound :inflight :adopted?] true)
                   (assoc-in s [:fragment :coordination :without-swap :queued-requirements] #{})
                   (assoc-in s [:fragment :coordination :adopted :inflight :generation] 999)
                   (assoc-in s [:fragment :coordination :finished :queued-refresh?] true)
                   (assoc-in s [:fragment :replacement :attrs :id] "wrong")
                   (assoc-in s [:fragment :response :status] 403)]]
        (is (= #{stream} (:observed-dispatch (compare! bad))))
        (is (= #{fragment} (:unobserved-dispatch (compare! bad)))))
      (is (= #{stream} (:observed-denials (compare! (assoc-in s [:fragment :denied-reads] [{}])))))
      (is (= #{fragment} (:observed-denials (compare! (assoc-in s [:stream :subscriptions-after-denial] 1)))))
      (is (= routes (:unobserved-dispatch (compare! {}))))
      (is (= routes (:unobserved-denials (compare! {})))))))
