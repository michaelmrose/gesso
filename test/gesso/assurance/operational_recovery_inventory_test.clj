(ns gesso.assurance.operational-recovery-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-recovery-inventory :as inventory]
            [gesso.assurance.operational-concurrent-recovery :as concurrent]
            [gesso.live.outbox.discovery :as discovery]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]))

(defn- local-store-observer [run-binding]
  (let [nodes (atom {}) opened (atom {}) captures (atom {})]
    {:captures captures :opened opened
     :observe! (fn [event node role]
                 (case event
                   :open (do (when (or (not (contains? inventory/required-store-observations role))
                                       (nil? node) (contains? @nodes role)
                                       (some #(identical? node %) (vals @nodes)))
                               (throw (ex-info "Unexpected recovery store opening." {:role role})))
                             (swap! nodes assoc role node)
                             (swap! opened assoc role (inventory/store-reference run-binding role (str (random-uuid)))))
                   :capture (let [actual (some (fn [[id registered]] (when (identical? registered node) id)) @nodes)]
                              (when-not (and actual (= role actual))
                                (throw (ex-info "Recovery capture from a different store." {:expected role :actual actual})))
                              (swap! captures update role (fnil conj []) (get @opened actual)))))}))

(deftest local-store-observer-refuses-substitution
  (let [run-binding {:run-fingerprint "test-run"}
        {:keys [observe! captures opened]} (local-store-observer run-binding)
        original (Object.) other (Object.)]
    (observe! :open original :restart-origin)
    (observe! :open other :restart-copy)
    (is (thrown? clojure.lang.ExceptionInfo (observe! :capture other :restart-origin)))
    (is (thrown? clojure.lang.ExceptionInfo (observe! :capture (Object.) :restart-origin)))
    (is (thrown? clojure.lang.ExceptionInfo (observe! :open other :restart-reopened)))
    (is (thrown? clojure.lang.ExceptionInfo (observe! :open (Object.) :restart-origin)))
    (is (empty? @captures))
    (observe! :capture original :restart-origin)
    (is (= {:restart-origin [(get @opened :restart-origin)]} @captures))))

(defn- observe-concurrent-recovery! [observe!]
  (let [gate {:worker-ready (promise) :worker-release (promise)
              :replay-ready (promise) :replay-release (promise) :facts (atom nil)}
        discover! discovery/discover-eligible!
        held? (atom false)]
    (try
      (with-redefs [discovery/discover-eligible!
                    (fn [node opts]
                      (let [page (discover! node opts)]
                        (when (and (seq (:candidates page)) (compare-and-set! held? false true))
                          (deliver (:worker-ready gate) true)
                          (when-not (= true (deref (:worker-release gate) 25000 ::timeout))
                            (throw (ex-info "Concurrent worker barrier timed out" {}))))
                        page))]
        (binding [fixture/*source-owned-claim-response-loss* true
                  fixture/*concurrent-recovery* gate
                  fixture/*recovery-store-observer* observe!
                  fixture/*recovery-store-role* :concurrent-recovery]
          (fixture/check-source-owned-claim-startup-with-recorded-artifact!)))
      (concurrent/compare! @(:facts gate))
      (finally (deliver (:worker-release gate) true) (deliver (:replay-release gate) true)))))

(deftest selected-installed-recovery-and-deficits
  (let [loss (atom {}) restart (atom {}) conflict (atom {}) revoked (atom {})
        run-binding (or (:binding (observation/current-context)) {:run-fingerprint (str (random-uuid))})
        {:keys [observe! captures opened]} (local-store-observer run-binding)]
    (binding [fixture/*recovery-store-observer* observe!
              fixture/*recovery-store-role* :response-loss
              fixture/*source-owned-claim-response-loss* true
              fixture/*command-control-facts* loss]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (binding [fixture/*recovery-store-observer* observe!
              fixture/*recovery-store-role* :restart-origin
              fixture/*restart-control-facts* restart]
      (fixture/check-assembled-recovery! true false true true false false false true))
    (binding [fixture/*recovery-store-observer* observe!
              fixture/*recovery-store-role* :conflicting-replay
              fixture/*command-control-facts* conflict]
      (fixture/check-assembled-recovery! false false true false true true))
    (binding [fixture/*recovery-store-observer* observe!
              fixture/*recovery-store-role* :revoked-recovery
              fixture/*command-control-facts* revoked]
      (fixture/check-assembled-recovery! false false true false false false true))
    (let [samples {:response-loss @loss :restart @restart :conflicting-replay @conflict
                   :revoked-recovery @revoked}
          report (inventory/compare! samples)
          concurrent-report (observe-concurrent-recovery! observe!)
          origin {:run-fingerprint (:run-fingerprint run-binding) :opened @opened :stores @captures}
          offered {inventory/job-id {:recovery (assoc report :origin origin) :concurrent-recovery concurrent-report}}]
      (is (= (inventory/required-origin run-binding @opened) origin) (pr-str origin))
      (is (= #{inventory/job-id} (:matched-jobs (jobs/review! offered run-binding))))
      (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! offered (assoc run-binding :run-fingerprint "another-run")))))
      (is (= (inventory/required-report) report) (pr-str report))
      (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! (update offered inventory/job-id dissoc :concurrent-recovery)))))
      (is (= #{inventory/job-id} (:matched-jobs (jobs/review! offered))))
      (doseq [id inventory/required-scenarios]
        (let [missing (inventory/compare! (dissoc samples id))]
          (is (= #{id} (:missing-scenarios missing)))
          (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! (assoc-in offered [inventory/job-id :recovery] missing)))))))
      (doseq [[id bad] [[:response-loss (assoc-in @loss [:recovery-cut :invocation-count] 2)]
                        [:response-loss (assoc @loss :journals #{})]
                        [:restart (update @restart :attempts pop)]
                        [:restart (assoc-in @restart [:attempts 0 :calls] 1)]
                        [:restart (assoc-in @restart [:attempts 1 :same-history?] false)]
                        [:restart (assoc-in @restart [:attempts 2 :records] [])]
                        [:restart (assoc-in @restart [:attempts 3 :requested] {})]
                        [:restart (assoc-in @restart [:transactions 7 :committed] true)]
                        [:restart (assoc-in @restart [:transactions 2 :journals] [])]
                        [:restart (assoc-in @restart [:transactions 0] 1)]
                        [:restart (assoc @restart :source-fingerprint "foreign")]
                        [:conflicting-replay (assoc-in @conflict [:attempts 0 :policy :calls] 1)]
                        [:conflicting-replay (assoc-in @conflict [:attempts 1 :same-history?] false)]
                        [:revoked-recovery (update @revoked :attempts pop)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :revoked-principals] #{})]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :disclosure :allowed?] true)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :response] (get-in @revoked [:attempts 1 :response]))]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :response :body] "Journal outcome leaked")]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :policy :calls] 1)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :projection-counts] [2 3])]
                        [:revoked-recovery (assoc-in @revoked [:attempts 0 :retained-records] [])]
                        [:revoked-recovery (assoc-in @revoked [:attempts 2 :same-history?] false)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 3 :response :settlement :outcome] :request/claimed)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 4 :frames :claims] 1)]
                        [:revoked-recovery (assoc-in @revoked [:attempts 6 :disclosure :requested] {})]]]
        (let [r (inventory/compare! (assoc samples id bad))]
          (is (= #{id} (:mismatched-scenarios r)))
          (is (= #{inventory/job-id} (:mismatched-jobs (jobs/review! (assoc-in offered [inventory/job-id :recovery] r)))))))
      (is (= #{:other} (:unexpected-scenarios (inventory/compare! (assoc samples :other {})))))
      (is (= :not-performed (:qualification report)))
      (when (and (= (inventory/required-report) report)
                 (= (inventory/required-origin run-binding @opened) origin))
        (when (= inventory/job-id (:job-id (observation/current-context)))
          (let [backend-report {:scope :reviewed-mapped-backend-commitment-v1
                                :run-fingerprint (:run-fingerprint run-binding)
                                :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-mapped-backend-commitment-v1))}
                worker-report {:scope :reviewed-outbox-worker-recovery-v1
                               :run-fingerprint (:run-fingerprint run-binding)
                               :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-outbox-worker-recovery-v1))}]
            (when-not (floors/complete-report? :reviewed-mapped-backend-commitment-v1 backend-report run-binding)
              (throw (ex-info "Incomplete mapped backend commitment observation." {})))
            (when-not (floors/complete-report? :reviewed-outbox-worker-recovery-v1 worker-report run-binding)
              (throw (ex-info "Incomplete outbox worker recovery observation." {})))
            (observation/emit! inventory/job-id
                               (assoc (get offered inventory/job-id) :backend-commitment backend-report
                                      :worker-recovery worker-report))))))))
