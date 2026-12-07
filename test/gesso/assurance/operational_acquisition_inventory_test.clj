(ns gesso.assurance.operational-acquisition-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-acquisition-inventory :as inventory]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.operational-publication :as publication]
            [gesso.assurance.operational-live-acquisition :as acquisition]
            [gesso.assurance.operational-test-floors :as floors]
            [gesso.assurance.operational-rendered-source :as rendered-source]
            [gesso.assurance.operational-claim-deployment :as deployment]
            [gesso.assurance.operational-reservation-deployment :as reservation-deployment]
            [gesso.assurance.operational-envelope-job :as envelope-job]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]
            [gesso.assurance.example.claim-reader-observation :as reader]
            [gesso.live.browser.adapter :as adapter]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.source :as source]
            [manifold.stream :as streams])
  (:import [java.time Instant]))

(def stream [:example/two-helper-claim :stream-route :request-list])
(def fragment [:example/two-helper-claim :fragment-route :request-list])
(def routes #{stream fragment})

(deftest installed-reader-dispatch-and-acquisition
  (let [sample (atom nil) reconnect (atom nil) interrupted (atom nil)]
    (binding [fixture/*source-owned-claim-advisory* :refresh
              fixture/*source-owned-claim-acquisition-observer* #(reset! sample %)]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (binding [fixture/*source-owned-claim-advisory* :reconnect
              fixture/*source-owned-claim-acquisition-observer* #(reset! reconnect %)]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (binding [fixture/*source-owned-claim-advisory* :disconnect-before-publication
              fixture/*source-owned-claim-acquisition-observer* #(reset! interrupted %)]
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
            interrupted-report (inventory/compare-interrupted-publication! @interrupted)
            offered {id {:reader {:acquisition report} :reconnect reconnect-report
                         :interrupted-publication interrupted-report}}
            reviewed (jobs/review! offered)]
        (is (= :not-observed (:browser-adoption reconnect-report)))
        (is (= :not-observed (:browser-adoption interrupted-report)))
        (is (= #{id} (:mismatched-jobs (jobs/review! (update offered id dissoc :interrupted-publication)))))
        ;; Change the intended observation, not merely some unrelated map key.
        ;; The exact rejection type matters; an arbitrary exception is not credit.
        (let [sample @interrupted]
          (doseq [[label path bad]
                  [[:missing-interruption [:interruption] (dissoc sample :interruption)]
                   [:retained-subscription [:interruption :retired :subscription-count]
                    (assoc-in sample [:interruption :retired :subscription-count] 1)]
                   [:attempted-publication [:publication 1 :attempted-count]
                    (update-in sample [:publication 1 :attempted-count] inc)]
                   [:wrong-principal [:reopened-stream :principal]
                    (assoc-in sample [:reopened-stream :principal] "other")]
                   [:retained-scope [:retired :indexed-scope-count]
                    (assoc-in sample [:retired :indexed-scope-count] 1)]
                   [:stale-basis [:fragment :reads 0 :result :basis]
                    (assoc-in sample [:fragment :reads 0 :result :basis] (get-in sample [:initial :basis]))]
                   [:lost-advisory [:fragment :coordination :without-swap :queued-advisory?]
                    (assoc-in sample [:fragment :coordination :without-swap :queued-advisory?] false)]]]
            (is (not= (get-in sample path ::missing) (get-in bad path ::missing))
                (str "Effective mutation: " label))
            (is (= ::inventory/invalid-interrupted-publication
                   (try (inventory/compare-interrupted-publication! bad) nil
                        (catch clojure.lang.ExceptionInfo e (:error/type (ex-data e)))))
                (str "Reject altered observation: " label))))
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
        (when (and (= #{id} (:matched-jobs reviewed))
                   (= id (:job-id (observation/current-context))))
          (let [binding (:binding (observation/current-context))
                report {:scope :reviewed-commit-publication-v1
                        :run-fingerprint (:run-fingerprint binding)
                        :tests (reader-job/observe-selected-tests! publication/required-tests)}
                live-report {:scope :reviewed-live-acquisition-v1
                             :run-fingerprint (:run-fingerprint binding)
                             :tests (reader-job/observe-selected-tests! acquisition/required-tests)}
                authority-report {:scope :reviewed-request-authority-v1
                                  :run-fingerprint (:run-fingerprint binding)
                                  :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-request-authority-v1))}
                adoption-report {:scope :reviewed-installed-adoption-v1
                                 :run-fingerprint (:run-fingerprint binding)
                                 :tests (reader-job/observe-selected-tests! (floors/required-tests :reviewed-installed-adoption-v1))}
                envelope-report (envelope-job/observe! binding)
                surface-before (rendered-source/observe! binding)
                surface-report (assoc surface-before :tests
                                      (reader-job/observe-selected-tests! rendered-source/required-tests))
                deployment-before (deployment/observe! binding)
                deployment-report (assoc deployment-before :tests
                                         (reader-job/observe-selected-tests! deployment/required-tests))
                reservation-before (reservation-deployment/observe! binding)
                reservation-report (assoc reservation-before :tests
                                          (reader-job/observe-selected-tests! reservation-deployment/required-tests))]
            (when-not (publication/complete-report? report binding)
              (throw (ex-info "Incomplete commit publication observations." {})))
            (when-not (acquisition/complete-report? live-report binding)
              (throw (ex-info "Incomplete Live acquisition observations." {})))
            (when-not (floors/complete-report? :reviewed-request-authority-v1 authority-report binding)
              (throw (ex-info "Incomplete request authority observations." {})))
            (when-not (floors/complete-report? :reviewed-installed-adoption-v1 adoption-report binding)
              (throw (ex-info "Incomplete installed adoption observations." {})))
            (when-not (and (= surface-before (rendered-source/observe! binding))
                           (rendered-source/matches? binding surface-report))
              (throw (ex-info "Incomplete rendered source observations." {})))
            (when-not (and (= deployment-before (deployment/observe! binding))
                           (deployment/matches? binding deployment-report))
              (throw (ex-info "Incomplete Claim deployment observations." {})))
            (when-not (and (= reservation-before (reservation-deployment/observe! binding))
                           (reservation-deployment/matches? binding reservation-report))
              (throw (ex-info "Incomplete Reservation deployment observations." {})))
            (observation/emit! id (assoc (get offered id) :commit-publication report
                                        :reservation-deployment reservation-report
                                        :claim-deployment deployment-report
                                        :rendered-source surface-report
                                        :live-acquisition live-report
                                        :request-authority authority-report
                                        :installed-adoption adoption-report
                                        :operating-envelope envelope-report))))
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

(deftest retired-interest-misses-publication-without-inventing-reconnect-authority
  ;; Real indexed source and portable adapter; HTTP and XTDB basis facts here
  ;; are synthetic negative-control inputs, not installed-host evidence.
  (let [src (source/create)
        scope {:topic :example/request-list :id "l1"}
        stats #(source/stats src)
        interest #(select-keys (stats) [:subscription-count :active-consumer-count :indexed-scope-count])
        cut #(select-keys (stats) [:subscription-count :active-consumer-count :indexed-scope-count
                                   :pending-count :fanout-count :attempted-count :accepted-count])
        t0 (Instant/parse "2026-01-01T00:00:00Z")
        old (xtdb/basis 1 t0) committed (xtdb/basis 2 (.plusSeconds t0 1))
        req (progression/requirement committed)
        id "request-list-l1"
        stream-response {:method "GET" :path "/streams/request-list" :query "scope=l1"
                         :principal "reader" :status 200 :content-type "text/event-stream; charset=utf-8"}
        fragment-response (assoc stream-response :path "/fragments/request-list"
                                  :content-type "text/html" :cache-control "no-store")]
    (try
      (let [prior (source/subscribe src scope)
            connected (interest)
            _ (streams/close! prior)
            retired (interest)
            before (cut)
            delivered (source/emit! src (assoc scope :progression req))
            after (cut)
            next (source/subscribe src scope)
            reopened (interest)
            [state effects] (adapter/step (adapter/initial-state)
                                          {:event :live/advisory-observed :fragment-id id})
            [started refresh] (adapter/step state {:event :fragment/refresh-requested :fragment-id id})
            correlation {:fragment-id id :request-generation (get-in refresh [0 1 :request-generation])
                         :request-id "reader-refresh"}
            [bound _] (adapter/step started (assoc correlation :event :htmx/before-request))
            [without-swap _] (adapter/step bound (assoc correlation :event :htmx/after-request))
            [admitted _] (adapter/step bound (assoc correlation :event :htmx/before-swap))
            [adopted _] (adapter/step admitted (assoc correlation :event :htmx/after-swap))
            [finished _] (adapter/step adopted (assoc correlation :event :htmx/after-request))
            report (inventory/required-interrupted-publication-report)
            sample {:source-fingerprint (:source-fingerprint report)
                    :settlement {:resolution :confirmed :outcome :request/claimed
                                 :authoritative {:basis committed :projection {:status :claimed :helper "helper-1"}}}
                    :initial {:basis old :rows [{:status :open}]}
                    :interruption {:original-stream stream-response :connected connected :retired retired}
                    :publication [before after]
                    :dispatches [{:status :dispatch-accepted :progression req}]
                    :denied-stream (assoc stream-response :principal "other" :status 403)
                    :denied-interest retired :reopened-stream stream-response :reopened-interest reopened
                    :fragment {:response fragment-response :reads [{:minimum req :result {:basis committed :rows [{:status :claimed :helper "helper-1"}]}}]
                               :prior (reader/expected-fragment id "open" "unassigned")
                               :replacement (reader/expected-fragment id "claimed" "helper-1")
                               :denied (assoc fragment-response :principal "other" :status 403)
                               :denied-reads []
                               :coordination (into {} (map (fn [[phase snapshot]] [phase (adapter/fragment-state snapshot id)]))
                                                   [[:bound bound] [:without-swap without-swap] [:adopted adopted] [:finished finished]])}}]
        (is (= 0 (:attempted delivered)))
        (is (= ::timeout @(streams/try-take! next ::timeout 25 ::timeout)))
        (is (= connected reopened))
        (is (empty? effects))
        (is (= #{} (get-in refresh [0 1 :requirements])))
        (streams/close! next)
        (let [sample (assoc sample :retired (interest))]
          (is (= report (inventory/compare-interrupted-publication! sample)))
          (doseq [bad [(dissoc sample :interruption)
                       (assoc-in sample [:interruption :retired :subscription-count] 1)
                       (assoc-in sample [:publication 1 :attempted-count] 1)
                       (assoc-in sample [:publication 1 :accepted-count] (:accepted-count before))
                       (assoc-in sample [:publication 1 :pending-count] 1)
                       (assoc-in sample [:reopened-stream :principal] "other")
                       (assoc-in sample [:retired :indexed-scope-count] 1)
                       (assoc-in sample [:fragment :reads 0 :result :basis] old)
                       (assoc-in sample [:fragment :coordination :without-swap :queued-advisory?] false)]]
            (is (thrown? clojure.lang.ExceptionInfo (inventory/compare-interrupted-publication! bad))))))
      (finally (source/close! src)))))
