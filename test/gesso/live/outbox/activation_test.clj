(ns gesso.live.outbox.activation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.activation :as activation]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.cycle :as cycle]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]))

(defn- eventually [pred]
  (loop [n 0]
    (cond (pred) true
          (>= n 250) false
          :else (do (Thread/sleep 10) (recur (inc n))))))

(defn- cycle-result [opts]
  {:status :cycle-completed :worker-id (:worker-id opts)
   :processed 0 :dispatch-accepted 0 :acquired 0 :reclaimed 0
   :contended 0 :unavailable 0 :halt-reason :observed-end
   :next-after nil :results []})

(deftest generation-loss-fences-the-same-ring-and-worker-boundaries
  (let [node (Object.) policy (constantly true)
        registration (xtdb/register-owned-submission-policy! node policy)
        token (xtdb/submission-policy-token node policy)
        generation {:node node :token token}
        owner (activation/new-owner)
        calls (atom 0) requests (atom 0)
        sys {:source :fixture :closed? (atom false)}
        admission (#'host/request-admission
                   (fn [_] (swap! requests inc) {:status 200}) 1000 (:phase owner))]
    (try
      (with-redefs [cycle/process-cycle! (fn [_ _ _ _ opts]
                                          (swap! calls inc) (cycle-result opts))]
        (let [worker (lifecycle/start-managed! node sys {} "fixture" {:worker-id "worker" :poll-ms 10}
                                                (lifecycle/new-managed-lineage (:phase owner)))
              ring (:handler admission)
              request {:request-method :get :uri "/"}]
          (try
            (is (eventually #(= :waiting-for-activation (:status (lifecycle/status worker)))))
            ;; Even prepared Ring context cannot admit without owner activation.
            ((:open! admission) {:xtdb/connectable node :gesso.live/system sys
                                 managed/handle-key worker managed/source-id-key "fixture"
                                 host/config-key {:mapped-writer-policy {}}})
            (is (= 503 (:status (ring request))))
            (is (thrown? clojure.lang.ExceptionInfo
                         ((:activate! owner) {:status :selected-checks-passed-only :authority :none})))
            (is (= :starting ((:phase owner))))
            (is (and (zero? @calls) (zero? @requests)))
            (is (true? ((:activate! owner) generation)))
            (is (= 200 (:status (ring request))))
            (is (eventually #(pos? @calls)))
            ;; Real adapter registry fencing, not a substituted status map.
            ((:fence-and-await! registration) 1000)
            (is (= 503 (:status (ring request))))
            (is (eventually #(= :stopped (:status (lifecycle/status worker)))))
            (is (= :retired ((:phase owner))))
            (let [count-after @calls]
              ((:release! registration))
              (let [replacement (xtdb/register-owned-submission-policy! node policy)
                    replacement-token (xtdb/submission-policy-token node policy)]
                (try
                  (is (not (identical? token replacement-token)))
                  (is (thrown? clojure.lang.ExceptionInfo ((:activate! owner) {:node node :token replacement-token})))
                  (is (= 503 (:status (ring request))))
                  (Thread/sleep 40)
                  (is (= count-after @calls))
                  (is (= 1 @requests))
                  (finally
                    ((:fence-and-await! replacement) 1000)
                    ((:release! replacement))))))
            (finally
              ((:retire! owner))
              ((:close-and-await! admission))
              (is (= :drained (:outcome (lifecycle/retire! worker 1000))))))))
      (finally
        ((:fence-and-await! registration) 1000)
        ((:release! registration))))))

(deftest retiring-unactivated-owner-never-runs-a-cycle
  (let [owner (activation/new-owner) calls (atom 0)]
    (with-redefs [cycle/process-cycle! (fn [_ _ _ _ opts]
                                        (swap! calls inc) (cycle-result opts))]
      (let [worker (lifecycle/start-managed! :fixture {:source :fixture} {} "fixture"
                                              {:worker-id "worker" :poll-ms 10}
                                              (lifecycle/new-managed-lineage (:phase owner)))]
        (try
          (is (eventually #(= :waiting-for-activation (:status (lifecycle/status worker)))))
          ((:retire! owner))
          (is (eventually #(= :stopped (:status (lifecycle/status worker)))))
          (is (thrown? clojure.lang.ExceptionInfo ((:activate! owner) nil)))
          (is (zero? @calls))
          (finally (is (= :drained (:outcome (lifecycle/retire! worker 1000))))))))))
