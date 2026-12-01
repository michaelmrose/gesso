(ns gesso.assurance.operational-installation-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-installation-inventory :as inventory]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]
            [gesso.live.outbox.host :as host]))

(deftest actual-claim-owner-inventory-and-omission
  (let [start host/start! sampled (atom nil) omitted (atom nil)]
    (with-redefs [host/start!
                  (fn [assembly delegate config]
                    (let [admission (get-in config [:mapped-writer-policy :admission])
                          observe (fn [system] (inventory/observe-claim! system assembly delegate admission))
                          check! (:pre-traffic-check! config)]
                      (when (nil? @omitted)
                        ;; An actual host with no fragment wrapper, not a modified report.
                        ;; Use a separate volatile store; the actual gate must refuse.
                        (let [result (try
                                       (start assembly delegate
                                              (-> config
                                                  (dissoc :assembled-fragments)
                                                  (assoc :xtdb-config {}
                                                         :pre-traffic-check!
                                                         (fn [system]
                                                           (inventory/require-claim! system assembly delegate admission)
                                                           true))))
                                       (catch clojure.lang.ExceptionInfo e e))]
                          (when (map? result) (host/stop! result))
                          (is (= ::inventory/incomplete-installation (:error/type (ex-data result))))
                          (reset! omitted (:report (ex-data result)))))
                      (start assembly delegate
                             (assoc config :pre-traffic-check!
                                    (fn [system]
                                      (let [report (observe system)]
                                        (reset! sampled {:system system :assembly assembly :delegate delegate :admission admission})
                                        (is (= :selected-installation-matched (:status report)))
                                        (is (= 3 (count (:observed-routes report))))
                                        (is (= 7 (count (:observed-targets report))))
                                        (is (= :current-mapped (:writer-generation report)))
                                        (is (= :not-observed (:physical-dispatch report)))
                                        (is (= :none (:authority report)))
                                        (is (= :unobserved (:host (observe (with-meta system {:copy true})))))
                                        (is (= :unobserved (:writer-generation
                                                           (inventory/observe-claim! system assembly delegate (constantly nil))))))
                                      (check! system))))))]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (is (= :matched (:host @omitted)))
    (is (= :current-mapped (:writer-generation @omitted)))
    (is (= :incomplete-or-mismatched (:status @omitted)))
    (is (= #{[:example/two-helper-claim :fragment-route :request-list]} (:missing @omitted)))
    (is (= 2 (count (:observed-routes @omitted))))
    (let [{:keys [system assembly delegate admission]} @sampled
          retired (inventory/observe-claim! system assembly delegate admission)]
      (is (= :unobserved (:host retired)))
      (is (= :unobserved (:writer-generation retired)))
      (is (= 3 (count (:missing retired))))
      (is (empty? (:observed-targets retired)))
      (is (= :not-established (:complete-writer-coverage retired))))))
