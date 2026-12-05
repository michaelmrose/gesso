(ns gesso.assurance.operational-installation-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-installation-inventory :as inventory]
            [gesso.assurance.operational-writer-ingress :as ingress]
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
                                        (let [writers (:writer-ingress report)]
                                          (is (= :current (:owner writers)))
                                          (is (= :current-mapped (:adapter-policy writers)))
                                          (is (= :mapped-initializer (:bootstrap writers)))
                                          (is (= #{:request/claim} (:operation-executors writers)))
                                          (is (= :present (:raw-owner-connectable writers)))
                                          (is (= :present (:principal-callback writers) (:delegate-callback writers)))
                                          (is (every? (:explicit-config-callbacks writers)
                                                      [[:pre-traffic-check!] [:mapped-writer-policy :observe!]
                                                       [:assembled-operations :authorize-request?]
                                                       [:assembled-fragments :resolve-id]
                                                       [:assembled-sse :session-authorized?]]))
                                          (is (= :not-established (:complete-writer-coverage writers)))
                                          (is (= :none (:authority writers))))
                                        (let [strict (ingress/compare-config-callbacks! system assembly delegate config)
                                              scoped (inventory/require-claim-config-callbacks! system assembly delegate config)]
                                          (is (= :incomplete-or-mismatched (:status strict)))
                                          (is (= #{[:pre-traffic-check!]} (:mismatched strict)))
                                          (is (= :matched (:status scoped)))
                                          (is (= #{[:pre-traffic-check!]} (:excluded-paths scoped)))
                                          (is (not (contains? (:observed scoped) [:pre-traffic-check!])))
                                          (is (= :not-established (:callback-body-exclusion scoped))))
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
      (is (= :not-established (:complete-writer-coverage retired)))
      (is (= :unobserved (get-in retired [:writer-ingress :owner])))
      (is (= #{} (get-in retired [:writer-ingress :explicit-config-callbacks])))
      (is (= #{} (get-in retired [:writer-ingress :operation-executors])))
      (is (= :unobserved (get-in retired [:writer-ingress :raw-owner-connectable]))))))

(deftest reviewed-ingress-retains-lifecycle-and-bypass-duties
  (let [entries (ingress/reviewed-entry-points)]
    (is (= #{:model-plan :adapter :manifest :mapped-initializer :reservation-bootstrap
             :reservation-operation :lease :acknowledgment :owner-lifecycle :history-callbacks
             :raw-provider :alternate-jdbc :biff-provider :mediated-diagnostic :diagnostic-provider :external-storage}
           (set (keys entries))))
    (is (= {:sources '[gesso.model.resolution-observation/execute-physical!]
            :phase :any :duty :mediate}
           (:mediated-diagnostic entries)))
    (is (not (some #{'gesso.model.resolution-observation/execute-physical!}
                   (get-in entries [:diagnostic-provider :sources]))))
    (doseq [id [:raw-provider :alternate-jdbc :biff-provider :diagnostic-provider]]
      (is (= :exclude-unmediated-access (get-in entries [id :duty]))))
    (doseq [[id {:keys [sources]}] entries source sources]
      (is (if (namespace source)
            (let [n (symbol (namespace source))]
              (require n)
              (var? (ns-resolve n (symbol (name source)))))
            (class? (Class/forName (str source)))) [id source]))))

(deftest selected-claim-refuses-extra-installed-config-callback
  (let [start host/start! starts (atom 0) calls (atom 0)
        foreign (fn [] (swap! calls inc))
        error (with-redefs [host/start!
                            (fn [assembly delegate config]
                              ;; The fixture first exercises a deliberately wrong
                              ;; source; change only the subsequent valid startup.
                              (start assembly delegate
                                     (cond-> config
                                       (= 2 (swap! starts inc))
                                       (assoc-in [:rules-context :foreign-callback] foreign))))]
                (try (fixture/check-source-owned-claim-startup-with-recorded-artifact!)
                     nil
                     (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= 2 @starts))
    (is (= ::inventory/config-callback-mismatch (:error/type error)))
    (is (= #{[:rules-context :foreign-callback]} (get-in error [:report :unexpected])))
    (is (= :current (get-in error [:report :owner])))
    (is (= #{[:pre-traffic-check!]} (get-in error [:report :excluded-paths])))
    (is (= :not-established (get-in error [:report :callback-body-exclusion])))
    (is (zero? @calls))))
