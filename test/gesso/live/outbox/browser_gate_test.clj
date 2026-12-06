(ns gesso.live.outbox.browser-gate-test
  "v2113: fail-closed browser-gate orchestration and reason classification.

   These are JVM unit tests and do NOT count as real Chromium convergence."
  (:require [clojure.test :as t :refer [deftest is]]
            [gesso.live.outbox.browser-gate :as gate]
            [gesso.live.outbox.claim-physical-test :as claim]
            [gesso.live.outbox.claim-http-fixture :as http]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.core :as live]
            [gesso.live.progression.http :as progression-http]
            [clojure.string :as str]))

(defn- reason [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo error
         (:reason (ex-data error)))))

(deftest classify-browser-navigation-policy-and-other-failures-test
  (is (= :managed-navigation-block
         (gate/navigation-failure-reason
          (ex-info "Outer exception"
                   {}
                   (RuntimeException.
                    "net::ERR_BLOCKED_BY_ADMINISTRATOR at 127.0.0.1")))))
  (is (= :navigation-failed
         (gate/navigation-failure-reason
          (RuntimeException. "net::ERR_CONNECTION_REFUSED"))))
  (is (= :navigation-failed
         (gate/navigation-failure-reason
          (ex-info "Timeout" {:reason :timeout})))))

(deftest refused-environment-never-runs-browser-test-test
  (let [browser-called? (atom false)]
    (with-redefs [gate/preflight! (fn [] (throw (ex-info "Browser is blocked"
                                                     {:reason :managed-navigation-block})))
                  gate/run-browser! (fn [] (reset! browser-called? true))]
      (is (= :managed-navigation-block (reason #(gate/execute! :browser))))
      (is (false? @browser-called?)))))

(deftest ready-environment-still-requires-real-browser-test-pass-test
  (let [called (atom 0)]
    (with-redefs [gate/preflight! (fn [] {:status :environment-ready
                                          :browser-convergence-verified? false})
                  gate/run-browser! (fn [] (swap! called inc)
                                      {:test 1 :pass 20 :fail 0 :error 0})]
      (let [result (gate/execute! :browser)]
        (is (= :browser-convergence-passed (:status result)))
        (is (true? (:browser-convergence-verified? result)))
        (is (= 1 (:test (:results result))))
        (is (= 1 @called))))
    (with-redefs [gate/preflight! (fn [] {:status :environment-ready})
                  gate/run-browser! (fn [] (throw (ex-info "Browser test failed"
                                                         {:reason :assertion-failure})))]
      (is (= :assertion-failure (reason #(gate/execute! :browser)))))))

(deftest readiness-and-preflight-never-claim-browser-convergence-test
  (let [browser-called? (atom false)]
    (with-redefs [gate/preflight! (fn [] {:status :environment-ready
                                          :browser-convergence-verified? false})
                  gate/run-browser! (fn [] (reset! browser-called? true))
                  gate/run-readiness! (fn [] {:test 4 :pass 66 :fail 0 :error 0})]
      (let [preflight (gate/execute! :preflight)
            readiness (gate/execute! :readiness)]
        (is (= :environment-ready (:status preflight)))
        (is (false? (:browser-convergence-verified? preflight)))
        (is (= :http-readiness-passed (:status readiness)))
        (is (false? (:browser-convergence-verified? readiness)))
        (is (= 4 (get-in readiness [:results :test])))
        (is (false? @browser-called?))))
    (is (= :invalid-mode (reason #(gate/execute! :skip-browser))))))

(deftest zero-or-failing-browser-selection-cannot-be-success-test
  (with-redefs [gate/preflight! (fn [] {:status :environment-ready})
                gate/run-browser! (fn [] {:test 0 :pass 0 :fail 0 :error 0})]
    (is (= :assertion-failure (reason #(gate/execute! :browser)))))
  (with-redefs [gate/preflight! (fn [] {:status :environment-ready})
                gate/run-browser! (fn [] {:test 1 :pass 0 :fail 1 :error 0})]
    (is (= :assertion-failure (reason #(gate/execute! :browser)))))
  (with-redefs [gate/preflight! (fn [] {:status :unexpected})
                gate/run-browser! (fn [] (throw (AssertionError. "must not run")))]
    (is (= :browser-preflight-not-ready
           (reason #(gate/execute! :browser)))))
  (with-redefs [gate/run-readiness! (fn [] {:test 0 :pass 0 :fail 0 :error 0})]
    (is (= :assertion-failure (reason #(gate/execute! :readiness))))))


(deftest readiness-selection-requires-every-selected-case-test
  (let [observed (atom [])
        count-test! (fn [] (t/inc-report-counter :test)
                            (t/inc-report-counter :pass))]
    (with-redefs [t/test-vars (fn [vars]
                               (swap! observed into (mapv #(symbol (str (ns-name (:ns (meta %))))
                                                                 (str (:name (meta %)))) vars))
                               (doseq [_ vars] (count-test!)))]
      (let [result (gate/run-readiness!)]
        (is (= 13 (:test result)))
        (is (= 13 (:pass result)))
        (is (= @observed (mapv :case (:cases result))))
        (is (every? #(= {:test 1 :pass 1 :fail 0 :error 0}
                        (dissoc % :case)) (:cases result))))
      (is (= 13 (count (distinct @observed))))
      (is (every? (set @observed)
                  '[gesso.live.outbox.http-fragment-test/assembled-streams-share-capacity-and-use-original-model-policy
                    gesso.live.outbox.http-fragment-test/installed-model-command-recovers-submitted-transaction-without-replay-write
                    gesso.live.outbox.frontier-recovery-test/submitted-receipt-survives-cycle-interruption-and-rescan-test
                    gesso.live.outbox.browser-restart-test/http-sse-reopens-persistent-xtdb-after-host-kill-test
                    gesso.assurance.example.physical-single-node-session-test/actual-jetty-requests-require-server-issued-session-and-csrf
                    gesso.assurance.example.physical-single-node-durable-live-test/managed-worker-delivers-protected-http-writes-without-manual-processing
                    gesso.assurance.example.physical-single-node-durable-live-test/managed-worker-scope-retirement-precedes-provider-close-on-exception
                    gesso.assurance.example.physical-single-node-durable-live-test/closed-application-reopens-persisted-reservation-and-recovers-pending-intent
                    gesso.live.outbox.claim-physical-test/distinct-claim-commands-contend-for-one-primary-assignment])))
    ;; Positive but incomplete test counts used to satisfy the gate.
    (with-redefs [t/test-vars (fn [vars]
                               (doseq [_ (butlast vars)] (count-test!)))]
      (is (= :assertion-failure (reason gate/run-readiness!)))
      (is (= :assertion-failure (reason gate/run-browser!))))
    ;; A test can execute yet produce no assertions. Even with earlier
    ;; positive counts, that case must fail closed and name the missing evidence.
    (let [n (atom 0)]
      (with-redefs [t/test-vars (fn [_]
                                 (t/inc-report-counter :test)
                                 (when (= 1 (swap! n inc))
                                   (t/inc-report-counter :pass)))]
        (let [data (try (gate/run-readiness!) nil
                        (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= :assertion-failure (:reason data)))
          (is (= (second @observed) (:case data)))
          (is (= {:test 1 :pass 0 :fail 0 :error 0} (:results data)))
          (is (= 2 @n)))))))

(deftest assertion-free-summary-cannot-authorize-gate-test
  (with-redefs [gate/run-readiness! (constantly {:test 11 :pass 0 :fail 0 :error 0})
                gate/preflight! (constantly {:status :environment-ready})
                gate/run-browser! (constantly {:test 4 :pass 0 :fail 0 :error 0})]
    (is (= :assertion-failure (reason #(gate/execute! :readiness))))
    (is (= :assertion-failure (reason #(gate/execute! :browser))))))

(deftest claim-selection-is-mode-bound-and-required-test
  (let [modes (atom [])
        claim-var #'claim/distinct-claim-commands-contend-for-one-primary-assignment
        case-id 'gesso.live.outbox.claim-physical-test/distinct-claim-commands-contend-for-one-primary-assignment]
    (with-redefs [t/test-vars (fn [vars]
                               (doseq [v vars]
                                 (when (= claim-var v)
                                   (swap! modes conj claim/*claim-browser-observer?*))
                                 (t/inc-report-counter :test)
                                 (t/inc-report-counter :pass)))]
      (let [http (binding [claim/*claim-browser-observer?* true] (gate/run-readiness!))
            browser (binding [claim/*claim-browser-observer?* false] (gate/run-browser!))]
        (is (= [false true] @modes))
        (is (= 13 (:test http)))
        (is (= 5 (:test browser)))
        (is (= 1 (count (filter #(= case-id (:case %)) (:cases http)))))
        (is (= 1 (count (filter #(= case-id (:case %)) (:cases browser)))))))
    (with-redefs [t/test-vars (fn [vars]
                               (doseq [v vars :when (not= claim-var v)]
                                 (t/inc-report-counter :test)
                                 (t/inc-report-counter :pass)))]
      (doseq [run [gate/run-readiness! gate/run-browser!]]
        (let [data (try (run) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= :assertion-failure (:reason data)))
          (is (= case-id (:case data)))
          (is (= {:test 0 :pass 0 :fail 0 :error 0} (:results data))))))))

(deftest restart-selection-retains-independent-physical-browser-obligation-test
  (let [http-id 'gesso.live.outbox.browser-restart-test/http-sse-reopens-persistent-xtdb-after-host-kill-test
        browser-id 'gesso.live.outbox.browser-restart-test/browser-survives-physical-host-jvm-kill-and-reopens-persistent-xtdb-test
        case-id (fn [v] (symbol (str (ns-name (:ns (meta v))))
                                (str (:name (meta v)))))]
    (with-redefs [t/test-vars (fn [vars]
                               (doseq [_ vars]
                                 (t/inc-report-counter :test)
                                 (t/inc-report-counter :pass)))]
      (let [http (mapv :case (:cases (gate/run-readiness!)))
            browser (mapv :case (:cases (gate/run-browser!)))]
        (is (= 1 (count (filter #{http-id} http))))
        (is (not-any? #{browser-id} http))
        (is (= 1 (count (filter #{browser-id} browser))))
        (is (not-any? #{http-id} browser))))
    (doseq [[run missing] [[gate/run-readiness! http-id]
                           [gate/run-browser! browser-id]]]
      (with-redefs [t/test-vars (fn [vars]
                                 (doseq [v vars :when (not= missing (case-id v))]
                                   (t/inc-report-counter :test)
                                   (t/inc-report-counter :pass)))]
        (let [data (try (run) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (is (= :assertion-failure (:reason data)))
          (is (= missing (:case data)))
          (is (= {:test 0 :pass 0 :fail 0 :error 0} (:results data))))))))

(deftest claim-shell-serves-the-selected-self-initializing-artifact
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "claim-browser.js")
           bytes "/* selected application artifact */"
           basis :basis/selected
           page {:node [:section {:id "request-list-l1"}] :basis basis :open? false}
           request (fn [uri] {:request-method :get :uri uri})
           _ (spit path bytes)]
       (with-redefs [live/model-fragment-panel (fn [& _] [:div {} [:div {}] [:div {}]])
                     http/with-claim-control (fn [node & _] node)]
         (let [shell (http/shell-handler nil nil (constantly true) (constantly nil) (constantly page) path)
               body (:body (shell (request "/claim-observer")))]
           (is (= bytes (:body (shell (request "/claim-assets/runtime.js")))))
           (is (= 404 (:status (shell (request "/claim-assets/bootstrap.js")))))
           (is (str/includes? body "/claim-assets/runtime.js"))
           (is (not (str/includes? body "/claim-assets/bootstrap.js")))
           (is (str/includes? body (str progression-http/initial-document-attribute "=\""
                                        (progression-http/encode-initial-document "request-list-l1" basis) "\"")))))))))
