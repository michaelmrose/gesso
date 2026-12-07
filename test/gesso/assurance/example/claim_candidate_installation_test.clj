(ns gesso.assurance.example.claim-candidate-installation-test
  (:require [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.host-probe :as host-probe]
            [gesso.live.outbox.biff :as managed-worker]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.assurance.example.claim-candidate-evidence-fixture :as candidate-fixture]
            [clojure.test :refer [deftest is]])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- check-pre-traffic-drift! [root r positive options invocations]
  (let [original-assess evidence/assess! original-start host/install-private!
        entered? (atom false) captured (atom nil)
        refusal (with-redefs [evidence/assess! (fn [& args]
                                               (cond-> (apply original-assess args)
                                                 @entered? (assoc :status :blocked)))
                             host/install-private! (fn [assembly delegate config & startup-checks]
                                           (host-probe/start-observed! original-start assembly delegate config startup-checks
                                                 (fn [system check!]
                                                   (reset! captured system)
                                                   (reset! entered? true)
                                                   (with-open [client (HttpClient/newHttpClient)]
                                                     (let [base (get-in system [host/listener-key :base-url])
                                                           request (-> (HttpRequest/newBuilder (URI/create (str base "/claim-assets/runtime.js")))
                                                                       (.timeout (Duration/ofSeconds 5)) .GET .build)]
                                                       (is (= 503 (.statusCode (.send client request (HttpResponse$BodyHandlers/ofString)))))))
                                                   (check! system))))]
                  (fixture/error-data #(release-evidence/assess-activation! root r positive options)))
        worker (get @captured managed-worker/handle-key)]
    (is (= :release-probe-pre-traffic-refused (:reason refusal)))
    (is (some? @captured))
    (is (= :stopped (:status (lifecycle/status worker))))
    (is (zero? (:cycles (lifecycle/status worker))))
    (is ((:drained? (get @captured host/listener-key))))
    (is (= 503 (:status ((:biff.ring/handler @captured) {:request-method :get :uri "/claim-assets/runtime.js"}))))
    (is (empty? @invocations))))

(deftest release-installation-and-activation-remain-diagnostic
  (candidate-fixture/with-candidate!
   (fn [{:keys [root r input options attempt path receipt]}]
     (candidate-fixture/with-matching-controls!
      (fn []
        (let [positive (attempt input)]
          (candidate-fixture/with-source-owned-boot!
           path
           (fn [host-options invocations]
                (let [installed (release-evidence/assess-installation! root r positive host-options)
                      installed-report (:release-evaluation installed)]
                  (is (= :blocked (:status installed)))
                  (is (= :retired-before-activation (:probe-lifecycle installed)))
                  (is (= :checks-passed-only (get-in installed-report [:decisions :installation :status])))
                  (is (= :subject-unavailable (get-in installed-report [:decisions :activation :blockers :subject])))
                  (is (= :not-examined (get-in installed-report [:decisions :completion :status])))
                  (is (= {:ring-status 503 :worker-status :waiting-for-activation :cycles 0}
                         (get-in installed [:installation-evidence :fence])))
                  (is (= receipt (get-in installed [:installation-evidence :browser-receipt])))
                  (is (= :matched-durable-manifest (get-in installed [:installation-evidence :installation :publication])))
                  (is (= :none (:release-authority installed) (:runtime-effect-permission installed)))
                  (is (= :not-issued (:activation-eligibility installed-report)))
                  ;; A directly inspected lexical handle cannot be used after the
                  ;; deliberate startup abort has cleaned up the installed owner.
                  (let [escaped (atom nil)
                        observed (boot/probe-installation! host-options
                                   (fn [observe!] (reset! escaped observe!) (observe!)))]
                    (is (not= (:id observed) (get-in installed [:installation-evidence :id])))
                    (is (= :installation-probe-expired
                           (try (@escaped) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
                  (check-pre-traffic-drift! root r positive host-options invocations)
                  (let [active (release-evidence/assess-activation! root r positive host-options)
                        active-report (:release-evaluation active)
                        installation (:installation-evidence active)
                        activation (:activation-evidence active)]
                    (is (= :blocked (:status active)))
                    (is (= :retired-after-activation (:probe-lifecycle active)))
                    (is (= :checks-passed-only (get-in active-report [:decisions :installation :status])
                           (get-in active-report [:decisions :activation :status])))
                    (is (= :subject-unavailable (get-in active-report [:decisions :completion :blockers :subject])))
                    (is (= (:id installation) (:id activation)))
                    (is (= (:worker-ref installation) (:worker-ref activation)))
                    (is (= (:artifact receipt) (:artifact activation)))
                    (is (= 200 (:http-status activation)))
                    (is (true? (:completed-cycle? activation)))
                    (is (= :none (:release-authority active) (:runtime-effect-permission active)))
                    (is (= :not-issued (:activation-eligibility active-report) (:completion-claim active-report))))
                  (let [escaped (atom nil)]
                    (boot/probe-activation! host-options
                      (fn [observe!] (reset! escaped observe!) (observe!)))
                    (is (= :activation-probe-expired
                           (try (@escaped) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
                  (is (thrown? clojure.lang.ExceptionInfo
                               (release-evidence/assess-installation! root r positive
                                 (assoc-in host-options [:initializer 0 2 :status] :claimed))))
             )))))))))
