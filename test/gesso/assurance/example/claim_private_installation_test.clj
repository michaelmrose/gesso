(ns gesso.assurance.example.claim-private-installation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- error-data [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- status! [client system]
  (.statusCode (.send client
                      (-> (HttpRequest/newBuilder
                           (URI/create (str (get-in system [host/listener-key :base-url])
                                            "/claim-assets/runtime.js")))
                          (.timeout (Duration/ofSeconds 5)) .GET .build)
                      (HttpResponse$BodyHandlers/ofString))))

(deftest private-installation-is-real-but-not-activation
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options _winner _before invocations & _]
       (let [starts (atom 0)
             candidate (:report (boot/prepare-candidate! options))]
         (with-redefs [host/install-private! (fn [& _] (swap! starts inc) (throw (AssertionError. "Unexpected acquisition")))]
           (is (= :invalid-host-input (reason #(boot/install-private! candidate))))
           (is (= :invalid-host-input (reason #(boot/install-private! (dissoc options :authorize-request?))))))
         (is (zero? @starts)))
       (let [owner (boot/install-private! options)
             system (:system owner)
             node (:xtdb/connectable system)
             worker (get system managed/handle-key)
             observed (boot/read-private-installation! owner)]
         (try
           (is (= :selected-private-installation-matched (:status observed)))
           (is (= :not-performed (:activation observed)))
           (is (= :not-issued (:installation-eligibility observed) (:certificate observed)))
           (is (= :none (:release-authority observed)))
           (is (= :matched-current-owned-generation (get-in owner [:installation :writer])))
           (is (= #{"/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"}
                  (set (keys (get-in observed [:installation :static-assets])))))
           (is (= (get-in observed [:installation :artifact])
                  (get-in observed [:installation :static-assets "/claim-assets/runtime.js"])))
           (is (= :unissued-private-installation (reason #(boot/read-private-installation! observed))))
           (is (= :unissued-private-installation
                  (reason #(boot/read-private-installation! (with-meta owner {:copy true})))))
           (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
           (with-open [client (HttpClient/newHttpClient)]
             (is (= 503 (status! client system)))
             (Thread/sleep 100)
             (is (= 503 (status! client system))))
           (is (= :private-activation-check-refused
                  (reason #(host/activate-private-for-probe! system (constantly false)))))
           (is (= :private-activation-owner-not-current
                  (reason #(host/activate-private-for-probe! (with-meta system {:copy true}) (constantly true)))))
           (is (= :unissued-private-installation
                  (reason #(boot/activate-private-for-probe! (with-meta owner {:copy true})))))
           (is (= :waiting-for-activation (:status (lifecycle/status worker))))
           (is (zero? (:cycles (lifecycle/status worker))))
           (is (= [{:status :open}] (xtdb/q-from node "SELECT status FROM requests")))
           (is (empty? (xtdb/q-from node "SELECT * FROM gesso_commands")))
           (is (empty? @invocations))
           (let [path (:artifact-path options) original (slurp path) starts (atom 0)]
             (try
               (spit path "/* changed candidate */" :append true)
               (is (= :candidate/browser-artifact
                      (:candidate-requirement (error-data #(boot/activate-private-for-probe! owner)))))
               (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
               (is (zero? (:cycles (lifecycle/status worker))))
               (is (= :candidate/browser-artifact
                      (:candidate-requirement (error-data #(boot/read-private-installation! owner)))))
               (with-redefs [host/install-private! (fn [& _] (swap! starts inc) (throw (AssertionError. "Unexpected acquisition")))]
                 (is (= :candidate/browser-artifact
                        (:candidate-requirement (error-data #(boot/install-private! options))))))
               (is (zero? @starts))
               (finally (spit path original))))
           (is (= observed (boot/read-private-installation! owner)))
           (finally (boot/stop! owner)))
         (is (= :stopped (:status (lifecycle/status worker))))
         (is (some? (reason #(boot/read-private-installation! owner))))
         (is (= :private-activation-owner-not-current (reason #(boot/activate-private-for-probe! owner))))
         ;; Existing ordinary startup must still work on the original store.
         (let [running (boot/start! options)]
           (try
             (is (= (get-in observed [:installation :initialization-root])
                    (get-in running [:installation :initialization-root])))
             (with-open [client (HttpClient/newHttpClient)]
               (is (= 200 (status! client (:system running)))))
             (finally (boot/stop! running))))
         (let [next-owner (boot/install-private! (assoc-in options [:worker-options :poll-ms] 50))
               next-system (:system next-owner)
               next-worker (get next-system managed/handle-key)
               next-node (:xtdb/connectable next-system)]
           (try
             (is (= :private-activation-owner-not-current (reason #(boot/activate-private-for-probe! owner))))
             (is (= :unissued-private-installation
                    (reason #(boot/activate-private-for-probe! (assoc owner :system next-system)))))
             (with-open [client (HttpClient/newHttpClient)]
               (is (= 503 (status! client next-system)))
               (is (zero? (:cycles (lifecycle/status next-worker))))
               (is (true? (boot/activate-private-for-probe! next-owner)))
               (is (= 200 (status! client next-system))))
             (is (= :private-activation-owner-not-current
                    (reason #(boot/activate-private-for-probe! next-owner))))
             (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
                   result ((completion/exercise! next-system {:helper helper :reader {"fixture-principal" "reader"}
                                                               :denied (assoc helper "fixture-gate" "no")}))
                   deadline (+ (System/nanoTime) 30000000000)]
               (is (= 200 (get-in result [:positive :http-status])))
               (is (= 403 (get-in result [:negative :http-status])))
               (loop []
                 (let [rows (xtdb/q-from next-node "SELECT * FROM gesso_live_outbox")]
                   (if (and (seq rows) (every? #(= :dispatch-accepted (:gesso.live.outbox/status %)) rows))
                     (do (is (pos? (:cycles (lifecycle/status next-worker))))
                         (is (seq rows)))
                     (if (< (System/nanoTime) deadline)
                       (do (Thread/sleep 50) (recur))
                       (is false (str "Worker failed to acknowledge: " rows)))))))
             (finally (boot/stop! next-owner))))))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))

(deftest release-probe-rechecks-artifact-at-actual-activation
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options _winner _before invocations & _]
       (let [path (:artifact-path options)
             original (slurp path)
             install! host/install-private!
             owner* (atom nil)
             escaped* (atom nil)
             inspected? (atom false)]
         (try
           (with-redefs [host/install-private!
                         (fn [& args] (let [owner (apply install! args)]
                                        (reset! owner* owner) owner))]
             (is (= :candidate/browser-artifact
                    (:candidate-requirement
                     (error-data
                      #(boot/probe-activation! options
                        (fn [_] (reset! inspected? true))
                        (fn [observe!]
                          (reset! escaped* observe!)
                          (let [{:keys [installation]} (observe!)
                                system @owner*]
                            (is (= {:ring-status 503 :worker-status :waiting-for-activation :cycles 0}
                                   (:fence installation)))
                            (with-open [client (HttpClient/newHttpClient)]
                              (is (= 503 (status! client system))))
                            ;; Change actual candidate bytes after observing the
                            ;; installed subject. Literal acceptance is not enough.
                            (spit path "/* stale during activation */" :append true)
                            true))))))))
           (finally (spit path original)))
         (let [owner @owner* worker (get owner managed/handle-key)]
           (is (some? owner))
           (is (false? @inspected?))
           (is (= :installation-probe-expired (reason #(@escaped*))))
           (is (= :stopped (:status (lifecycle/status worker))))
           (is (zero? (:cycles (lifecycle/status worker))))
           (is ((:drained? (get owner host/listener-key))))
           (is (= 503 (:status ((:biff.ring/handler owner) {:request-method :get :uri "/claim-assets/runtime.js"}))))
           (is (empty? @invocations)))
         (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
               headers {:helper helper :reader {"fixture-principal" "reader"}
                        :denied (assoc helper "fixture-gate" "no")}
               phases (atom [])
               observed (boot/probe-completion! options headers
                          (fn [observe!] (observe!))
                          (fn [observe!]
                            (swap! phases conj (observe!))
                            true))
               [installed activated] @phases]
           (is (= [#{:installation} #{:installation :activation}]
                  (mapv (comp set keys) @phases)))
           (is (= :selected-checks-passed-only (get-in installed [:installation :candidate-report :status])))
           (is (= (:installation installed) (:installation activated) (:installation observed)))
           (is (= (:activation activated) (:activation observed)))
           (is (= (get-in installed [:installation :id]) (get-in observed [:completion :id])))
           (is (= 200 (get-in activated [:activation :http-status]) (get-in observed [:completion :positive :http-status])))
           (is (= 403 (get-in observed [:completion :negative :http-status])))
           (is (true? (get-in observed [:completion :negative :retained-history-unchanged?])))
           (is (= 1 (count @invocations))))))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
