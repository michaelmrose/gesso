(ns gesso.assurance.example.claim-private-installation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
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
           (is (= :unissued-private-installation (reason #(boot/read-private-installation! observed))))
           (is (= :unissued-private-installation
                  (reason #(boot/read-private-installation! (with-meta owner {:copy true})))))
           (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
           (with-open [client (HttpClient/newHttpClient)]
             (is (= 503 (status! client system)))
             (Thread/sleep 100)
             (is (= 503 (status! client system))))
           (is (= :waiting-for-activation (:status (lifecycle/status worker))))
           (is (zero? (:cycles (lifecycle/status worker))))
           (is (= [{:status :open}] (xtdb/q-from node "SELECT status FROM requests")))
           (is (empty? (xtdb/q-from node "SELECT * FROM gesso_commands")))
           (is (empty? @invocations))
           (let [path (:artifact-path options) original (slurp path) starts (atom 0)]
             (try
               (spit path "/* changed candidate */" :append true)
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
         ;; Existing ordinary startup must still work on the original store.
         (let [running (boot/start! options)]
           (try
             (is (= (get-in observed [:installation :initialization-root])
                    (get-in running [:installation :initialization-root])))
             (with-open [client (HttpClient/newHttpClient)]
               (is (= 200 (status! client (:system running)))))
             (finally (boot/stop! running))))))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
