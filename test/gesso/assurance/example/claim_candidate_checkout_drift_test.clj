(ns gesso.assurance.example.claim-candidate-checkout-drift-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed-worker]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [clojure.test :refer [deftest is]])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]))

(deftest release-refuses-real-checkout-drift-at-private-fence
  ;; Synthetic stopped Claim-only basket and matching control dispositions;
  ;; the checkout, release reassessment and installed host are real.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           path (fixture/child-path dir "claim.js")
           tracked (io/file root ".gitignore")
           original "*.js\n*.gesso-artifact.edn\n/.ygg/\n"
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))]
       (git! "init" "-q")
       (spit tracked original)
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (spit path "/* opaque test artifact */")
       (build/record-generated-artifact! browser path)
       (let [r (run/bind-checkout!
                (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                                    :observers (zipmap jobs/required-lanes (repeat {:status :available}))})
                run-fixture/run-id root)
             inventory (#'run/expected-inventory r root)
             m (assoc inventory :format :shard/jobs :version 1
                      :inventory-sha256 (#'run/inventory-sha256 inventory))
             receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
             input {:manifest m :receipts receipts
                    :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
                    :control-markers {}
                    :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                        :overall :pass :unpublished [] :jobs receipts}
                    :collection-boundary {:origin :rechecked :workspace :rechecked
                                          :worker-termination :trusted-stopped-run-premise}}
             evaluate controls/evaluate!]
         (with-redefs [controls/evaluate! (fn [& args]
                                           (update (apply evaluate args) :controls
                                                   #(into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) %)))]
           (let [attempt (run/evaluate-collected-attempt! r root input)]
             (with-redefs-fn
               {#'recovery/check-source-owned-boot!
                (fn [options _winner _before invocations & _]
                  (let [activate! host/activate-private-for-probe!
                        captured (atom nil)
                        request-status (fn [system]
                                         (with-open [client (HttpClient/newHttpClient)]
                                           (let [url (str (get-in system [host/listener-key :base-url]) "/claim-assets/runtime.js")
                                                 request (-> (HttpRequest/newBuilder (URI/create url))
                                                             (.timeout (Duration/ofSeconds 5)) .GET .build)]
                                             (.statusCode (.send client request (HttpResponse$BodyHandlers/ofString))))))]
                    (try
                      (let [error (with-redefs [host/activate-private-for-probe!
                                               (fn [system check!]
                                                 (reset! captured system)
                                                 (activate! system
                                                   (fn []
                                                     (is (= 503 (request-status system)))
                                                     (is (zero? (:cycles (lifecycle/status (get system managed-worker/handle-key)))))
                                                     ;; A real tracked checkout change after installation,
                                                     ;; immediately before the actual release recheck.
                                                     (spit tracked "# changed while fenced\n" :append true)
                                                     (check!))))]
                                    (fixture/error-data #(release-evidence/assess-activation! root r attempt options)))
                            system @captured
                            worker (get system managed-worker/handle-key)]
                        (is (= :unclean-or-foreign-checkout (:reason error)))
                        (is (some? system))
                        (is (= :stopped (:status (lifecycle/status worker))))
                        (is (zero? (:cycles (lifecycle/status worker))))
                        (is ((:drained? (get system host/listener-key))))
                        (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
                        (is (empty? @invocations)))
                      (finally (spit tracked original)))
                    (is (= r (run/bind-checkout! (:plan r) (get-in r [:binding :run-id]) root)))))}
               #(recovery/run-source-owned-claim-startup! path)))))))))
