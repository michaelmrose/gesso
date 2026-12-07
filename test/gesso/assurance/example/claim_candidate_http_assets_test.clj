(ns gesso.assurance.example.claim-candidate-http-assets-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.assurance.example.claim-boot :as boot]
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
            [clojure.test :refer [deftest is]]))

(deftest release-activation-requires-all-original-http-assets
  ;; Synthetic stopped basket; actual installed host and HTTP responses.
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
                  (let [original-shell @#'boot/shell
                        original-probe boot/probe-activation!
                        changed (atom nil)
                        altered (atom [])
                        reports (atom nil)]
                    (with-redefs-fn
                      {#'boot/shell
                       (fn [& args]
                         (let [delegate (apply original-shell args)]
                           (fn [ctx]
                             (let [response (delegate ctx)]
                               ;; Alter only actual listener requests, never
                               ;; the direct pre-traffic delegate observation.
                               (if (and (:server-port ctx) (= @changed (:uri ctx)))
                                 (do (swap! altered conj (:uri ctx))
                                     (update response :body str "/* foreign */"))
                                 response)))))
                       #'boot/probe-activation!
                       (fn [options inspect! qualify!]
                         (original-probe options
                           (fn [observe!]
                             (let [good (inspect! observe!)
                                   observed (observe!)
                                   expected (get-in observed [:installation :installation :static-assets])]
                               (is (= #{"/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"}
                                      (set (keys expected))))
                               (is (= expected (get-in good [:activation-evidence :static-assets])))
                               (is (= :checks-passed-only (get-in good [:release-evaluation :decisions :activation :status])))
                               (doseq [asset (keys expected)]
                                 (let [bad (inspect! #(update-in observed [:activation :static-assets] dissoc asset))]
                                   (is (= :blocked (get-in bad [:release-evaluation :decisions :activation :status])))
                                   (is (= :not-examined (get-in bad [:release-evaluation :decisions :completion :status])))))
                               (doseq [asset ["/claim-assets/htmx.js" "/claim-assets/sse.js"]]
                                 (reset! changed asset)
                                 (try
                                   (let [error (fixture/error-data observe!)]
                                     (is (= :activation-static-asset-mismatch (:reason error)))
                                     (is (= asset (:path error)))
                                     (is (= (get expected asset) (:expected error))))
                                   (finally (reset! changed nil))))
                               (reset! reports good)
                               good))
                           qualify!))}
                      #(release-evidence/assess-activation! root r attempt options))
                    (is (= ["/claim-assets/htmx.js" "/claim-assets/sse.js"] @altered))
                    (is (= :none (:release-authority @reports)))
                    (is (= :not-issued (:certificate @reports)))
                    (is (empty? @invocations))))}
               #(recovery/run-source-owned-claim-startup! path)))))))))
