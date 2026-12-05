(ns gesso.assurance.example.claim-release-qualification-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-release-qualification :as release]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.release.decision :as decision]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

(defn- phases [report case]
  (mapv #(get-in report [:cases case :decisions % :status]) decision/phases))

(deftest physical-claim-four-phase-dispositions
  (fixture/with-temp-dir
   (fn [dir]
     (let [path (fixture/child-path dir "claim.js")
           _ (spit path "/* recorded fixture artifact, not compiler output */")
           _ (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
           frozen (release/freeze! path)
           obs (release/observe! frozen path)
           report (release/evaluate! frozen obs)]
       (is (= 0 (get-in obs [:counts :fail]) (get-in obs [:counts :error])))
       (is (= (vec (repeat 4 :checks-passed-only)) (phases report :valid)))
       (is (= [:checks-passed-only :blocked :not-examined :not-examined] (phases report :miswired)))
       (is (= [:blocked :not-examined :not-examined :not-examined] (phases report :broken-artifact)))
       (let [original (requirements/describe! (model/model-source))
             receipt (build/verify-generated-artifact!
                      (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)
             events (vec (take 4 (:events obs)))
             evaluate #(startup/report original receipt (:counts obs) %)]
         (is (= :passed (:selected-http-startup (evaluate events))))
         (is (= :after-pre-acquisition-check (:fault-injection (first events))))
         (doseq [i [0 1 2]]
           (is (= :failed (:selected-http-startup
                           (evaluate (update events i dissoc :fault-injection)))))))
       (is (= :stale (get-in report [:cases :broken-artifact :decisions :candidate :rows :release-check/candidate :status])))
       (doseq [case [:valid :miswired :broken-artifact]]
         (is (= 5 (count (get-in report [:cases case :required-gates]))))
         (is (= :none (get-in report [:cases case :release-authority])))
         (is (= :not-issued (get-in report [:cases case :completion-claim]))))
       (is (= :incomplete (:application-qualification report)))
       (is (= :none (:authority report)))
       (is (= :not-issued (:certificate report)))
       (is (thrown? clojure.lang.ExceptionInfo (release/evaluate! frozen (assoc obs :run-id "different"))))
       (doseq [boundary [:operation-refusal :operation-commit]]
         (let [reduced (release/evaluate! frozen (update obs :events #(vec (remove (fn [event] (= boundary (:boundary event))) %))))]
           (is (= [:checks-passed-only :checks-passed-only :checks-passed-only :blocked] (phases reduced :valid)))
           (is (= 5 (count (get-in reduced [:cases :valid :required-gates]))))))
       ;; Keep the real installation observation and counts intact, but
       ;; substitute each reported HTTP asset independently. No stale
       ;; companion may advance the selected activation decision.
       (doseq [asset ["/claim-assets/runtime.js" "/claim-assets/htmx.js" "/claim-assets/sse.js"]]
         (let [changed (release/evaluate! frozen
                         (update obs :events #(mapv (fn [event]
                                                      (if (= [:valid :served-assets] ((juxt :case :boundary) event))
                                                        (update-in event [:assets asset :size] inc)
                                                        event)) %)))]
           (is (= [:checks-passed-only :checks-passed-only :blocked :not-examined]
                  (phases changed :valid)))
           (is (= :none (get-in changed [:cases :valid :release-authority])))))
       (let [changed (release/evaluate! frozen (update obs :events #(mapv (fn [event] (cond-> event (= :operation-refusal (:boundary event)) (assoc :calls-after [:forbidden]))) %)))]
         (is (= :blocked (get-in changed [:cases :valid :decisions :completion :status]))))))))
