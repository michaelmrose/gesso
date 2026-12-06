(ns gesso.assurance.example.claim-checkout-binding-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.live.browser.build :as build]
            [gesso.live.application-preflight.fixture :as fixture]))

(def ^:private request {:profile-id profile/profile-id})
(def ^:private run-id "00000000-0000-0000-0000-000000000001")
(defn- reason [f] (:reason (fixture/error-data f)))

(deftest checkout-binding-derives-plan-and-browser-once
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           path (fixture/child-path dir "claim.js")
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (= 0 (:exit r)) (:err r))))
           plan (selection/freeze! (assoc request :selected-job-ids #{:claim-job/startup}
                                         :artifact-path "claim.js"))
           manifest (#'run/browser-manifest)
           freeze selection/freeze!
           derive @#'run/browser-manifest
           plans (atom 0) browsers (atom 0)]
       (git! "init" "-q")
       (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n")
       (git! "add" ".gitignore")
       (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
       (spit path "/* exact original */")
       (let [receipt (build/record-generated-artifact! manifest path)
             expected (run/bind-run! plan run-id (run/revision! root) (run/environment) receipt)
             observed (with-redefs-fn {#'selection/freeze! (fn [r] (swap! plans inc) (freeze r))
                                      #'run/browser-manifest (fn [] (swap! browsers inc) (derive))}
                        (fn [] (run/bind-checkout! plan run-id root)))]
         (prn {:plan-derivations @plans :browser-derivations @browsers})
         (is (= expected observed))
         (is (= 1 @plans))
         (is (= 1 @browsers))
         ;; Direct descriptor callers still validate the original stamp.
         (is (= :invalid-or-missing-artifact-binding
                (reason #(run/bind-run! plan run-id (run/revision! root) (run/environment) (assoc receipt :stamp {})))))
         ;; A forged plan must fail before any filesystem observation.
         (with-redefs [run/revision! (fn [_] (throw (AssertionError. "observed invalid plan")))]
           (is (= :stale-or-altered-plan
                  (reason #(run/bind-checkout! (assoc-in plan [:selection :jobs 0 :artifact-required?] false) run-id root)))))
         (spit path "changed without receipt")
         (is (thrown? clojure.lang.ExceptionInfo (run/bind-checkout! plan run-id root)))
         ;; A later checkout binding must observe a fresh valid receipt.
         (let [replacement (build/record-generated-artifact! manifest path)
               rebound (run/bind-checkout! plan run-id root)]
           (is (= replacement (get-in rebound [:binding :artifact-binding :receipt])))
           (is (not= (:binding expected) (:binding rebound)))))))))

