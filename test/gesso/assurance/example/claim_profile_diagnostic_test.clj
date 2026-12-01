(ns gesso.assurance.example.claim-profile-diagnostic-test
  (:require [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-requirements-test :as actual]))

(deftest failed-construction-control-retains-business-diagnostic
  (let [job-id :claim-job/requirements
        control-id :claim-control/missing-operation
        r (run/bind-run! (selection/freeze! (assoc fixture/request :selected-job-ids #{job-id}))
                         fixture/run-id fixture/revision (run/environment))
        m (#'fixture/manifest r)
        job (first (:jobs m))
        observe (fn [broken?]
                  (let [records (atom [])
                        counters (ref t/*initial-report-counters*)]
                    (binding [t/*report-counters* counters t/*test-out* (java.io.StringWriter.)]
                      (with-redefs-fn (cond-> {#'controls/emit! (fn [& args]
                                                                 (swap! records conj (apply controls/observation
                                                                                           {:binding (:binding r) :job-id job-id} args)))}
                                         broken? (assoc #'boot/require-original-assembly! requirements/compare-prepared!))
                        #(actual/observe-original-construction-and-missing-operation-refusal)))
                    {:records @records :counts @counters}))
        good (observe false)
        bad (observe true)
        evaluate (fn [records exit]
                   (let [correlation (run/correlate! r fixture/root m [(#'fixture/receipt m job exit)]
                                                     {(:id job) [(#'fixture/marker r job exit)]})]
                     (report/report! r correlation {(:id job) records})))
        passed (evaluate (:records good) 0)
        failed (evaluate (:records bad) 1)
        detail (get-in failed [:blocker-details control-id])
        absent (get-in (evaluate [] 1) [:blocker-details control-id])]
    (is (zero? (get-in good [:counts :fail])))
    (is (pos? (get-in bad [:counts :fail])))
    (is (zero? (get-in bad [:counts :error])))
    (is (= 2 (count (:records good)) (count (:records bad))))
    (is (= :passed (get-in passed [:gates control-id :status])))
    (is (= :failed (:status detail)))
    (is (= :request/claim (:operation detail)))
    (is (= :boundary/application-preflight (:expected-boundary detail) (:observed-boundary detail)))
    (is (nil? (:refusing-boundary detail)))
    (is (= {:outcome :refused :executor-calls 0} (:expected-effect detail)))
    (is (= {:outcome :accepted :refusal nil :executor-calls 0} (:observed-effect detail)))
    (is (= 'gesso.assurance.example.claim-requirements/surface-declaration (get-in detail [:declaration-location :var])))
    (is (= 'gesso.assurance.example.claim-boot/require-original-assembly! (get-in detail [:enforcement-location :var])))
    (is (= [:operation] (get-in detail [:declaration-location :path])))
    (is (re-find #"returned instead of refusing" (:message detail)))
    (is (re-find #"Restore the original construction coverage check" (:repair detail)))
    (is (nil? (:observed-effect absent)))
    (is (not= (:repair detail) (:repair absent)))
    (is (= 21 (count (:required-gates passed)) (count (:required-gates failed))))
    (is (= :none (:release-authority failed)))
    (is (= :not-issued (:certificate failed)))))
