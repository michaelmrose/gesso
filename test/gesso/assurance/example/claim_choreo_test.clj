(ns gesso.assurance.example.claim-choreo-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-choreo :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.core :as choreo]
            [gesso.choreo.project :as project]
            [gesso.choreo.verify :as verify]
            [gesso.live.optimistic.choreo :as optimistic]
            [gesso.live.optimistic.protocol :as protocol]))

(defn- rejected [source candidate]
  (try (claim/require-construction! source candidate) nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest public-model-derives-command-and-recovery-construction
  (let [source (model/model-source)
        result (claim/derive! source)
        report (claim/require-construction! source result)
        direct (:command result)
        plans (:command-plans result)
        reread (:supersession result)
        recovery (get-in result [:source :recovery])]
    (is (= :request/claim (:operation report)))
    (is (= (:source-fingerprint (requirements/describe! source)) (:source-fingerprint report)))
    (is (= {:request-id "r1"} (get-in result [:source :arguments])))
    (is (= :request/claim (get-in direct [:states :gesso.live.optimistic/execute-authoritative :operation])))
    (is (= #{:browser :authority} (set (keys plans)) (choreo/roles direct)))
    (is (every? project/executable-plan? (vals plans)))
    (is (= protocol/settlement-resolutions
           (set (keys (get-in direct [:states :gesso.live.optimistic/branch-resolution :cases])))))
    (is (= #{:fixture.claim.helper-1/refuse :fixture.claim.helper-2/refuse}
           (get-in report [:outcomes :request/not-claimable :alternatives])))
    (is (= {:rejected :matched-construction} (get-in report [:outcomes :request/not-claimable :settlements])))
    (is (= #{:confirmed :reconciled :already-incorporated}
           (set (keys (get-in report [:outcomes :request/claimed :settlements])))))
    (is (= {:operation :request/claim :route {:method :post :path "/operations/request/claim" :transport :htmx}
            :command-identity :preserve-binding :execution-identity :fresh
            :mode-owner :trusted-server :required-mode :reconcile :without-record :unresolved :plan :command}
           (:commit-unknown recovery)))
    (is (not (contains? protocol/settlement-resolutions :commit-unknown)))
    (is (= #{:browser} (choreo/roles reread)))
    (is (project/executable-plan? (:supersession-plan result)))
    (is (= :presentation-only (get-in recovery [:authoritative-reread :effect])))
    (is (= :request-list (get-in reread [:states :gesso.live.optimistic/await-authoritative-reread
                                        :event-contracts optimistic/default-authoritative-observed-event
                                        :authoritative-observation :observation])))
    (is (every? #{:matched-construction} (vals (:products report))))
    (is (empty? (:blockers report)))
    (is (= :none (:authority report)))
    (is (= :not-issued (:certificate report)))))

(deftest refusal-removal-cannot-shrink-original-claim-outcomes
  (let [source (model/model-source)
        original (claim/derive! source)
        options (get-in original [:source :direct-options])
        branch [:states :gesso.live.optimistic/branch-resolution :cases]
        terminal (get-in (:command original) (conj branch :rejected))
        smaller (-> (:command original)
                    (update-in branch dissoc :rejected)
                    (update :states dissoc terminal))
        checked (verify/verify! smaller {:entry-knowledge (optimistic/command-entry-knowledge options)})
        plans (project/project-all checked)
        candidate (assoc original :command (:choreography checked) :command-plans plans)
        report (claim/compare! source candidate)]
    (is (verify/verified? checked))
    (is (every? project/executable-plan? (vals plans)))
    (is (= :missing (get-in report [:outcomes :request/not-claimable :settlements :rejected])))
    (is (= :mismatch (get-in report [:recovery :commit-unknown])))
    (is (some #{{:requirement :claim/outcomes :outcome :request/not-claimable
                 :alternatives #{:fixture.claim.helper-1/refuse :fixture.claim.helper-2/refuse}
                 :branch :rejected :status :missing :operation :request/claim}} (:blockers report)))
    (is (= (:source-fingerprint (requirements/describe! source)) (:source-fingerprint report)))
    (is (= ::claim/incomplete-construction (:error/type (rejected source candidate))))))

(deftest recovery-requirements-cannot-be-omitted-or-downgraded
  (let [source (model/model-source)
        original (claim/derive! source)
        build optimistic/supersession-choreography]
    ;; Rebuild both the graph and its verified projection under the same
    ;; faulty constructor. Product equality alone cannot detect this drift.
    (doseq [[path value]
            [[[:gesso.live.optimistic/resolve-supersession :action] :gesso.live.optimistic/resolve-settlement]
             [[:gesso.live.optimistic/branch-supersession :cases] {:confirmed :gesso.live.optimistic/return-superseded}]
             [[:gesso.live.optimistic/return-superseded :outcome] :confirmed]]]
      (with-redefs [optimistic/supersession-choreography
                    (fn [opts] (assoc-in (build opts) (into [:states] path) value))]
        (let [candidate (claim/derive! source)
              error (rejected source candidate)
              report (:report error)]
          (is (= ::claim/incomplete-construction (:error/type error)) (str path))
          (is (= :matched-construction (get-in report [:products :supersession-plan])))
          (is (= :matched-construction (get-in report [:recovery :commit-unknown])))
          (is (= :mismatch (get-in report [:recovery :authoritative-reread]))))))
    (doseq [[candidate branch status]
            [[(update-in original [:source :recovery] dissoc :commit-unknown) :commit-unknown :missing]
             [(assoc-in original [:source :recovery :commit-unknown :required-mode] :submit) :commit-unknown :mismatch]
             [(assoc-in original [:source :recovery :commit-unknown :without-record] :failed) :commit-unknown :mismatch]
             [(dissoc original :command-plans) :commit-unknown :missing]
             [(assoc-in original [:supersession :states :gesso.live.optimistic/await-authoritative-reread :events]
                        :invalid) :authoritative-reread :mismatch]
             [(dissoc original :supersession-plan) :authoritative-reread :missing]]]
      (let [report (claim/compare! source candidate)]
        (is (= status (get-in report [:recovery branch])))
        (is (some #{{:requirement :claim/recovery :branch branch :status status :operation :request/claim}}
                  (:blockers report)))
        (is (= (:source-fingerprint (requirements/describe! source)) (:source-fingerprint report)))
        (is (= ::claim/incomplete-construction (:error/type (rejected source candidate))))))))

(deftest paired-description-and-construction-reuse-only-one-source-check
  (let [source (model/model-source)
        describe requirements/describe!
        expected-description (describe source)
        expected-construction (claim/derive! source)
        calls (atom [])]
    (with-redefs [requirements/describe! (fn [model]
                                          (swap! calls conj model)
                                          (describe model))]
      (is (= {:original expected-description :construction expected-construction}
             (claim/describe-and-derive! source)))
      (is (= [source] @calls))
      (is (= expected-construction (claim/derive! source)))
      (is (= [source source] @calls))
      (let [changed (assoc source :outcome-declarations {})]
        (is (= ::requirements/invalid-source
               (try (claim/describe-and-derive! changed) nil
                    (catch clojure.lang.ExceptionInfo e (:error/type (ex-data e))))))
        (is (= [source source changed] @calls)))
      (is (= expected-construction (claim/derive! source)))
      (is (= [source source (assoc source :outcome-declarations {}) source] @calls)))))
