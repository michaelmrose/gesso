(ns gesso.assurance.operational-rendered-source-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-rendered-source :as surface]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-startup-observation :as startup]))

(deftest independent-surface-floor-refuses-reduced-or-changed-declarations
  (let [binding {:run-fingerprint "surface-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (surface/observe! binding))]
    (is (= surface/required-inventory observed))
    (is (= 19 (count surface/required-test-ids)))
    (is (= 5 (count surface/consumers)))
    (doseq [bad [(update observed :claim dissoc :control)
                 (update-in observed [:claim :reader :static-assets] dissoc "/claim-assets/sse.js")
                 (update-in observed [:claim :reader :page-surface :scripts] pop)
                 (assoc-in observed [:claim :reader :page-surface :recovery-control :type] "submit")
                 (assoc-in observed [:claim :reader :acquisition-policies :read-only] :automatic)
                 (assoc-in observed [:claim :reader :target-id] "foreign")
                 (assoc-in observed [:reservation :page] "/foreign")
                 (update-in observed [:reservation :routes] dissoc :slot/release)
                 (update-in observed [:reservation :samples] disj [:reserved :slot/release])]]
      (with-redefs [surface/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (surface/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (surface/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest rendered-source-issuer-requires-each-current-observation-boundary
  ;; Test the new join with real inventory and report comparison; physical
  ;; startup and the established report consumers are isolated seams.
  (let [binding {:run-fingerprint "rendered-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty surface/duty]
        job :operational-job/claim-acquisition
        marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers "operational-job-claim-acquisition"]
        receipt [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        path (into marker [0 :reports :rendered-source])
        report (assoc (surface/observe! binding) :tests (zipmap surface/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        facts {:receipt :fixture}
        profile {:gates {:claim-control/current-installation {:observation {:facts facts}}}}
        floor (requirements/describe!)
        assessment (-> {:binding binding :requirements (assoc floor :required-evidence #{duty})
                        :candidate-evidence {:binding binding :profile profile
                                             :collected-attempt {:binding binding :gate-report profile}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker [{:binding binding :job-id job :reports {:rendered-source report}}])
                       (assoc-in receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}))
        joins [#'admission/original-construction-matched? #'admission/original-installed-adoption-matched?
               #'admission/original-live-acquisition-matched? #'admission/original-browser-effects-matched?
               #'admission/original-command-recovery-matched? #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort surface/required-test-ids))]
    (is (surface/original-duty? floor))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})
                            #'startup/matches? (fn [b f] (and (= b binding) (= f facts)))})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc surface/duty)
                     (update-in assessment [:requirements :source-duty-consumers surface/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (update-in assessment (into path [:inventory :claim :reader]) dissoc :page-surface)
                     (update-in assessment (into path [:inventory :reservation :samples]) disj [:reserved :slot/release])
                     (update-in assessment (conj path :tests) dissoc test-id)
                     (assoc-in assessment (into path [:tests test-id :pass]) 0)
                     (assoc-in assessment (into path [:tests test-id :error]) 1)
                     (assoc-in assessment marker [])
                     (assoc-in assessment (conj receipt :receipt-status) :failed)
                     (assoc-in assessment [:candidate-evidence :profile] {})
                     (-> assessment (assoc-in [:candidate-evidence :profile] {})
                         (assoc-in [:candidate-evidence :collected-attempt :gate-report] {}))]]
          (is (= #{} (qualify bad))))
        (doseq [v joins]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))))))
