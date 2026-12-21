(ns gesso.assurance.operational-claim-deployment-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-claim-deployment :as deployment]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-startup-observation :as startup]))

(deftest independent-deployment-floor-refuses-reduced-or-changed-declarations
  (let [binding {:run-fingerprint "deployment-review" :operational-source-fingerprint inventory/source-fingerprint}
        observed (:inventory (deployment/observe! binding))]
    (is (= deployment/required-inventory observed))
    (is (= 7 (count deployment/required-test-ids)))
    (is (= 3 (count deployment/consumers)))
    (doseq [bad [(update-in observed [:access :helpers] disj "helper-2")
                 (assoc-in observed [:access :reader] :foreign)
                 (assoc-in observed [:roles :authority-role] :browser)
                 (update observed :protected-rows disj [:memberships "helper-2"])
                 (update observed :journal-slots disj [:journal-slot "helper-2" :request/claim])
                 (update-in observed [:initial-condition :readers] disj :journal/two)
                 (assoc-in observed [:initial-condition :expression] [:literal true])]]
      (with-redefs [deployment/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (deployment/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (deployment/observe! (assoc binding :operational-source-fingerprint "foreign"))))))

(deftest claim-deployment-issuer-requires-each-current-observation-boundary
  ;; Test the new join with real inventory and report comparison; physical
  ;; startup and the established report consumers are isolated seams.
  (let [binding {:run-fingerprint "deployment-run" :operational-source-fingerprint inventory/source-fingerprint}
        duty [:source-duty deployment/duty]
        job :operational-job/claim-acquisition
        marker [:candidate-evidence :collected-attempt :attempt-input :operational-markers "operational-job-claim-acquisition"]
        receipt [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        path (into marker [0 :reports :claim-deployment])
        report (assoc (deployment/observe! binding) :tests (zipmap deployment/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0})))
        facts {:receipt :fixture}
        gate {:status :passed :control-status :observed-match :observation {:binding binding :facts facts}}
        profile {:gates {:claim-control/current-installation gate :claim-control/wrong-initializer gate}}
        floor (requirements/describe!)
        assessment (-> {:binding binding :requirements (assoc floor :required-evidence #{duty})
                        :candidate-evidence {:binding binding :profile profile
                                             :collected-attempt {:binding binding :gate-report profile}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker [{:binding binding :job-id job :reports {:claim-deployment report}}])
                       (assoc-in receipt {:correlation :correlated-exit :receipt-status :passed :observation-report :matched}))
        joins [#'admission/original-construction-matched? #'admission/original-installed-adoption-matched?
               #'admission/original-host-lifecycle-matched? #'run/managed-execution-matched?]
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        test-id (first (sort deployment/required-test-ids))]
    (is (deployment/original-duty? floor))
    (with-redefs-fn (merge (zipmap joins (repeat (constantly true)))
                           {#'custody/qualify! (constantly {:workspace-custody :independently-qualified})
                            #'startup/matches? (fn [b f] (and (= b binding) (= f facts)))})
      (fn []
        (is (= #{duty} (qualify assessment)))
        (is (= #{} (qualify (assoc-in assessment [:requirements :required-evidence] #{}))))
        (doseq [bad [(update-in assessment [:requirements :source-duties] dissoc deployment/duty)
                     (update-in assessment [:requirements :source-duty-consumers deployment/duty] pop)
                     (assoc-in assessment (conj path :run-fingerprint) "foreign")
                     (assoc-in assessment (conj path :source-fingerprint) "foreign")
                     (update-in assessment (into path [:inventory :access :helpers]) disj "helper-2")
                     (assoc-in assessment (into path [:inventory :initial-condition :expression]) [:literal true])
                     (update-in assessment (conj path :tests) dissoc test-id)
                     (assoc-in assessment (into path [:tests test-id :pass]) 0)
                     (assoc-in assessment (into path [:tests test-id :error]) 1)
                     (assoc-in assessment marker [])
                     (assoc-in assessment (conj receipt :receipt-status) :failed)
                     (assoc-in assessment [:candidate-evidence :profile] {})
                     (reduce (fn [a p] (assoc-in a (into p [:gates :claim-control/wrong-initializer :status]) :blocked)) assessment
                             [[:candidate-evidence :profile] [:candidate-evidence :collected-attempt :gate-report]])
                     (reduce (fn [a p] (assoc-in a (into p [:gates :claim-control/wrong-initializer :observation :binding]) {})) assessment
                             [[:candidate-evidence :profile] [:candidate-evidence :collected-attempt :gate-report]])
                     (reduce (fn [a p] (assoc-in a (into p [:gates :claim-control/wrong-initializer :observation :facts]) {})) assessment
                             [[:candidate-evidence :profile] [:candidate-evidence :collected-attempt :gate-report]])
                     (-> assessment (assoc-in [:candidate-evidence :profile] {})
                         (assoc-in [:candidate-evidence :collected-attempt :gate-report] {}))]]
          (is (= #{} (qualify bad))))
        (doseq [v joins]
          (with-redefs-fn {v (constantly false)} #(is (= #{} (qualify assessment)))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))))))

(deftest reference-root-refuses-altered-initializer-and-effect-evidence
  (let [source-id "fixture" checked {:catalog-fingerprint "catalog" :case-fingerprint "case" :initialization-fingerprint "init"}
        root (merge checked {:scope :selected-initialization-root :source-id source-id
                             :manifest-envelope :matched :initialization-envelope :matched
                             :physical-correspondence :checked-supplied-projection
                             :manifest-tx-id 0 :initialization-tx-id 1 :system-time (java.time.Instant/now)
                             :authority :none :certificate :not-issued})
        paths #{[:pre-traffic-check!] [:mapped-writer-policy :observe!]
                [:assembled-operations :authorize-request?] [:assembled-fragments :resolve-id]
                [:assembled-sse :session-authorized?]}
        installed {:status :matched :phase :installed-config :authority :none :certificate :not-issued}
        deployment (assoc installed :scope :selected-claim-deployment-config :different-fields #{}
                          :generated-publication-rules :excluded :effective-config-correspondence :not-established)
        provider (assoc installed :scope :selected-claim-provider-config
                        :physical-provider-correspondence :not-established)
        callbacks {:scope :selected-claim-deployment-callbacks :status :matched :owner :current
                   :required paths :observed paths :excluded-paths #{} :missing #{} :unexpected #{} :mismatched #{}
                   :publication-selection :matched :callback-body-exclusion :not-established
                   :authority :none :certificate :not-issued}
        installation {:source-id source-id :initialization-root root :authority :none :certificate :not-issued
                      :effect-bindings {:status :matched :authority :none :certificate :not-issued
                                        :bindings (zipmap [:executor :principal :reader :dispatch :initializer] (repeat :matched))
                                        :initializer-scope :selected-mapped-policy :deployment-config deployment
                                        :provider-config provider :config-callbacks callbacks}}
        matches? #(deployment/reference-installation-matches? deployment/reference-initializer source-id checked %)]
    (is (matches? installation))
    (is (not (deployment/reference-installation-matches? (pop deployment/reference-initializer) source-id checked installation)))
    (doseq [bad [(assoc-in installation [:initialization-root :source-id] "foreign")
                 (assoc-in installation [:initialization-root :initialization-fingerprint] "foreign")
                 (assoc-in installation [:initialization-root :initialization-envelope] :missing)
                 (assoc-in installation [:initialization-root :initialization-tx-id] 0)
                 (update-in installation [:initialization-root] dissoc :system-time)
                 (assoc-in installation [:effect-bindings :bindings :principal] :unobserved)
                 (update-in installation [:effect-bindings :bindings] dissoc :initializer)
                 (assoc-in installation [:effect-bindings :deployment-config :status] :mismatched)
                 (assoc-in installation [:effect-bindings :config-callbacks :status] :mismatched)
                 (assoc-in installation [:effect-bindings :initializer-scope] :no-mapped-initializer)
                 (assoc-in installation [:effect-bindings :deployment-config :phase] :pre-acquisition)
                 (assoc-in installation [:effect-bindings :deployment-config :different-fields] #{:mapped-writer-policy})
                 (assoc-in installation [:effect-bindings :provider-config :phase] :pre-acquisition)
                 (assoc-in installation [:effect-bindings :provider-config :authority] :granted)
                 (assoc-in installation [:effect-bindings :config-callbacks] {:status :matched})
                 (assoc-in installation [:effect-bindings :config-callbacks :owner] :unobserved)
                 (assoc-in installation [:effect-bindings :config-callbacks :mismatched] #{[:mapped-writer-policy :observe!]})
                 (assoc-in installation [:effect-bindings :config-callbacks :observed] (conj paths [:foreign]))
                 (assoc-in installation [:effect-bindings :config-callbacks :excluded-paths] #{[:pre-traffic-check!]})
                 (assoc-in installation [:effect-bindings :config-callbacks :certificate] :issued)
                 (assoc installation :authority :granted)]]
      (is (not (matches? bad))))
    (doseq [path paths]
      (is (not (matches? (assoc-in installation [:effect-bindings :config-callbacks]
                                   (assoc callbacks :required (disj paths path) :observed (disj paths path)))))
          path))))
