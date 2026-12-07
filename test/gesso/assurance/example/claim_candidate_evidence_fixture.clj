(ns gesso.assurance.example.claim-candidate-evidence-fixture
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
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
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]
            [clojure.test :refer [is]]))

(defn with-candidate! [exercise!]
  ;; Each partition owns a fresh checkout, artifact, admission and receipts.
  ;; Supervisor/control dispositions are synthetic, not managed evidence.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (str dir)
           git! (fn [& args]
                  (let [r (apply shell/sh (concat ["git"] args [:dir root]))]
                    (is (zero? (:exit r)) (:err r))))
           calls (atom [])
           mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           admission (induction/build-inductive-mapped-admission! mapped)
           path (fixture/child-path dir "claim.js")
           options {:executor #(swap! calls conj %) :principal-fn (constantly fixture/trusted-principal)
                    :may-read? (constantly true) :may-claim? (constantly true)
                    :csrf-for (constantly "token") :mapped-source mapped
                    :admission admission :artifact-path path}
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))
           restore! #(do (spit path "/* original */") (build/record-generated-artifact! browser path))
           _ (git! "init" "-q")
           _ (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n/.ygg/\n")
           _ (git! "add" ".gitignore")
           _ (git! "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture")
           receipt (restore!)
           r (run/bind-checkout!
              (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                                  :observers (zipmap jobs/required-lanes (repeat {:status :available}))})
              run-fixture/run-id root)
           inventory (#'run/expected-inventory r root)
           m (assoc inventory :format :shard/jobs :version 1 :inventory-sha256 (#'run/inventory-sha256 inventory))
           receipts (mapv #(#'run-fixture/receipt m % 0) (:jobs m))
           input {:manifest m :receipts receipts
                  :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs m))
                  :control-markers {}
                  :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 m)
                                      :overall :pass :unpublished [] :jobs receipts}
                  :collection-boundary {:origin :rechecked :workspace :rechecked
                                        :worker-termination :trusted-stopped-run-premise}}
           attempt #(run/evaluate-collected-attempt! r root %)
           assess #(evidence/assess! root r % options)]
       (exercise! {:dir dir :root root :calls calls :mapped mapped
                   :admission admission :path path :options options
                   :browser browser :restore! restore! :receipt receipt
                   :r r :input input :attempt attempt :assess assess})
       (is (empty? @calls))))))

(defn with-matching-controls! [exercise!]
  ;; Substitute only control dispositions; do not emit browser evidence.
  (let [evaluate controls/evaluate!
        matching (fn [& args]
                   (update (apply evaluate args) :controls
                           (fn [rows] (into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) rows))))]
    (with-redefs [controls/evaluate! matching]
      (exercise!))))

(defn with-source-owned-boot! [path exercise!]
  ;; Preserve actual host, strict publication executor and startup fixture.
  ;; Only the test exercise body is replaced, as in the original test.
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [host-options _winner _before invocations & _]
       (exercise! host-options invocations))}
    #(recovery/run-source-owned-claim-startup! path)))
