(ns gesso.assurance.example.claim-candidate-evidence-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]))

(deftest current-candidate-and-selected-profile-remain-diagnostic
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
           _ (spit (io/file root ".gitignore") "*.js\n*.gesso-artifact.edn\n")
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
           assess #(evidence/assess! root r % options)
           blocked (attempt input)
           d (assess blocked)
           evaluate controls/evaluate!
           ;; Substitute control dispositions ONLY for the positive aggregate
           ;; test; no actual browser observation is produced or emitted.
           matching (fn [& args]
                      (update (apply evaluate args) :controls
                              (fn [rows] (into {} (map (fn [[id row]] [id (assoc row :status :observed-match)])) rows))))]
       (is (= :blocked (:status d)))
       (is (= :strict-execution-blocked (get-in d [:blockers :profile])))
       (is (= 21 (count (get-in d [:profile :required-gates]))))
       (is (= 11 (count (get-in d [:profile :required-job-ids]))))
       (is (= (:artifact receipt) (get-in d [:candidate :artifact])))
       (is (seq (get-in d [:candidate :conditional-induction :original-open-obligations])))
       (is (thrown? clojure.lang.ExceptionInfo (assess (:gate-report blocked))))
       (is (thrown? clojure.lang.ExceptionInfo (assess (assoc-in blocked [:execution-summary :strict-status] :passed))))
       (with-redefs [controls/evaluate! matching]
         (let [positive (attempt input)
               result (assess positive)
               standalone (assess (attempt (assoc-in input [:collection-boundary :workspace] :not-observed)))
               failed (assess (attempt (assoc-in input [:supervisor-report :overall] :fail)))]
           (is (= :selected-checks-passed-only (:status result)))
           (is (= :none (:release-authority result) (:runtime-effect-permission result)))
           (is (= :not-issued (:candidate-admission result) (:certificate result)))
           (is (= :not-performed (:qualification result) (:release-evaluation result)))
           (is (= :blocked (:status standalone) (:status failed)))
           (is (= :not-observed (get-in standalone [:blockers :workspace])))
           (is (= :strict-execution-blocked (get-in failed [:blockers :profile])))
           (is (thrown? clojure.lang.ExceptionInfo
                        (evidence/assess! root r positive (assoc options :admission (induction/describe-mapped-admission admission)))))
           (let [other (fixture/child-path dir "other.js")]
             (spit other (slurp path))
             (build/record-generated-artifact! browser other)
             (is (thrown? clojure.lang.ExceptionInfo
                          (evidence/assess! root r positive (assoc options :artifact-path other)))))
           (spit path "/* substituted */")
           (build/record-generated-artifact! browser path)
           (is (thrown? clojure.lang.ExceptionInfo (assess positive)))
           (restore!)
           (spit (io/file root "untracked") "dirty")
           (is (thrown? clojure.lang.ExceptionInfo (assess positive)))))
       (is (empty? @calls))))))
