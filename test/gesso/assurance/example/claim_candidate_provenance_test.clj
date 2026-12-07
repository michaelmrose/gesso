(ns gesso.assurance.example.claim-candidate-provenance-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-managed-collection-test :as managed-fixture]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-profile-run-test :as run-fixture]
            [gesso.assurance.operational-acceptance-jobs :as operational-jobs]
            [gesso.assurance.operational-job-observation :as operational-observation]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.subject :as subject]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.assurance.example.claim-candidate-evidence-fixture :as candidate-fixture]
            [clojure.test :refer [deftest is]]))

(defn- check-managed-current! [root r input options]
  ;; Real disk collection with a synthetic supervisor report, not Ygg.
  (let [m-input (#'managed-fixture/managed-input root r 1 input)
        source (:managed-source m-input)
        basket (io/file (managed/basket-path root source))
        source-file (io/file basket "source.edn")
        report (:supervisor-report m-input)
        shell! shell/sh]
    (.mkdirs (io/file basket "results"))
    (.mkdirs (io/file basket "logs"))
    (spit (io/file basket "jobs.edn") (pr-str (:manifest m-input)))
    (spit source-file (pr-str source))
    (doseq [{:keys [id log] :as row} (:receipts m-input)]
      (spit (io/file basket "results" (str id ".edn")) (pr-str row))
      (spit (io/file basket log)
            (apply str (map #(str "GESSO-ASSURANCE-EXECUTION " (pr-str %) "\n")
                            (get-in m-input [:exit-markers id])))))
    (with-redefs [shell/sh (fn [& args]
                             (if (= ["shard" "report"] (vec (take 2 args)))
                               {:exit 0 :out (pr-str report) :err ""}
                               (apply shell! args)))]
      (let [collected (run/collect! r root (str basket))
            result (evidence/assess! root r collected options)]
        (is (= source (get-in result [:supervisor :managed-source])))
        (is (= :blocked (:status result)))
        (is (= :not-observed (get-in result [:blockers :workspace])))
        (is (= :incomplete (get-in result [:retained-workspaces :status])))
        (is (= :workspace-absent (get-in result [:retained-workspaces :workspaces 0 :observation])))
        (is (= :not-observed (get-in result [:retained-workspaces :historical-worker-custody])))
        (is (= :incomplete (get-in result [:worker-records :status])))
        (is (every? #(= :worker-record-missing (:observation %)) (get-in result [:worker-records :jobs])))
        (is (= :not-observed (get-in result [:worker-records :worker-termination])))
        (is (= :blocked (:status (release-evidence/assess-activation! root r collected options))))
        (spit source-file (pr-str (update-in source [:preflight :duration-ms] inc)))
        (is (= :managed-basket-changed
               (:reason (fixture/error-data #(evidence/assess! root r collected options)))))))))

(defn- check-isolation-release-diagnostic! [root options]
  ;; Synthetic stopped-run reports exercise real reconstruction and the
  ;; release diagnostic, not managed execution or a live isolation match.
  (let [id :operational-job/writer-isolation-lifecycle
        r (run/bind-checkout!
           (selection/freeze! {:profile-id profile/profile-id :artifact-path "claim.js"
                               :observers (zipmap jobs/required-lanes (repeat {:status :available}))
                               :selected-operational-job-ids #{id}})
           run-fixture/run-id root)
        inventory (#'run/expected-inventory r root)
        manifest (assoc inventory :format :shard/jobs :version 1
                        :inventory-sha256 (#'run/inventory-sha256 inventory))
        receipts (mapv #(#'run-fixture/receipt manifest % 0) (:jobs manifest))
        job (first (filter #(= id (get-in % [:unit :profile-job-id])) (:jobs manifest)))
        shard-id (:id job)
        row (operational-observation/observation {:binding (:binding r) :job-id id} id
              (get-in (operational-jobs/describe!) [:jobs id :reports]))
        input {:manifest manifest :receipts receipts
               :exit-markers (into {} (map (fn [j] [(:id j) [(#'run-fixture/marker r j 0)]])) (:jobs manifest))
               :control-markers {} :operational-markers {shard-id [row]}
               :supervisor-report {:format :shard/report :version 1 :inventory-sha256 (:inventory-sha256 manifest)
                                   :overall :pass :unpublished [] :jobs receipts}
               :collection-boundary {:origin :rechecked :workspace :rechecked
                                     :worker-termination :trusted-stopped-run-premise}}
        assess (fn [in] (let [attempt (run/evaluate-collected-attempt! r root in)]
                          (with-redefs [boot/probe-activation! (fn [& _] (throw (AssertionError. "unexpected activation")))]
                            (release-evidence/assess-activation! root r attempt options))))]
    (is (some? row))
    (doseq [[in expected] [[input :matched-historical-fixture]
                           [(assoc input :operational-markers {}) :unobserved]
                           [(assoc-in input [:operational-markers shard-id 0 :reports :lifecycle :retained-retired]
                                      :matched) :mismatched]]]
      (let [result (assess in) diagnostic (:writer-isolation-evidence result)]
        (is (= expected (:status diagnostic)))
        (is (= id (:job-id diagnostic)))
        (is (= (get-in r [:binding :run-fingerprint]) (:run-fingerprint diagnostic)))
        (is (= :historical-installed-fixture-only (:scope diagnostic)))
        (is (= :not-qualified (:current-deployment diagnostic)))
        (is (= :not-performed (:live-scope-match diagnostic) (:premise-acceptance diagnostic)
               (:qualification diagnostic)))
        (is (= :none (:release-authority diagnostic) (:runtime-effect-permission diagnostic)
               (:release-authority result)))
        (is (= :not-issued (:certificate diagnostic)))
        (is (= :blocked (:status result)))
        (is (= :operational-execution-blocked (get-in result [:candidate-evidence :blockers :profile])))
        (is (= :not-examined (get-in result [:release-evaluation :decisions :activation :status])))))))

(defn- check-original-source-release! [root r attempt options]
  (let [path [:plan :selection :source-inventory]
        original (source/describe!)
        omitted [:example/reservation :command-route :slot/release]
        substituted [:example/reservation :invariant :slot/at-most-one-claim]
        fingerprint (fn [id interface]
                      (:fingerprint (subject/describe-subject
                                      {:kind :application :id id :interface interface})))
        ;; Rehash a coordinated reduced proposal. A consistent caller digest
        ;; must not be allowed to replace the original source denominator.
        rebind (fn [proposed]
                 (let [inventory (assoc proposed :fingerprint
                                         (fingerprint :operational-profile/selected-source-inventory-v3
                                                      (select-keys proposed [:entries :source-owners :unresolved-source-duties])))
                       plan (assoc-in (dissoc (:plan r) :plan-fingerprint)
                                      [:selection :source-inventory] inventory)
                       plan (assoc plan :plan-fingerprint (fingerprint profile/profile-id plan))
                       binding (assoc (dissoc (:binding r) :run-fingerprint)
                                      :plan-fingerprint (:plan-fingerprint plan)
                                      :operational-source-fingerprint (:fingerprint inventory))]
                   (assoc r :plan plan :binding
                          (assoc binding :run-fingerprint (run/binding-fingerprint binding)))))
        reduced (rebind (update original :entries dissoc omitted))
        changed (rebind (assoc-in original [:entries substituted] [:literal true]))
        fail (fn [& _] (throw (AssertionError. "unexpected host probe")))]
    (is (= (:fingerprint original) (get-in r [:binding :operational-source-fingerprint])))
    (with-redefs [boot/probe-installation! fail boot/probe-activation! fail boot/probe-completion! fail]
      (doseq [[bad field expected] [[(update-in r [:plan :selection] dissoc :source-inventory)
                                    :missing (set (keys (:entries original)))]
                                   [reduced :missing #{omitted}]
                                   [changed :mismatched #{substituted}]
                                   [(rebind (update original :source-owners dissoc omitted)) :missing #{}]
                                   [(rebind (update original :unresolved-source-duties dissoc :claim-deployment)) :missing #{}]
                                   [(assoc-in r (conj path :fingerprint) "foreign") :missing #{}]
                                   [(assoc-in r [:binding :operational-source-fingerprint] "foreign") :missing #{}]]
              entry [release-evidence/assess! release-evidence/assess-installation!
                     release-evidence/assess-activation!
                     (fn [root bound attempt options]
                       (release-evidence/assess-completion! root bound attempt options {}))]]
        (let [error (fixture/error-data #(entry root bad attempt options))]
          (is (= :original-source-inventory-mismatch (:reason error)))
          (is (= expected (get-in error [:source-inventory-report field])))))
      (with-redefs [reservation/surface (assoc reservation/surface :fragment-route "/changed-source")]
        (let [error (fixture/error-data #(release-evidence/assess-activation! root r attempt options))]
          (is (= :original-source-inventory-mismatch (:reason error)))
          (is (contains? (get-in error [:source-inventory-report :mismatched])
                         [:example/reservation :fragment-route :reservation-slot])))))))

(deftest candidate-rechecks-original-source-and-managed-custody
  (candidate-fixture/with-candidate!
   (fn [{:keys [root options r input attempt]}]
     (check-isolation-release-diagnostic! root options)
     (check-original-source-release! root r (attempt input) options)
     (check-managed-current! root r input options))))
