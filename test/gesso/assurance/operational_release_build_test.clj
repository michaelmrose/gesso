(ns gesso.assurance.operational-release-build-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile-managed-inventory-test :as inventory]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as claim-jobs]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-release-build :as release]
            [gesso.assurance.operational-release-applicability :as applicability]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-portable-rules :as portable]
            [gesso.assurance.operational-execution-plan-test :as fixtures]
            [gesso.assurance.wire-edn :as wire]
            [gesso.live.application-preflight.fixture :as fixture])
  (:import [java.nio.file Files]))

(defn- rehash [report snapshot]
  (let [artifacts (get-in report [:build-inputs :artifacts])
        binding (get-in report [:build-inputs :run-fingerprint])]
    (assoc report :build-inputs (assoc (inputs/report! snapshot snapshot artifacts artifacts)
                                      :run-fingerprint binding))))

(deftest checked-in-dependency-configuration-matches-reviewed-release-pin
  ;; Exercise the real checkout, not the synthetic pins used below. A
  ;; deps.edn edit must be reviewed before the native launcher can build.
  (let [observed (:sha256 (inputs/file-identity! "deps.edn"))]
    (is (= @#'release/deps-pin observed)
        "Review the exact dependency configuration and all three compiler bases before updating the pin.")))

(deftest release-requires-exact-reviewed-bases-and-current-bound-inputs
  ;; Small synthetic lane manifests test the real comparator and issuer.
  ;; Actual reviewed archive digests are exercised separately on each lane.
  (let [node portable/job-id browser :operational-job/claim-browser
        framework inputs/framework-job-id
        revision (apply str (repeat 40 "a"))
        binding0 {:run-fingerprint "release-cut" :revision revision :operational-job-fingerprint "inventory"}
        compiler (providers/expected-report binding0 :compiler)
        jar {:size 100 :sha256 (get-in compiler [:artifacts :cljs 2])}
        cp-entry [[:external "/fixture/cljs.jar"] [:file jar]]
        adapter-entry [[:checkout "vendor/biff-xtdb/src"]
                       [:directory {:files 5 :sha256 (apply str (repeat 64 "e"))}]]
        alter-adapter #(update-in % [:source :classpath]
                                  (fn [entries]
                                    (mapv (fn [[id :as entry]]
                                            (if (= id (first adapter-entry))
                                              (update-in entry [1 1 :files] inc) entry))
                                          entries)))
        add-compiler (fn [report]
                       (assoc (rehash report (update-in (get-in report [:build-inputs :snapshot])
                                                       [:source :classpath] conj cp-entry adapter-entry))
                              :compiler-provider compiler))
        browsed (add-compiler (#'fixtures/synthetic-reports {:binding binding0} browser))
        node-report (add-compiler (#'fixtures/synthetic-reports {:binding binding0} node))
        n (get-in node-report [:build-inputs :snapshot])
        b (get-in browsed [:build-inputs :snapshot])
        r (-> n (assoc :lane :release :declared-aliases [:dev])
              (update-in [:toolchain] dissoc :node)
              (update-in [:source :classpath] #(vec (remove (fn [[id _]] (= id [:checkout "test"])) %))))
        receipt (assoc-in (get-in browsed [:assembly-receipts :claim]) [:artifact :digest] (apply str (repeat 64 "d")))
        binding (assoc binding0 :artifact-binding {:path "target/claim.js" :receipt receipt})
        report (release/record revision r receipt)
        deps (get-in r [:source :configuration 0 1 :sha256])
        pins (into {} (map (fn [s] [(:lane s) (release/basis-identity s)])) [r n b])
        framework-row (fixtures/synthetic-framework-marker {:binding binding})
        join (inputs/browser-join binding browsed (get-in framework-row [:reports :framework-browser]))
        gate (fn [id] {:status :passed :lane (if (= framework id) :chromium :jvm) :selected? true
                       :correlation :correlated-exit :receipt-status :passed})
        controls (set (keys (:controls (profile/describe!))))
        profile-report {:binding binding :status :selected-checks-passed-only
                        :required-job-ids claim-jobs/required-job-ids :required-gates controls
                        :job-gates (zipmap claim-jobs/required-job-ids (map gate claim-jobs/required-job-ids))
                        :gates (merge (zipmap controls (repeat {:status :passed}))
                                      {:claim-control/current-installation {:status :passed :observation {:facts {:receipt receipt}}}
                                       :claim-control/strict-browser-settlement {:status :passed :observation {:facts {:startup {:receipt receipt}}}}})}
        marker (fn [id] [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                         (str (namespace id) "-" (name id))])
        reports (fn [id] (into (marker id) [0 :reports]))
        exit (fn [id] [:candidate-evidence :collected-attempt :operational-exits :jobs id])
        combined [:candidate-evidence :execution-summary :combined-selected]
        assessment (-> {:binding binding :requirements {:required-evidence #{[:packet 62] [:packet 59]}}
                        :candidate-evidence {:binding binding :profile profile-report
                                             :candidate {:status :selected-checks-passed-only :artifact (:artifact receipt) :browser-stamp (:stamp receipt)}
                                             :release-build report
                                             :collected-attempt {:binding binding :gate-report profile-report}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-claim-jobs claim-jobs/required-job-ids
                                                                                    :required-claim-controls controls
                                                                                    :required-supplement-jobs jobs/required-job-ids
                                                                                    :claim-job-blockers {} :claim-control-blockers {}
                                                                                    :supplement-job-blockers {} :boundary-blockers #{}
                                                                                    :browser-join join}}}}
                       (assoc-in (marker framework) [framework-row])
                       (assoc-in [:candidate-evidence :collected-attempt :jobs "claim-job-browser-framework"]
                                 {:status :correlated-exit :receipt {:status :passed :exit-code 0}
                                  :observation {:binding binding}}))
        assessment (reduce (fn [a [id rows]]
                             (-> a (assoc-in (marker id) [{:binding binding :job-id id :reports rows}])
                                 (assoc-in (exit id) {:correlation :correlated-exit :receipt-status :passed
                                                      :observation-report :matched})))
                           assessment (assoc (into {} (for [id jobs/required-job-ids]
                                                        [id (#'fixtures/synthetic-reports {:binding binding} id)]))
                                             node node-report browser browsed))
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        mutate-node (fn [f] (update-in assessment (reports node)
                                     (fn [report] (rehash report (f (get-in report [:build-inputs :snapshot]))))))
        alter-release (fn [f] (assoc-in assessment [:candidate-evidence :release-build]
                                      (release/record revision (f r) receipt)))]
    (is (not (release/reviewed-basis? :release r)))
    (with-redefs-fn {#'release/basis-pins pins #'release/deps-pin deps
                     #'custody/qualify! (constantly {:workspace-custody :independently-qualified})}
      (fn []
        (is (every? true? (map #(release/reviewed-basis? (:lane %) %) [r n b])))
        (is (release/reviewed-inputs-match? r n b))
        (doseq [[r1 n1 b1] [[nil n b]
                             [r (update-in n [:source :classpath] pop) b]
                             [r n (update-in b [:source :classpath] (comp vec reverse))]
                             [r (assoc-in n [:toolchain :java-version] "25.0.3") b]
                             [r n (assoc-in b [:toolchain :java :bytes :size] 3)]
                             [r (update-in n [:source :classpath 0 1 1 :files] inc) b]
                             [r n (assoc-in b [:source :configuration 1 1 :size] 2)]
                             [r (alter-adapter n) b]
                             [r n (alter-adapter b)]]]
          (is (not (release/reviewed-inputs-match? r1 n1 b1))))
        (is (release/matches? binding report node-report browsed))
        (is (not= (:artifact receipt) (get-in browsed [:assembly-receipts :claim :artifact])))
        (is (= #{[:packet 62]} (qualify assessment)))
        (let [tree (second (second (first (filter #(= [:checkout "src"] (first %)) (get-in r [:source :classpath])))))
              cut {:scope :reviewed-issuer-source-v1 :revision revision :run-fingerprint (:run-fingerprint binding)
                   :source-tree tree :resources (zipmap applicability/issuer-resources (repeat jar))}
              proof {:catalog-fingerprint (str "sha256:" (apply str (repeat 64 "a")))
                     :induction-fingerprint (str "sha256:" (apply str (repeat 64 "b")))
                     :original-open-obligations {:claim/accept #{:open}}
                     :open-obligations nil :open-premises nil
                     :transaction-authority :none :runtime-induction-gating :not-established}
              lifecycle :operational-job/writer-isolation-lifecycle
              path (conj (reports lifecycle) :release-applicability)
              applicability-report {:scope :reviewed-release-applicability-v1 :source cut :conditional-induction proof
                                    :tests (zipmap applicability/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
              all (-> assessment (assoc-in path applicability-report)
                      (assoc-in [:candidate-evidence :issuer-source] cut)
                      (assoc-in [:candidate-evidence :candidate :conditional-induction] proof)
                      (assoc-in [:requirements :required-evidence] #{[:packet 62] [:packet 36]}))]
          (with-redefs [run/managed-execution-matched? (constantly true)]
            (is (= 9 (count applicability/required-test-ids)))
            (is (= #{[:packet 62] [:packet 36]} (qualify all)))
            (doseq [bad [(update-in all [:candidate-evidence] dissoc :issuer-source)
                         (assoc-in all [:candidate-evidence :issuer-source :revision] "foreign")
                         (assoc-in all (into path [:source :run-fingerprint]) "foreign")
                         (update-in all (into path [:source :resources]) dissoc (first applicability/issuer-resources))
                         (assoc-in all (into path [:source :source-tree :sha256]) "foreign")
                         (update-in all (conj path :tests) dissoc (first applicability/required-test-ids))
                         (assoc-in all (into path [:conditional-induction :induction-fingerprint]) "foreign")
                         (assoc-in all [:candidate-evidence :candidate :conditional-induction :original-open-obligations] {})
                         (assoc-in all [:candidate-evidence :candidate :conditional-induction :transaction-authority] :granted)]]
              (is (= #{[:packet 62]} (qualify bad))))
            (with-redefs [run/managed-execution-matched? (constantly false)]
              (is (= #{[:packet 62]} (qualify all))))))
        (doseq [bad [(mutate-node #(update-in % [:source :classpath] pop))
                     (mutate-node #(update-in % [:source :classpath] conj cp-entry))
                     (mutate-node #(update-in % [:source :classpath] (comp vec reverse)))
                     (mutate-node #(assoc-in % [:source :classpath 3 1 1 :size] 101))
                     (mutate-node #(assoc-in % [:source :configuration 0 1 :sha256] (apply str (repeat 64 "b"))))
                     (mutate-node #(assoc-in % [:source :classpath 0 1 1 :files] 2))
                     (mutate-node #(assoc-in % [:toolchain :java-version] "25.0.3"))
                     (mutate-node #(assoc-in % [:toolchain :java :bytes :size] 3))
                     (mutate-node alter-adapter)
                     (alter-release alter-adapter)
                     (alter-release #(assoc-in % [:source :configuration 1 1 :size] 2))
                     (alter-release #(update-in % [:source :classpath] conj cp-entry))
                     (assoc-in assessment [:candidate-evidence :release-build :revision] (apply str (repeat 40 "b")))
                     (assoc-in assessment [:candidate-evidence :release-build :snapshot-sha256] "foreign")
                     (assoc-in assessment [:candidate-evidence :release-build :receipt] (get-in browsed [:assembly-receipts :claim]))
                     (update-in assessment [:candidate-evidence] dissoc :release-build)
                     (assoc-in assessment [:candidate-evidence :candidate :artifact] (:artifact (get-in browsed [:assembly-receipts :claim])))
                     (update-in assessment (conj combined :required-claim-jobs) disj :claim-job/startup)
                     (update-in assessment [:candidate-evidence :profile :gates] dissoc :claim-control/wrong-target)
                     (assoc-in assessment (marker :operational-job/claim-orders) [])
                     (update-in assessment (conj combined :required-supplement-jobs) disj :operational-job/claim-orders)
                     (assoc-in assessment (conj combined :boundary-blockers) #{:incomplete-supervised-execution})
                     (assoc-in assessment (conj combined :claim-job-blockers) {:claim-job/startup :failed})
                     (assoc-in assessment (marker framework) [])
                     (assoc-in assessment (marker node) [])
                     (assoc-in assessment (conj (exit browser) :receipt-status) :failed)
                     (update-in assessment (reports node) dissoc :compiler-provider)
                     (assoc-in assessment [:requirements :required-evidence] #{[:packet 59]})]]
          (is (= #{} (qualify bad))))
        (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
          (is (= #{} (qualify assessment))))
        ;; Moving identical external JAR bytes does not alter the basis.
        (is (= (release/basis-identity n)
               (release/basis-identity (assoc-in n [:source :classpath 3 0 1] "/relocated/cljs.jar"))))))))

(deftest release-build-refuses-unsafe-or-occupied-outputs-before-compilation
  ;; Real Git checkout and output paths. Stub only the compiler and input
  ;; observation to establish whether the actual builder reaches emission.
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           old-root (System/getProperty "user.dir")
           target (io/file root "target")
           link (io/file target "alias")
           dangling (io/file target "dangling.js")
           receipt (io/file target "receipt.js.gesso-artifact.edn")
           calls (atom [])
           reason (fn [path] (:reason (fixture/error-data #(release/build! path))))]
       (spit (io/file root ".gitignore") "/target/\n/partial.js\n")
       (#'inventory/commit! root)
       (.mkdirs target)
       (.mkdirs (io/file target "real"))
       (spit receipt "retain original receipt")
       (spit (io/file target "artifact.js") "retain original artifact")
       (spit (io/file target "sidecar.js.release-inputs.edn") "retain original sidecar")
       (spit (io/file target "file-parent") "not a directory")
       (try
         (Files/createSymbolicLink (.toPath link) (.toPath (io/file target "real"))
                                   (make-array java.nio.file.attribute.FileAttribute 0))
         (Files/createSymbolicLink (.toPath dangling) (.toPath (io/file target "absent"))
                                   (make-array java.nio.file.attribute.FileAttribute 0))
         (System/setProperty "user.dir" root)
         (with-redefs [inputs/observe! (constantly {})
                       release/reviewed-basis? (constantly true)
                       boot/build-browser! (fn [path]
                                             (swap! calls conj path)
                                             (throw (ex-info "Compiler reached" {:reason :compiler-entered})))]
           (doseq [path [(str (io/file target "absolute.js")) "target/../escape.js"
                         "target//double.js" "target/alias/claim.js"
                         "target/dangling.js" "target/file-parent/claim.js"]]
             (is (= :unsafe-release-output-path (reason path)) path))
           (doseq [path ["target/artifact.js" "target/receipt.js" "target/sidecar.js"]]
             (is (= :release-output-exists (reason path)) path))
           (doseq [path ["unignored.js" "partial.js"]]
             (is (= :release-output-not-ignored (reason path)) path))
           (is (empty? @calls))
           (is (= :compiler-entered (reason "target/fresh.js")))
           (is (= 1 (count @calls)))
           (is (= "retain original receipt" (slurp receipt))))
         (finally
           (System/setProperty "user.dir" old-root)
           (Files/deleteIfExists (.toPath link))
           (Files/deleteIfExists (.toPath dangling))))))))

(deftest release-sidecar-must-still-match-the-checkout
  (fixture/with-temp-dir
   (fn [dir]
     (doseq [path ["src" "resources" "target" "vendor/biff-xtdb/src"]] (.mkdirs (io/file dir path)))
     (doseq [path ["deps.edn" "bb.edn" "build.clj"]] (spit (io/file dir path) "{}\n"))
     (spit (io/file dir "src" "example.cljs") "(ns example)\n")
     (spit (io/file dir "vendor/biff-xtdb/src" "adapter.clj") "(ns adapter)\n")
     (let [binding0 {:run-fingerprint "release-cut" :revision (apply str (repeat 40 "a"))}
           fixture-report (#'fixtures/synthetic-reports {:binding binding0} :operational-job/claim-browser)
           snapshot (-> (get-in fixture-report [:build-inputs :snapshot])
                        (assoc :lane :release :declared-aliases [:dev]
                               :source (inputs/source-inputs! dir ["src" "resources" "vendor/biff-xtdb/src"]))
                        (update :toolchain dissoc :browser-launcher))
           receipt (get-in fixture-report [:assembly-receipts :claim])
           binding (assoc binding0 :artifact-binding {:path "target/claim.js" :receipt receipt})
           report (release/record (:revision binding) snapshot receipt)
           file (io/file dir (release/record-path "target/claim.js"))
           read! #(release/read-current! (.getCanonicalPath dir) binding)]
       (with-redefs-fn {#'release/basis-pins {:release (release/basis-identity snapshot)}
                        #'release/deps-pin (get-in snapshot [:source :configuration 0 1 :sha256])}
         (fn []
           (is (nil? (read!)))
           (spit file (wire/encode report))
           (is (= report (read!)))
           (spit file (str (wire/encode report) " {}"))
           (is (nil? (read!)))
           (spit file (wire/encode report))
           (spit (io/file dir "vendor/biff-xtdb/src" "adapter.clj") "(ns substituted-adapter)\n")
           (is (nil? (read!)))
           (spit (io/file dir "vendor/biff-xtdb/src" "adapter.clj") "(ns adapter)\n")
           (is (= report (read!)))
           (spit (io/file dir "src" "example.cljs") "(ns substituted)\n")
           (is (nil? (read!)))))))))

(deftest actual-issuer-resource-cut-and-live-conditional-proof
  (let [root (System/getProperty "user.dir")
        binding {:revision (apply str (repeat 40 "a")) :run-fingerprint "issuer-cut"}
        cut (applicability/observe! root binding)
        mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admitted (induction/build-inductive-mapped-admission! mapped)
        proof (applicability/proof-cut (induction/require-current-mapped-admission! admitted mapped))
        candidate {:issuer-source cut :candidate {:conditional-induction proof}
                   :release-build {:snapshot {:source (inputs/source-inputs! root ["src"])}}}
        report {:scope :reviewed-release-applicability-v1 :source cut :conditional-induction proof
                :tests (zipmap applicability/required-test-ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}]
    (is (= 17 (count (:resources cut))))
    (is (contains? (:resources cut) "gesso/assurance/operational_test_floors.clj"))
    (is (= cut (applicability/observe! root binding)))
    (is (applicability/matches? binding candidate report))
    (is (= proof (applicability/proof-cut (induction/require-current-mapped-admission! admitted mapped))))
    (fixture/with-temp-dir
     (fn [dir]
       (.mkdirs (io/file dir "src"))
       (is (nil? (applicability/candidate-observation dir binding)))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (induction/require-current-mapped-admission! admitted (dissoc mapped :target-map))))))
