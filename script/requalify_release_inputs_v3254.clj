(require '[clojure.edn :as edn] '[clojure.java.io :as io] '[clojure.string :as str] '[clojure.test :as t]
 '[gesso.assurance.operational-build-inputs :as inputs] '[gesso.assurance.example.claim-boot :as boot]
 '[gesso.assurance.example.claim-qualification :as qualification] '[gesso.assurance.example.claim-startup-observation :as startup]
 '[gesso.assurance.example.claim-model :as model] '[gesso.assurance.example.claim-requirements :as requirements]
 '[gesso.live.browser.build :as build] '[gesso.live.browser.entrypoint :as entrypoint] '[gesso.live.application-preflight.fixture :as fixture])
(defn mark! [label x] (println label (pr-str x)) (flush) x)
(t/deftest fresh-build-requalification
 (let [[artifact-path archive-root report-dir] *command-line-args*
       original-deps (edn/read-string (slurp (io/file archive-root "metadata/deps.edn")))
       current-deps (edn/read-string (slurp "deps.edn"))
       archive-aliases (slurp (io/file archive-root "metadata/info.txt"))
       cp (str/split (System/getProperty "java.class.path") #":")
       expected-cp (mapv (fn [p] (str (.getCanonicalFile (io/file (if (str/starts-with? p "deps/") archive-root ".") p))))
                         (str/split (str/trim (slurp (io/file archive-root "metadata/relocated-classpath.txt"))) #":"))
       observe #(inputs/observe! :browser "/usr/bin/chromium")
       before (observe)
       verify #(build/verify-generated-artifact! (entrypoint/compile-browser-assembly! (boot/browser-declaration)) artifact-path)
       source (io/file "src/gesso/assurance/example/claim_browser.cljs") original (slurp source)
       changed (str/replace original "gesso.example.claim.unresolved.v1" "gesso.example.claim.unresolved.v2")
       requirements-before (requirements/describe! (model/model-source)) companions-before (inputs/framework-webjar-assets)]
   (t/is (str/includes? archive-aliases "aliases=:dev:test\n"))
   (t/is (= (dissoc original-deps :aliases) (dissoc current-deps :aliases)))
   (t/is (= (select-keys (:aliases original-deps) [:dev :test]) (select-keys (:aliases current-deps) [:dev :test])))
   (t/is (= expected-cp cp))
   (t/is (= 270 (count cp)))
   (t/is (not= original changed))
   (t/is (every? some? (vals companions-before)))
   (spit (io/file report-dir "snapshot-before.edn") (pr-str before))
   (mark! "BEFORE" {:inputs (inputs/fingerprint before) :classpath (inputs/fingerprint (get-in before [:source :classpath])) :configuration (get-in before [:source :configuration])})
   (let [built (boot/build-browser! artifact-path) artifacts {:claim (:artifact built)}
         report #(inputs/report! before (observe) artifacts {:claim (:artifact (verify))})]
     (t/is (= built (verify)))
     (t/is (= :matched (:artifact-binding (report))))
     (mark! "BUILT" (:artifact built))
     (let [observed (qualification/qualify! artifact-path) served (last (:observations observed))]
       (spit (io/file report-dir "startup.edn") (pr-str observed))
       (mark! "SERVED" (select-keys observed [:selected-http-startup :counts :artifact :browser-requirements]))
       (t/is (= :passed (:selected-http-startup observed)))
       (t/is (startup/served-assets-match? (:artifact built) (:assets served)))
       (t/is (= built (verify)))
       (t/is (= :matched (:artifact-binding (report))))
       (try
         (spit source changed)
         (let [current (observe) reason (:reason (fixture/error-data #(inputs/report! before current artifacts {:claim (:artifact (verify))})))]
           (spit (io/file report-dir "snapshot-changed.edn") (pr-str current))
           (t/is (= :stale-build-inputs reason))
           (t/is (= built (verify)))
           (t/is (= requirements-before (requirements/describe! (model/model-source))))
           (t/is (= companions-before (inputs/framework-webjar-assets)))
           (t/is (startup/served-assets-match? (:artifact built) (:assets served)))
           (t/is (= (:toolchain before) (:toolchain current)))
           (t/is (= (get-in before [:source :configuration]) (get-in current [:source :configuration])))
           (let [old (get-in before [:source :classpath]) new (get-in current [:source :classpath])
                 differences (mapv first (filter (fn [[a b]] (not= a b)) (map vector old new)))]
             (t/is (= [[:checkout "src"]] (mapv first differences)))
             (mark! "CHANGED" {:reason reason :input (inputs/fingerprint current) :changed-classpath (mapv first differences)})))
         (finally (spit source original)))
       (t/is (= before (observe)))
       (t/is (= :matched (:artifact-binding (report))))
       (mark! "RESTORED" (inputs/fingerprint (observe)))))))
(let [summary (t/run-tests 'user)]
 (mark! "SUMMARY" summary) (shutdown-agents)
 (System/exit (if (and (= 1 (:test summary)) (pos? (:pass summary)) (zero? (+ (:fail summary) (:error summary)))) 0 1)))
