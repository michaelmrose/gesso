(ns gesso.assurance.operational-build-inputs-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.live.application-preflight.fixture :as fixture]))

(defn- git! [dir & args]
  (let [{:keys [exit out err]} (apply shell/sh (concat ["git"] args [:dir (str dir)]))]
    (when-not (zero? exit) (throw (ex-info "Test Git command failed." {:args args :error err})))
    out))

(defn- commit! [dir]
  (git! dir "add" ".")
  (git! dir "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-m" "Fixture"))

(deftest stale-build-refused-in-second-clean-checkout
  (fixture/with-temp-dir
   (fn [dir]
     (let [first (io/file dir "first") second (io/file dir "second")
           input "src/example.cljs"
           artifact (io/file dir "compiled.js")
           capture #(inputs/source-inputs! % ["src" "resources"])]
       (.mkdirs (io/file first "src"))
       (.mkdirs (io/file first "resources"))
       (doseq [name ["deps.edn" "bb.edn" "build.clj"]] (spit (io/file first name) "{}\n"))
       (spit (io/file first input) "(ns example) (def x 1)\n")
       (spit (io/file first "resources" "empty") "")
       (git! first "init")
       (commit! first)
       (git! dir "clone" (str first) (str second))
       (spit artifact "/* test-only emitted bytes */")
       (let [source (capture first)
             recorded {:lane :browser :source source :toolchain {:fixture true}}
             artifacts {:claim (inputs/file-identity! artifact)}
             current #(assoc recorded :source (capture second))
             report #(inputs/report! recorded (current) artifacts {:claim (inputs/file-identity! artifact)})]
         (is (= "" (git! first "status" "--porcelain") (git! second "status" "--porcelain")))
         (is (= recorded (inputs/require-current! recorded (current))))
         (is (= (inputs/fingerprint recorded) (:input-sha256 (report))))
         (is (= artifacts (:artifacts (report))))
         (spit (io/file second input) "(ns example) (def x 2)\n")
         (commit! second)
         (is (= "" (git! second "status" "--porcelain")))
         (is (not= source (capture second)))
         (is (= :stale-build-inputs (:reason (fixture/error-data report))))
         ;; Unchanged output bytes cannot rescue a stale source receipt.
         (is (= artifacts {:claim (inputs/file-identity! artifact)}))
         (spit (io/file second input) "(ns example) (def x 1)\n")
         (commit! second)
         (is (= recorded (inputs/require-current! recorded (current))))
         (spit artifact "/* different emitted bytes */")
         (is (= :stale-build-artifacts (:reason (fixture/error-data report))))
         (is (not= source (inputs/source-inputs! second ["resources" "src"])))
         (spit (io/file second "resources" "new-input") "new")
         (is (not= source (capture second)))
         (is (= :missing-input (:reason (fixture/error-data #(inputs/source-inputs! second ["missing.jar"]))))))))))

(deftest selected-build-report-is-mandatory
  (let [original (jobs/describe!)
        reports (into {} (map (fn [[id row]] [id (:reports row)])) (:jobs original))]
    (doseq [[id lane] [[:operational-job/claim-browser :browser] [:operational-job/portable-rules :node]]]
      (is (= (inputs/required-report lane) (get-in reports [id :build-inputs])))
      (is (= #{id} (:mismatched-jobs (jobs/review! (update reports id dissoc :build-inputs)))))
      (is (= #{id} (:mismatched-jobs (jobs/review! (assoc-in reports [id :build-inputs :java-feature] 21)))))
      (is (= #{id} (:mismatched-jobs (jobs/review! (assoc-in reports [id :build-inputs :alias-qualification] :qualified))))))))

(deftest executable-probe-accepts-the-resolved-path-object
  (let [java (io/file (System/getProperty "java.home") "bin"
                      (if (.startsWith (System/getProperty "os.name") "Windows") "java.exe" "java"))]
    (is (= (#'inputs/executable! java) (#'inputs/executable! (.toPath java))))))

(deftest compiler-input-identity-independent-of-diagnostic-print-settings
  (fixture/with-temp-dir
   (fn [dir]
     (.mkdirs (io/file dir "src"))
     (doseq [name ["deps.edn" "bb.edn" "build.clj"]]
       (spit (io/file dir name) "{}\n"))
     (let [source (io/file dir "src" "example.cljs")
           capture #(inputs/source-inputs! dir ["src"])
           _ (spit source "(def x 1)\n")
           original (capture)
           digest (inputs/fingerprint original)]
       (doseq [settings [{#'*print-length* 0}
                         {#'*print-level* 1}
                         {#'*print-readably* false}
                         {#'*print-dup* true}
                         {#'*print-meta* true}
                         {#'*print-namespace-maps* false}]]
         (let [observed (with-bindings settings (capture))]
           (is (= original observed))
           (is (= digest (with-bindings settings (inputs/fingerprint original))))))
       (binding [*print-length* 0]
         (let [before (capture)]
           (spit source "(def x 2)\n")
           (let [after (capture)]
             (is (not= before after))
             (is (= :stale-build-inputs
                    (:reason (fixture/error-data #(inputs/require-current! before after))))))))))))

(deftest framework-report-requires-original-executed-scenario-inventory
  (let [runtime {:algorithm :sha-256 :size 1 :digest (apply str (repeat 64 "c"))}
        responses (into {} (map (fn [[path artifact]] [path {:status 200 :artifact artifact}]))
                         (assoc (inputs/framework-webjar-assets) "/assets/gesso-live.js" runtime))
        ids (vec (sort inputs/required-framework-scenarios))
        report (inputs/framework-report runtime responses
                                        {:type :summary :test 22 :pass 22 :fail 0 :error 0}
                                        {:began ids :ended ids})]
    (is (= 22 (count ids)))
    (is (inputs/framework-matches? report))
    (doseq [bad [(dissoc report :scenarios)
                 (assoc-in report [:summary :test] 1)
                 (assoc-in report [:summary :test] 23)
                 (update-in report [:scenarios :began] pop)
                 (update-in report [:scenarios :ended] pop)
                 (update-in report [:scenarios :began] conj (first ids))
                 (assoc-in report [:scenarios :ended 0] :unrelated-test)
                 (assoc-in report [:scenarios :began 0] (second ids))
                 (assoc-in report [:summary :error] 1)]]
      (is (not (inputs/framework-matches? bad))))))
