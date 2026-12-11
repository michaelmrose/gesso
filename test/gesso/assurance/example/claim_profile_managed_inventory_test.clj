(ns gesso.assurance.example.claim-profile-managed-inventory-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-acceptance-jobs :as operational]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

(defn- git! [root & args]
  (let [{:keys [exit out err]} (apply shell/sh (concat ["git"] args [:dir root]))]
    (when-not (zero? exit) (throw (ex-info "Fixture Git command failed." {:args args :error err})))
    out))

(defn- commit! [root]
  (git! root "add" ".")
  (git! root "-c" "user.name=Fixture" "-c" "user.email=fixture@example.invalid" "commit" "-qm" "Fixture"))

(defn- checkout! [dir]
  (let [root (.getCanonicalPath (io/file dir))]
    (git! root "init" "-q")
    (spit (io/file root "tracked") "original")
    (spit (io/file root ".gitignore") "/target/\n")
    (commit! root)
    root))

(defn- reason [f] (:reason (fixture/error-data f)))

(defn- manifest [root inventory]
  ;; Synthetic version-2 supervisor enumeration, NOT an actual Shard run.
  ;; Shape from Shard e98f4984, default timeout policy (no overrides).
  (let [rows (vec (sort-by :id (:jobs inventory)))
        identity (assoc inventory :project-root root :jobs rows
                        :timeout-policy {:format :shard/timeout-policy :version 1 :options {}
                                         :jobs (into {} (map (fn [row]
                                                               [(:id row) {:hard-timeout-ms (:timeout-ms row)
                                                                           :soft-state :disabled :soft-deadline-ms nil}])) rows)})]
    (assoc identity :format :shard/jobs :version 2
           :inventory-sha256 (#'run/inventory-sha256 identity))))

(deftest prepared-inventory-keeps-the-full-denominator-and-verifies-enumeration
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (checkout! dir)
           artifact "target/claim.js"
           file (io/file root artifact)
           _ (.mkdirs (.getParentFile file))
           _ (spit file "/* opaque test-only artifact */")
           _ (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) (str file))
           request {:profile-id profile/profile-id :artifact-path artifact
                    :selected-operational-job-ids operational/required-job-ids}
           bound (run/bind-checkout! (selection/freeze! request) (str (random-uuid)) root)
           inventory (run/managed-inventory! bound root)
           m (manifest root inventory)
           report (run/compare-managed-manifest! bound root m)
           support (first (filter #(= :claim-job/browser-framework (get-in % [:unit :profile-job-id])) (:jobs inventory)))]
       (is (= #{:runtimes :jobs} (set (keys inventory))))
       (is (= 18 (count (:jobs inventory))))
       (is (= (into jobs/required-job-ids operational/required-job-ids) (:selected-job-ids report)))
       (is (= jobs/required-job-ids (:required-strict-job-ids report)))
       (is (= operational/required-job-ids (:required-operational-job-ids report)))
       (is (= 21 (count (get-in bound [:plan :selection :controls]))))
       (is (= :inventory-matched (:status report)))
       (is (= :not-observed (:execution report)))
       (is (= :none (:authority report)))
       (is (= :not-performed (:qualification report)))
       (is (= :not-issued (:certificate report)))
       (is (= inventory (edn/read-string (pr-str inventory))))
       (doseq [row (:jobs inventory)]
         (let [input (edn/read-string (peek (:command row)))]
           (is (= ["clojure" "-M" "-m" "gesso.assurance.example.claim-profile-run" "prepared-job"]
                  (pop (:command row))))
           (is (= (:binding bound) (:binding input)))
           (is (= (get-in bound [:plan :request]) (:request input)))
           (is (= (get-in row [:unit :profile-job-id]) (:job-id input)))
           (is (= :subprocess (get-in inventory [:runtimes (:runtime row) :execution])))))
       (is (= :browser:integration (:gate support)))
       (is (= ["bb" "script/gesso_test.clj" "gate:prepared" "browser:integration"]
              (#'run/execution-command! (first (filter #(= :claim-job/browser-framework (:id %)) (jobs/jobs))) true)))
       (is (= :unrecognized-prepared-support-command
              (reason #(#'run/execution-command! {:id :claim-job/browser-framework :command ["true"]} true))))
       (let [missing (assoc inventory :jobs (filterv #(not= support %) (:jobs inventory)))
             bad (fixture/error-data #(run/compare-managed-manifest! bound root (manifest root missing)))]
         (is (= :wrong-managed-manifest (:reason bad)))
         (is (= #{(:id support)} (:missing-job-ids bad))))
       (doseq [bad [(manifest root (update inventory :jobs conj support))
                    (manifest root (assoc-in inventory [:jobs 0 :command 4] "job"))
                    (manifest root (assoc-in inventory [:jobs 0 :timeout-ms] 500))
                    (assoc m :version 1)
                    (assoc m :inventory-sha256 "foreign")
                    (assoc-in m [:timeout-policy :options :soft-timeout-ms] 500)
                    (assoc m :project-root "/foreign")]]
         (is (= :wrong-managed-manifest (reason #(run/compare-managed-manifest! bound root bad)))))
       (let [small (run/bind-checkout! (selection/freeze! (assoc request :selected-job-ids #{:claim-job/requirements}
                                                               :selected-operational-job-ids #{})) (str (random-uuid)) root)
             small-inventory (run/managed-inventory! small root)
             small-report (run/compare-managed-manifest! small root (manifest root small-inventory))]
         (is (= #{:claim-job/requirements} (:selected-job-ids small-report)))
         (is (= jobs/required-job-ids (:required-strict-job-ids small-report)))
         (is (= operational/required-job-ids (:required-operational-job-ids small-report)))
         (is (= :wrong-managed-manifest (reason #(run/compare-managed-manifest! small root m)))))
       (spit file "changed bytes")
       (is (= :generated-artifact-content-mismatch
              (fixture/error-kind #(run/managed-inventory! bound root))))))))

(deftest prepared-worker-requires-current-admission-before-child-launch
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (checkout! dir)
           head (run/revision! root)
           id :claim-job/requirements
           original (jobs/jobs)
           ;; Real child process with an observable side effect in ignored
           ;; scratch space; no original Claim control or preflight credit.
           command ["sh" "-c" "mkdir -p target; printf ran > target/child; exit 7"]
           child (io/file root "target/child")]
       (with-redefs [jobs/jobs (constantly (mapv #(if (= id (:id %)) (assoc % :command command) %) original))]
         (let [bound (run/bind-checkout! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{id}})
                                         (str (random-uuid)) root)
               job (first (:jobs (run/managed-inventory! bound root)))
               input (edn/read-string (peek (:command job)))]
           (doseq [bad [nil "" (apply str (repeat 40 "f"))]]
             (is (= :missing-or-foreign-preflight-binding (reason #(run/execute-prepared-job! input root (:id job) bad))))
             (is (not (.exists child))))
           (is (= :wrong-job-request (reason #(run/execute-prepared-job! input root "foreign" head))))
           (is (not (.exists child)))
           (spit (io/file root "tracked") "stale")
           (is (= :unclean-or-foreign-checkout (reason #(run/execute-prepared-job! input root (:id job) head))))
           (is (not (.exists child)))
           (git! root "checkout" "--" "tracked")
           (let [exit (run/execute-prepared-job! input root (:id job) head)]
             (is (= 7 (:exit-code exit)))
             (is (= (:binding bound) (:binding exit)))
             (is (= "ran" (slurp child))))
           (.delete child)
           (spit (io/file root "tracked") "new revision")
           (commit! root)
           (is (= :worker-observation-mismatch (reason #(run/execute-prepared-job! input root (:id job) head))))
           (is (not (.exists child)))))))))

(deftest prepared-worker-distinguishes-launch-failure-from-child-exit
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (checkout! dir)
           head (run/revision! root)
           id :claim-job/requirements
           child (io/file root "target" "selected-child")
           command [(.getPath child) "original-argument"]
           original (jobs/jobs)]
       (.mkdirs (.getParentFile child))
       ;; Keep the exact selected command and checkout for all three
       ;; attempts. Only the ignored executable's availability changes.
       (with-redefs [jobs/jobs (constantly (mapv #(if (= id (:id %)) (assoc % :command command) %) original))]
         (let [bound (run/bind-checkout! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{id}})
                                         (str (random-uuid)) root)
               job (first (:jobs (run/managed-inventory! bound root)))
               input (edn/read-string (peek (:command job)))
               execute! #(run/execute-prepared-job! input root (:id job) head)
               failure (try (execute!) (catch Exception e e))]
           (is (instance? clojure.lang.ExceptionInfo failure))
           (is (= {:error/type ::run/invalid-run :reason :child-launch-failed
                   :job-id id :shard-job-id (:id job) :command command
                   :binding (:binding bound)}
                  (ex-data failure)))
           (is (instance? java.io.IOException (.getCause ^Throwable failure)))
           (is (not (contains? (ex-data failure) :exit-code)))
           (spit child "#!/bin/sh\n[ \"$1\" = original-argument ] || exit 99\nexit 7\n")
           (is (.setExecutable child true))
           (let [observed (execute!)]
             (is (= {:format :gesso.assurance/job-exit :version 1
                     :binding (:binding bound) :job-id id :shard-job-id (:id job)
                     :exit-code 7} observed)))
           (spit child "#!/bin/sh\n[ \"$1\" = original-argument ] || exit 99\nexit 0\n")
           (is (= 0 (:exit-code (execute!))))
           (is (= head (run/revision! root)))))))))

(deftest prepared-worker-refusal-preserves-dirty-path-and-observation-phase
  (fixture/with-temp-dir
   (fn [dir]
     (let [root (checkout! dir)
           head (run/revision! root)
           id :claim-job/requirements
           original (jobs/jobs)
           command ["sh" "-c" "printf dirty > tracked"]]
       (with-redefs [jobs/jobs (constantly (mapv #(if (= id (:id %)) (assoc % :command command) %) original))]
         (let [bound (run/bind-checkout! (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{id}})
                                         (str (random-uuid)) root)
               job (first (:jobs (run/managed-inventory! bound root)))
               input (edn/read-string (peek (:command job)))
               execute! #(run/execute-prepared-job! input root (:id job) head)
               after (fixture/error-data execute!)
               before (fixture/error-data execute!)]
           (doseq [[phase error] [[:after-child after] [:before-child before]]]
             (is (= :unclean-or-foreign-checkout (:reason error)))
             (is (= phase (:phase error)))
             (is (= id (:job-id error)))
             (is (= (:id job) (:shard-job-id error)))
             (is (= root (:git-top error)))
             (is (= " M tracked\n" (:git-status error)))
             (is (false? (:git-status-truncated? error)))
             (is (not (contains? error :exit-code))))
           ;; More than one status row must remain one parseable diagnostic.
           (spit (io/file root "new file") "untracked")
           (let [error (fixture/error-data execute!)
                 cause (ex-info "refusal" (assoc error :binding (:binding bound) :command command))
                 stderr (java.io.StringWriter.)
                 thrown (atom nil)
                 stdout (with-out-str
                          (binding [*err* stderr]
                            (with-redefs [run/execute-prepared-job! (fn [& _] (throw cause))]
                              (try (run/-main "prepared-job" (pr-str input))
                                   (catch clojure.lang.ExceptionInfo e (reset! thrown e))))))
                 line (str stderr)
                 prefix "GESSO-ASSURANCE-REFUSAL "
                 diagnostic (edn/read-string (subs line (count prefix)))]
             (is (identical? cause @thrown))
             (is (= "" stdout))
             (is (.startsWith line prefix))
             (is (= 1 (count (str/split-lines line))))
             (is (= :before-child (:phase diagnostic)))
             (is (= (:git-status error) (:git-status diagnostic)))
             (is (not-any? #(contains? diagnostic %) [:binding :command :exit-code])))))))))
