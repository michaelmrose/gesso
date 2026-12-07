(ns gesso.assurance.example.claim-native-observations-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-worker-observations :as supervisor])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- time-at [n] (format "2026-12-01T00:00:%02dZ" n))
(defn- uuid [n] (format "00000000-0000-0000-0000-%012x" n))

(def ^:private inventory (apply str (repeat 64 "a")))

(defn- fixture [dir]
  (let [clone {:mountpoint "/recorded/1" :dataset "pool/clone" :guid "123" :mounted? true}
        manifest {:inventory-sha256 inventory :runtimes {:jvm {}}
                  :jobs [{:id "job" :runtime :jvm :timeout-ms 1000}]}
        receipt {:id "job" :worker-id (uuid 1) :runtime :jvm :status :passed
                 :started-at (time-at 5) :completed-at (time-at 6)}
        workspace (fn [t] {:status :observed :observed-at (time-at t)
                           :path (:mountpoint clone) :identity {:device 4 :inode 8}
                           :mount-namespace "mnt:[123]"
                           :exact-mounts [{:mount-id "21" :device "0:4" :root "/"
                                           :mountpoint (:mountpoint clone) :filesystem "zfs"
                                           :source (:dataset clone)}]})
        path (fn [phase event] (io/file dir (str "worker-1-phase-" phase "-" (name event) ".edn")))
        records (fn [phase]
                  (let [offset (* phase 12)
                        t #(time-at (+ offset %))
                        log (if (zero? phase) "worker-1.log" "worker-1-phase-1.log")
                        launch {:format :shard/worker-observation :version 1 :scope :worker-wrapper
                                :event :launch :run-directory (.getName dir) :inventory-sha256 inventory
                                :clone-index 1 :phase phase :runtime :jvm :clone clone :log log
                                :launch-id (uuid (+ 20 phase)) :pid 301
                                :launch-requested-at (t 1) :launch-observed-at (t 2)}
                        exit (assoc launch :event :exit :exit-code 0 :exit-observed-at (t 9))
                        envelope #(assoc (dissoc % :log) :format :shard/native-wrapper-observation
                                         :scope :wrapper-boundary-samples)
                        sample {:before (workspace offset) :after (workspace (+ offset 4))
                                :process {:status :observed :observed-at (t 3) :pid 301
                                          :boot-id (uuid 100) :start-ticks (+ 1000 phase)
                                          :mount-namespace "mnt:[123]" :cwd (:mountpoint clone)
                                          :cwd-identity {:device 4 :inode 8}}
                                :workspace-correspondence :matched :cwd-correspondence :matched
                                :zfs-guid :not-observed :confinement :not-observed}]
                    (spit (io/file dir log)
                          (str "SHARD WORKER " (uuid (inc phase)) " runtime :jvm jobs 1\n"
                               "SHARD WORKER LOOP START " (uuid (inc phase)) " " (t 4) "\n"
                               (when (zero? phase) (str "SHARD JOB START job " (t 5) " timeout-ms 1000\nSHARD JOB job passed\n"))
                               "SHARD WORKER LOOP END " (uuid (inc phase)) " " (t 8) "\n"))
                    {:launch launch :exit exit
                     :native-launch-observation (assoc (envelope launch) :event :native-launch-observation :sample sample)
                     :native-retirement-observation (assoc (envelope exit) :event :native-retirement-observation
                                                           :sample {:workspace (workspace (+ offset 10))
                                                                    :workspace-correspondence :matched
                                                                    :zfs-guid :not-observed :descendant-termination :not-observed})}))
        phases (mapv records [0 1])
        restore! (fn [] (doseq [[phase rows] (map-indexed vector phases) [event record] rows]
                          (spit (path phase event) (pr-str record))))
        observe #(managed/observe-worker-records! {:clones [clone] :preflight {:completed-at (time-at 0)}} manifest [receipt] dir)]
    {:path path :phases phases :restore! restore! :observe observe}))

(deftest retained-native-boundaries-are-recomputed-not-trusted
  (let [dir (.toFile (Files/createTempDirectory "native-records-" (make-array FileAttribute 0)))
        {:keys [path phases restore! observe]} (fixture dir)
        l :native-launch-observation r :native-retirement-observation
        original (get-in phases [0 l]) retired (get-in phases [0 r])
        report #(:native-observations (observe)) status #(:status (report))]
    (try
      (restore!)
      (is (= :wrapper-records-matched (get-in (observe) [:supervisor-observations :status])))
      (is (= :boundary-records-matched (status)))
      (is (= 4 (:record-count (report))))
      (is (= 2 (count (:phases (report)))))
      (is (= :none (:authority (report))))
      (is (= :not-performed (:qualification (report))))
      (is (every? #(= :not-observed (get (report) %))
                  [:historical-worker-custody :zfs-guid :confinement :descendant-termination]))
      (doseq [[label changed]
              [[:wrong-pid (assoc original :pid 999)]
               [:wrong-launch (assoc original :launch-id (uuid 99))]
               [:wrong-inventory (assoc original :inventory-sha256 "wrong")]
               [:wrong-phase (assoc original :phase 1)]
               [:unexpected-authority (assoc original :authority :release)]
               [:process-pid (assoc-in original [:sample :process :pid] 999)]
               [:cwd (assoc-in original [:sample :process :cwd] "/wrong")]
               [:cwd-identity (assoc-in original [:sample :process :cwd-identity :inode] 99)]
               [:mount-namespace (assoc-in original [:sample :process :mount-namespace] "mnt:[9]")]
               [:invalid-boot (assoc-in original [:sample :process :boot-id] "bad")]
               [:invalid-start (assoc-in original [:sample :process :start-ticks] 0)]
               [:before-after (assoc-in original [:sample :after :identity :inode] 99)]
               [:late-before (assoc-in original [:sample :before :observed-at] (time-at 3))]
               [:early-child (assoc-in original [:sample :process :observed-at] (time-at 0))]
               [:unavailable (assoc-in original [:sample :process] {:status :unavailable})]
               [:false-qualification (assoc-in original [:sample :confinement] :proved)]
               [:malformed-process (assoc-in original [:sample :process] "not a map")]
               [:malformed-workspace (assoc-in original [:sample :before] 7)]
               [:malformed-mount (assoc-in original [:sample :after :exact-mounts] [7])]
               [:malformed-sample (assoc original :sample 7)]
               [:malformed-seq (assoc original :sample (list :before))]]]
        (testing (name label)
          (spit (path 0 l) (pr-str changed))
          (is (= :incomplete (status)))
          (restore!)))
      (doseq [changed [(assoc retired :exit-code 7)
                       (assoc-in retired [:sample :workspace :observed-at] (time-at 8))
                       (assoc-in retired [:sample :workspace :identity :inode] 9)
                       (assoc-in retired [:sample :descendant-termination] :proved)]]
        (spit (path 0 r) (pr-str changed))
        (is (= :incomplete (status)))
        (restore!))
      (doseq [mounts [[] [(assoc (first (get-in original [:sample :after :exact-mounts])) :source "foreign")]]]
        (spit (path 0 l) (pr-str (-> original (assoc-in [:sample :before :exact-mounts] mounts)
                                            (assoc-in [:sample :after :exact-mounts] mounts))))
        (spit (path 0 r) (pr-str (assoc-in retired [:sample :workspace :exact-mounts] mounts)))
        (is (= :incomplete (status)))
        (is (= :assigned-mount-unmatched (:observation (some #(when (zero? (:phase %)) %) (:phases (report))))))
        (restore!))
      ;; Wrapper PID reuse is permitted; reuse of the full process identity is not.
      (spit (path 1 l) (pr-str (assoc-in (get-in phases [1 l]) [:sample :process :start-ticks] 1000)))
      (is (= :incomplete (status)))
      (restore!)
      (spit (path 0 r) (pr-str (assoc-in retired [:sample :workspace :observed-at] (time-at 13))))
      (is (= :incomplete (status)))
      (restore!)
      (.delete (path 1 r))
      (is (= :incomplete (status)))
      (is (= :wrapper-records-matched (get-in (observe) [:supervisor-observations :status])))
      (restore!)
      (let [extra (path 9 l)]
        (spit extra (pr-str original))
        (is (= :incomplete (status)))
        (.delete extra))
      (.delete (path 0 l))
      (Files/createSymbolicLink (.toPath (path 0 l)) (.toPath (path 1 l)) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete (path 0 l)) (restore!)
      (let [snapshot supervisor/native-snapshot calls (atom 0)]
        (with-redefs [supervisor/native-snapshot (fn [d]
                                                 (when (= 2 (swap! calls inc))
                                                   (spit (path 0 r) "\n" :append true))
                                                 (snapshot d))]
          (is (= :records-changed (status)))))
      (restore!)
      (is (= :boundary-records-matched (status)))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))

(deftest retained-zfs-boundaries-require-all-three-anchored-guid-samples
  (let [dir (.toFile (Files/createTempDirectory "zfs-records-" (make-array FileAttribute 0)))
        {:keys [path phases restore! observe]} (fixture dir)
        l :zfs-launch-observation r :zfs-retirement-observation
        sample (fn [anchor] {:status :matched :reason :assigned-guid-matched
                             :dataset "pool/clone" :expected-guid "123" :observed-guid "123"
                             :before anchor :after anchor :observed-at (:observed-at anchor)})
        records (mapv (fn [phase]
                        (let [nl (:native-launch-observation phase)
                              nr (:native-retirement-observation phase)]
                          {l (assoc nl :format :shard/zfs-wrapper-observation :scope :dataset-boundary-samples
                                    :event l :sample {:before (sample (get-in nl [:sample :before]))
                                                      :after (sample (get-in nl [:sample :after]))})
                           r (assoc nr :format :shard/zfs-wrapper-observation :scope :dataset-boundary-samples
                                    :event r :sample {:retirement (sample (get-in nr [:sample :workspace]))})})) phases)
        restore-zfs! #(doseq [[phase rows] (map-indexed vector records) [event record] rows]
                        (spit (path phase event) (pr-str record)))
        report #(:zfs-observations (observe)) status #(:status (report))
        original (get-in records [0 l]) retired (get-in records [0 r])]
    (try
      (restore!)
      (is (= :boundary-records-matched (get-in (observe) [:native-observations :status])))
      (is (= :incomplete (status)))
      (restore-zfs!)
      (is (= :dataset-records-matched (status)))
      (is (= 4 (:record-count (report))))
      (is (= ["123" "123"] (mapv :guid (:phases (report)))))
      (is (= :none (:authority (report))))
      (is (= :not-performed (:qualification (report))))
      (is (every? #(= :not-observed (get (report) %))
                  [:historical-worker-custody :zfs-guid :confinement :descendant-termination]))
      (doseq [changed [(assoc original :pid 999)
                       (assoc original :launch-id (uuid 99))
                       (assoc original :authority :release)
                       (assoc original :sample 7)
                       (update original :sample dissoc :before)
                       (assoc-in original [:sample :after :observed-guid] "124")
                       (assoc-in original [:sample :before :observed-guid] "0123")
                       (assoc-in original [:sample :before :expected-guid] "18446744073709551616")
                       (assoc-in original [:sample :before :dataset] "pool/foreign")
                       (assoc-in original [:sample :before :status] :unavailable)
                       (assoc-in original [:sample :before :reason] :guid-unobserved)
                       (assoc-in original [:sample :before :before :observed-at] (time-at 1))
                       (assoc-in original [:sample :after :after :identity :inode] 9)
                       (assoc-in original [:sample :after :after :exact-mounts 0 :source] "pool/foreign")
                       (assoc-in original [:sample :after :after] 5)
                       (assoc-in original [:sample :before :observed-at] (time-at 2))
                       (assoc-in original [:sample :after :observed-at] (time-at 10))
                       (assoc-in original [:sample :after :observed-at] (time-at 0))]]
        (spit (path 0 l) (pr-str changed))
        (is (= :incomplete (status)))
        (restore-zfs!))
      (doseq [changed [(assoc retired :exit-code 7)
                       (assoc-in retired [:sample :retirement :observed-guid] "456")
                       (assoc-in retired [:sample :retirement :observed-at] (time-at 13))
                       (assoc-in retired [:sample :retirement :after :observed-at] (time-at 9))]]
        (spit (path 0 r) (pr-str changed))
        (is (= :incomplete (status)))
        (restore-zfs!))
      (.delete (path 1 r))
      (is (= :incomplete (status)))
      (is (= :boundary-records-matched (get-in (observe) [:native-observations :status])))
      (restore-zfs!)
      (let [extra (path 9 l)]
        (spit extra (pr-str original))
        (is (= :incomplete (status)))
        (.delete extra))
      (.delete (path 0 l))
      (Files/createSymbolicLink (.toPath (path 0 l)) (.toPath (path 1 l)) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete (path 0 l)) (restore-zfs!)
      (let [snapshot supervisor/zfs-snapshot calls (atom 0)]
        (with-redefs [supervisor/zfs-snapshot (fn [d]
                                              (when (= 2 (swap! calls inc))
                                                (spit (path 0 r) "\n" :append true))
                                              (snapshot d))]
          (is (= :records-changed (status)))))
      (restore-zfs!)
      (is (= :dataset-records-matched (status)))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))

(deftest retained-namespace-pairs-require-wrapper-and-subprocess-count-correspondence
  (let [dir (.toFile (Files/createTempDirectory "namespace-records-" (make-array FileAttribute 0)))
        {:keys [path restore! observe]} (fixture dir)
        phase-dir #(io/file dir (str "worker-1-phase-" % "-custody"))
        id (uuid 400)
        pin {:format :shard/namespace-custody :version 1 :event :pin :id id
             :owner-pid 301 :watcher-pid 302 :init-pid 303 :init-start-ticks "1234"
             :namespace "pid:[4026532191]"}
        file #(io/file (phase-dir %1) (str id "-" (name %2) ".edn"))
        restore-pair! #(do (spit (file 0 :pin) (pr-str pin))
                           (spit (file 0 :retired) (pr-str (assoc pin :event :retired))))
        report #(:namespace-observations (observe)) status #(:status (report))]
    (try
      (restore!)
      (is (= :incomplete (status)))
      (.mkdir (phase-dir 0)) (.mkdir (phase-dir 1))
      (is (= :incomplete (status)) "Empty executed phase is not enough")
      (restore-pair!)
      (is (= :phase-pairs-matched (status)))
      (is (= [1 0] (mapv :expected-pairs (:phases (report)))))
      (is (= :none (:authority (report))))
      (is (= :not-performed (:qualification (report))))
      (is (every? #(= :not-observed (get (report) %))
                  [:job-namespace-correspondence :historical-worker-custody :confinement :descendant-termination]))
      (doseq [changed [(assoc pin :owner-pid 300)
                       (assoc pin :id (uuid 401))
                       (assoc pin :watcher-pid 301)
                       (assoc pin :init-pid 302)
                       (assoc pin :init-pid 2147483648)
                       (assoc pin :init-start-ticks "18446744073709551616")
                       (assoc pin :init-start-ticks "01234")
                       (assoc pin :init-start-ticks 1234)
                       (assoc pin :namespace "mnt:[123]")
                       (assoc pin :authority :release)
                       (assoc pin :format :other)]]
        (spit (file 0 :pin) (pr-str changed))
        (spit (file 0 :retired) (pr-str (assoc changed :event :retired)))
        (is (= :incomplete (status)))
        (restore-pair!))
      (spit (file 0 :retired) (str (pr-str (assoc pin :event :retired)) " {}"))
      (is (= :incomplete (status)))
      (restore-pair!)
      (.delete (file 0 :retired))
      (is (= :incomplete (status)))
      (Files/createSymbolicLink (.toPath (file 0 :retired)) (.toPath (file 0 :pin)) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete (file 0 :retired)) (restore-pair!)
      (spit (file 1 :pin) (pr-str pin))
      (spit (file 1 :retired) (pr-str (assoc pin :event :retired)))
      (is (= :incomplete (status)) "Idle phase cannot have extra pins")
      (.delete (file 1 :pin)) (.delete (file 1 :retired))
      (let [extra (io/file (phase-dir 0) "unexpected")]
        (spit extra "") (is (= :incomplete (status))) (.delete extra))
      (.mkdir (phase-dir 9))
      (is (= :incomplete (status)))
      (.delete (phase-dir 9))
      (.delete (phase-dir 1))
      (Files/createSymbolicLink (.toPath (phase-dir 1)) (.toPath (phase-dir 0)) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete (phase-dir 1)) (.mkdir (phase-dir 1))
      (let [snapshot-var (requiring-resolve 'gesso.assurance.example.claim-namespace-observations/snapshot)
            snapshot @snapshot-var calls (atom 0)]
        (with-redefs-fn {snapshot-var (fn [d]
                                        (when (= 2 (swap! calls inc))
                                          (spit (file 0 :retired) "\n" :append true))
                                        (snapshot d))}
          #(is (= :records-changed (status)))))
      (restore-pair!)
      (is (= :phase-pairs-matched (status)))
      (.delete (path 0 :exit))
      (is (= :incomplete (status)))
      (is (= :terminal-records-matched (:status (observe))))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))

(deftest dispatch-bound-namespace-pairs-require-original-job-evidence
  (let [dir (.toFile (Files/createTempDirectory "dispatch-custody-" (make-array FileAttribute 0)))
        {:keys [restore! observe path]} (fixture dir)
        phase-dir #(io/file dir (str "worker-1-phase-" % "-custody"))
        sidecar-dir #(io/file dir (str "worker-1-phase-" % "-custody-bindings"))
        id (uuid 400)
        pin {:format :shard/namespace-custody :version 1 :event :pin :id id
             :owner-pid 301 :watcher-pid 302 :init-pid 303 :init-start-ticks "1234"
             :namespace "pid:[4026532191]"}
        claim (io/file dir "claims" "job")
        start-file (io/file claim "start.edn") session-file (io/file claim "session.edn")
        start {:format :shard/job-start :version 1 :inventory-sha256 inventory
               :id "job" :runtime :jvm :worker-id (uuid 1) :started-at (time-at 5) :timeout-ms 1000}
        session {:format :shard/job-session :version 1 :pid 304}
        binding-file (io/file (sidecar-dir 0) (str id "-binding.edn"))
        binding {:format :shard/namespace-execution-binding :version 1
                 :run-directory (.getCanonicalPath dir) :clone-index 1 :phase 0
                 :pin pin :wrapper-pid 304 :boot-id (uuid 100) :bound-at "2026-12-01T00:00:05.500Z"
                 :execution {:kind :subprocess :run-directory (.getCanonicalPath dir) :runtime :jvm
                             :inventory-sha256 inventory :worker-id (uuid 1) :dispatch start}}
        report #(:namespace-execution-observations (observe)) status #(:status (report))
        restore-binding! #(spit binding-file (pr-str binding))]
    (try
      (restore!)
      (doseq [phase [0 1]] (.mkdir (phase-dir phase)) (.mkdir (sidecar-dir phase)))
      (spit (io/file (phase-dir 0) (str id "-pin.edn")) (pr-str pin))
      (spit (io/file (phase-dir 0) (str id "-retired.edn")) (pr-str (assoc pin :event :retired)))
      (is (= :phase-pairs-matched (get-in (observe) [:namespace-observations :status])))
      (is (= :incomplete (status)))
      (.mkdirs claim)
      (spit start-file (pr-str start)) (spit session-file (pr-str session))
      (restore-binding!)
      (is (= :dispatch-records-matched (status)))
      (is (= :records-matched (:job-namespace-correspondence (report))))
      (is (= ["job"] (mapv :job-id (mapcat :dispatches (:phases (report))))))
      (is (= :none (:authority (report))))
      (is (= :not-performed (:qualification (report))))
      (is (every? #(= :not-observed (get (report) %))
                  [:historical-worker-custody :confinement :descendant-termination]))
      (doseq [bad [(assoc binding :run-directory "/other")
                   (assoc binding :clone-index 2) (assoc binding :phase 1)
                   (assoc binding :pin (assoc pin :owner-pid 999))
                   (assoc binding :wrapper-pid 302) (assoc binding :wrapper-pid 999)
                   (assoc binding :boot-id (uuid 101)) (assoc binding :boot-id "bad")
                   (assoc binding :bound-at (time-at 4)) (assoc binding :bound-at (time-at 7))
                   (assoc binding :bound-at "invalid") (assoc binding :authority :release)
                   (assoc binding :execution 7)
                   (assoc-in binding [:execution :kind] :persistent-jvm)
                   (assoc-in binding [:execution :dispatch :id] "other")
                   (assoc-in binding [:execution :dispatch :timeout-ms] 1)
                   (assoc-in binding [:execution :dispatch :started-at] (time-at 4))
                   (assoc-in binding [:execution :worker-id] (uuid 2))
                   (assoc-in binding [:execution :runtime] :other)
                   (assoc-in binding [:execution :inventory-sha256] (apply str (repeat 64 "b")))
                   (assoc-in binding [:execution :run-directory] "/other")]]
        (spit binding-file (pr-str bad))
        (is (= :incomplete (status)) (pr-str bad)))
      (restore-binding!)
      ;; A coherent-looking changed dispatch still must match the receipt and manifest.
      (let [changed (assoc start :timeout-ms 2)]
        (spit start-file (pr-str changed))
        (spit binding-file (pr-str (assoc-in binding [:execution :dispatch] changed)))
        (is (= :incomplete (status))))
      (spit start-file (pr-str start)) (restore-binding!)
      (spit session-file (pr-str (assoc session :pid 999)))
      (is (= :incomplete (status)))
      (spit session-file (pr-str session))
      (spit binding-file (str (pr-str binding) " {}")) (is (= :incomplete (status)))
      (restore-binding!)
      (let [extra (io/file (sidecar-dir 1) (.getName binding-file))]
        (spit extra (pr-str binding)) (is (= :incomplete (status))) (.delete extra))
      (.delete (sidecar-dir 1)) (is (= :incomplete (status))) (.mkdir (sidecar-dir 1))
      (.delete binding-file)
      (Files/createSymbolicLink (.toPath binding-file) (.toPath start-file) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete binding-file) (restore-binding!)
      (.delete session-file)
      (Files/createSymbolicLink (.toPath session-file) (.toPath start-file) (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete session-file) (spit session-file (pr-str session))
      (let [snapshot-var (requiring-resolve 'gesso.assurance.example.claim-namespace-observations/execution-snapshot)
            snapshot @snapshot-var calls (atom 0)]
        (with-redefs-fn {snapshot-var (fn [d receipts]
                                        (when (= 2 (swap! calls inc)) (spit session-file "\n" :append true))
                                        (snapshot d receipts))}
          #(is (= :records-changed (status)))))
      (spit session-file (pr-str session))
      (is (= :dispatch-records-matched (status)))
      (.delete (path 0 :native-launch-observation))
      (is (= :incomplete (status)))
      (is (= :phase-pairs-matched (get-in (observe) [:namespace-observations :status])))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))

(deftest persistent-dispatches-share-a-session-and-cover-idle-phases
  (let [dir (.toFile (Files/createTempDirectory "persistent-custody-" (make-array FileAttribute 0)))
        {:keys [restore! phases]} (fixture dir)
        jobs (mapv (fn [id] {:id id :runtime :jvm :timeout-ms 1000 :unit {:name (str "fixture." id)}}) ["job" "second"])
        manifest {:inventory-sha256 inventory :runtimes {:jvm {:execution :persistent-jvm}} :jobs jobs}
        receipts (mapv (fn [i job] {:id (:id job) :runtime :jvm :worker-id (uuid 1) :status :passed
                                    :started-at (time-at (+ 5 i)) :completed-at (time-at (+ 6 i))}) [0 1] jobs)
        phase-dir #(io/file dir (str "worker-1-phase-" %1 "-custody" %2))
        pin (fn [phase] {:format :shard/namespace-custody :version 1 :event :pin :id (uuid (+ 400 phase))
                         :owner-pid 301 :watcher-pid (+ 302 (* 3 phase)) :init-pid (+ 303 (* 3 phase))
                         :init-start-ticks (str (+ 1234 phase)) :namespace (str "pid:[" (+ 1000 phase) "]")})
        binding (fn [phase] {:format :shard/namespace-execution-binding :version 1
                             :run-directory (.getCanonicalPath dir) :clone-index 1 :phase phase
                             :pin (pin phase) :wrapper-pid (+ 304 (* 3 phase)) :boot-id (uuid 100)
                             :bound-at (time-at (+ 3 (* 12 phase)))
                             :execution {:kind :persistent-jvm :run-directory (.getCanonicalPath dir)
                                         :runtime :jvm :inventory-sha256 inventory :worker-id (uuid (inc phase))
                                         :session {:session-id (format "%032x" (inc phase)) :worker-id (uuid (inc phase))
                                                   :runtime-fingerprint inventory}}})
        rows (mapv (fn [i job receipt]
                     {:format :shard/persistent-namespace-dispatch :version 1 :binding (binding 0)
                      :dispatch {:format :shard/job-start :version 1 :inventory-sha256 inventory :id (:id job)
                                 :runtime :jvm :worker-id (uuid 1) :started-at (:started-at receipt) :timeout-ms 1000}
                      :request (merge (get-in (binding 0) [:execution :session])
                                      {:version 1 :type :run :seq (inc i) :job-id (:id job)
                                       :namespace (get-in job [:unit :name]) :timeout-ms 1000})
                      :recorded-at (:started-at receipt)}) [0 1] jobs receipts)
        start-file #(io/file dir "claims" % "start.edn")
        dispatch-file #(io/file (phase-dir 0 "-dispatches") (str % "-dispatch.edn"))
        binding-file #(io/file (phase-dir % "-bindings") (str (:id (pin %)) "-binding.edn"))
        observe #(managed/observe-worker-records! {:clones [(get-in phases [0 :launch :clone])] :preflight {:completed-at (time-at 0)}} manifest receipts dir)
        report #(:namespace-execution-observations (observe)) status #(:status (report))
        row (second rows) file (dispatch-file "second")]
    (try
      (restore!)
      (spit (io/file dir "worker-1.log")
            (str "SHARD WORKER " (uuid 1) " runtime :jvm jobs 2\n"
                 "SHARD WORKER LOOP START " (uuid 1) " " (time-at 4) "\n"
                 "SHARD JOB START job " (time-at 5) " timeout-ms 1000\nSHARD JOB job passed\n"
                 "SHARD JOB START second " (time-at 6) " timeout-ms 1000\nSHARD JOB second passed\n"
                 "SHARD WORKER LOOP END " (uuid 1) " " (time-at 8) "\n"))
      (doseq [phase [0 1]]
        (doseq [suffix ["" "-bindings" "-dispatches"]] (.mkdir (phase-dir phase suffix)))
        (doseq [event [:pin :retired]]
          (spit (io/file (phase-dir phase "") (str (:id (pin phase)) "-" (name event) ".edn"))
                (pr-str (assoc (pin phase) :event event))))
        (spit (binding-file phase) (pr-str (binding phase))))
      (doseq [r rows :let [id (get-in r [:request :job-id])]]
        (.mkdirs (.getParentFile (start-file id)))
        (spit (start-file id) (pr-str (:dispatch r)))
        (spit (dispatch-file id) (pr-str r)))
      (is (= :phase-pairs-matched (get-in (observe) [:namespace-observations :status])))
      (is (= :dispatch-records-matched (status)) (pr-str (report)))
      (is (= :retained-execution-dispatch-records-only (:scope (report))))
      (is (= [1 2] (mapv :seq (mapcat :dispatches (:phases (report))))))
      (is (= ["job" "second"] (mapv :job-id (mapcat :dispatches (:phases (report))))))
      (is (= 1 (count (distinct (map :pin-id (mapcat :dispatches (:phases (report))))))))
      (is (= 2 (count (keep :session-id (:phases (report))))))
      (is (= :none (:authority (report))))
      (is (= :not-observed (:descendant-termination (report))))
      (doseq [bad [(assoc-in row [:request :seq] 1) (assoc-in row [:request :seq] 3)
                   (assoc-in row [:request :namespace] "fixture.job") (assoc-in row [:request :timeout-ms] 1001)
                   (assoc-in row [:request :session-id] (format "%032x" 2))
                   (assoc-in row [:request :runtime-fingerprint] "other")
                   (assoc-in row [:request :worker-id] (uuid 2)) (assoc-in row [:request :job-id] "job")
                   (assoc row :request 7) (assoc row :binding (binding 1))
                   (assoc row :recorded-at (time-at 4)) (assoc row :recorded-at (time-at 8))
                   (assoc-in row [:dispatch :timeout-ms] 1) (assoc row :authority :release)]]
        (spit file (pr-str bad)) (is (= :incomplete (status)) (pr-str bad)))
      (spit file (pr-str row))
      (.delete file) (is (= :incomplete (status)))
      (Files/createSymbolicLink (.toPath file) (.toPath (dispatch-file "job")) (make-array FileAttribute 0))
      (is (= :incomplete (status))) (.delete file) (spit file (pr-str row))
      (spit (start-file "second") (pr-str (assoc (:dispatch row) :timeout-ms 1)))
      (is (= :incomplete (status))) (spit (start-file "second") (pr-str (:dispatch row)))
      (let [extra (io/file (phase-dir 1 "-dispatches") "second-dispatch.edn")]
        (spit extra (pr-str row)) (is (= :incomplete (status))) (.delete extra))
      (.delete (phase-dir 1 "-dispatches")) (is (= :incomplete (status))) (.mkdir (phase-dir 1 "-dispatches"))
      (spit (binding-file 1) (pr-str (assoc-in (binding 1) [:execution :session :session-id]
                                              (get-in (binding 0) [:execution :session :session-id]))))
      (is (= :incomplete (status))) (spit (binding-file 1) (pr-str (binding 1)))
      (let [snapshot-var (requiring-resolve 'gesso.assurance.example.claim-namespace-observations/execution-snapshot)
            snapshot @snapshot-var calls (atom 0)]
        (with-redefs-fn {snapshot-var (fn [d rs]
                                        (when (= 2 (swap! calls inc)) (spit file "\n" :append true))
                                        (snapshot d rs))}
          #(is (= :records-changed (status)))))
      (is (= :dispatch-records-matched (status)))
      ;; Reassign the second phase to an ordinary subprocess runtime.
      (let [job {:id "browser" :runtime :browser :timeout-ms 1000}
            receipt {:id "browser" :runtime :browser :worker-id (uuid 2) :status :passed
                     :started-at (time-at 17) :completed-at (time-at 18)}
            start {:format :shard/job-start :version 1 :inventory-sha256 inventory
                   :id "browser" :runtime :browser :worker-id (uuid 2)
                   :started-at (:started-at receipt) :timeout-ms 1000}
            b (assoc (binding 1) :bound-at (time-at 17)
                     :execution {:kind :subprocess :run-directory (.getCanonicalPath dir)
                                 :runtime :browser :inventory-sha256 inventory :worker-id (uuid 2)
                                 :dispatch start})
            mixed-manifest (-> manifest (assoc-in [:runtimes :browser] {:execution :subprocess})
                               (update :jobs conj job))
            mixed-report #(:namespace-execution-observations
                           (managed/observe-worker-records! {:clones [(get-in phases [0 :launch :clone])] :preflight {:completed-at (time-at 0)}}
                                                            mixed-manifest (conj receipts receipt) dir))]
        (doseq [[event original] (second phases)]
          (spit (io/file dir (str "worker-1-phase-1-" (name event) ".edn"))
                (pr-str (assoc original :runtime :browser))))
        (spit (io/file dir "worker-1-phase-1.log")
              (str "SHARD WORKER " (uuid 2) " runtime :browser jobs 1\n"
                   "SHARD WORKER LOOP START " (uuid 2) " " (time-at 16) "\n"
                   "SHARD JOB START browser " (time-at 17) " timeout-ms 1000\nSHARD JOB browser passed\n"
                   "SHARD WORKER LOOP END " (uuid 2) " " (time-at 20) "\n"))
        (.mkdirs (.getParentFile (start-file "browser")))
        (spit (start-file "browser") (pr-str start))
        (spit (io/file dir "claims" "browser" "session.edn")
              (pr-str {:format :shard/job-session :version 1 :pid (:wrapper-pid b)}))
        (spit (binding-file 1) (pr-str b))
        (is (= :dispatch-records-matched (:status (mixed-report))) (pr-str (mixed-report)))
        (is (= [:persistent-jvm :subprocess] (mapv :execution-kind (:phases (mixed-report)))))
        (is (= #{"job" "second" "browser"} (set (map :job-id (mapcat :dispatches (:phases (mixed-report)))))))
        (spit (io/file (phase-dir 1 "-dispatches") "browser-dispatch.edn") (pr-str row))
        (is (= :incomplete (:status (mixed-report)))))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))

(deftest persistent-replacement-reconciles-distinct-owners-within-one-phase
  (let [dir (.toFile (Files/createTempDirectory "replacement-custody-" (make-array FileAttribute 0)))
        {:keys [restore! phases]} (fixture dir)
        source {:clones [(get-in phases [0 :launch :clone])] :preflight {:completed-at (time-at 0)}}
        jobs (mapv (fn [id] {:id id :runtime :jvm :timeout-ms 1000 :unit {:name (str "fixture." id)}})
                   ["job" "blocked" "successor"])
        manifest {:inventory-sha256 inventory :runtimes {:jvm {:execution :persistent-jvm}} :jobs jobs}
        receipts [{:id "job" :runtime :jvm :worker-id (uuid 1) :status :timed-out
                   :started-at (time-at 5) :completed-at (time-at 6)}
                  {:id "blocked" :runtime :jvm :worker-id (uuid 1) :status :blocked
                   :started-at (time-at 6) :completed-at (time-at 6)}
                  {:id "successor" :runtime :jvm :worker-id (uuid 3) :status :passed
                   :started-at (time-at 7) :completed-at (time-at 8)}]
        phase-dir #(io/file dir (str "worker-1-phase-" %1 "-custody" %2))
        binding (fn [phase owner bound]
                  {:format :shard/namespace-execution-binding :version 1
                   :run-directory (.getCanonicalPath dir) :clone-index 1 :phase phase
                   :pin {:format :shard/namespace-custody :version 1 :event :pin :id (uuid (+ 400 owner))
                         :owner-pid 301 :watcher-pid (+ 310 (* 3 owner)) :init-pid (+ 311 (* 3 owner))
                         :init-start-ticks (str (+ 1234 owner)) :namespace (str "pid:[" (+ 1000 owner) "]")}
                   :wrapper-pid (+ 312 (* 3 owner)) :boot-id (uuid 100) :bound-at (time-at bound)
                   :execution {:kind :persistent-jvm :run-directory (.getCanonicalPath dir)
                               :runtime :jvm :inventory-sha256 inventory :worker-id (uuid owner)
                               :session {:session-id (format "%032x" owner) :worker-id (uuid owner)
                                         :runtime-fingerprint inventory}}})
        [original successor idle :as bindings] [(binding 0 1 3) (binding 0 3 6) (binding 1 2 15)]
        row (fn [b job receipt]
              {:format :shard/persistent-namespace-dispatch :version 1 :binding b
               :dispatch {:format :shard/job-start :version 1 :inventory-sha256 inventory
                          :id (:id job) :runtime :jvm :worker-id (:worker-id receipt)
                          :started-at (:started-at receipt) :timeout-ms 1000}
               :request (merge (get-in b [:execution :session])
                               {:version 1 :type :run :seq 1 :job-id (:id job)
                                :namespace (get-in job [:unit :name]) :timeout-ms 1000})
               :recorded-at (:started-at receipt)})
        rows [(row original (first jobs) (first receipts)) (row successor (last jobs) (last receipts))]
        log (io/file dir "worker-1.log")
        marker (str "SHARD JVM REPLACEMENT ADMITTED " (uuid 1) " -> " (uuid 3) "\n")
        body (str "SHARD WORKER " (uuid 1) " runtime :jvm jobs 3\n"
                  "SHARD WORKER LOOP START " (uuid 1) " " (time-at 4) "\n"
                  "SHARD JOB START job " (time-at 5) " timeout-ms 1000\nSHARD JOB job timed-out\n"
                  "SHARD JOB blocked blocked\n" marker
                  "SHARD JOB START successor " (time-at 7) " timeout-ms 1000\nSHARD JOB successor passed\n"
                  "SHARD WORKER LOOP END " (uuid 1) " " (time-at 8) "\n")
        observe #(managed/observe-worker-records! source manifest receipts dir)
        report #(:namespace-execution-observations (observe))
        binding-file #(io/file (phase-dir (:phase %) "-bindings") (str (get-in % [:pin :id]) "-binding.edn"))
        retirement-file (io/file (phase-dir 0 "") (str (get-in original [:pin :id]) "-retired.edn"))
        dispatch-file (io/file (phase-dir 0 "-dispatches") "successor-dispatch.edn")]
    (try
      (restore!)
      (spit log body)
      (doseq [phase [0 1] suffix ["" "-bindings" "-dispatches"]] (.mkdir (phase-dir phase suffix)))
      (doseq [b bindings]
        (doseq [event [:pin :retired]]
          (spit (io/file (phase-dir (:phase b) "") (str (get-in b [:pin :id]) "-" (name event) ".edn"))
                (pr-str (assoc (:pin b) :event event))))
        (spit (binding-file b) (pr-str b)))
      (doseq [r rows :let [id (get-in r [:request :job-id])
                           f (io/file dir "claims" id "start.edn")]]
        (.mkdirs (.getParentFile f))
        (spit f (pr-str (:dispatch r)))
        (spit (io/file (phase-dir 0 "-dispatches") (str id "-dispatch.edn")) (pr-str r)))
      (is (= :terminal-records-matched (:status (observe))))
      (is (= :wrapper-records-matched (get-in (observe) [:supervisor-observations :status])))
      (is (= :phase-pairs-matched (get-in (observe) [:namespace-observations :status])))
      (is (= :dispatch-records-matched (:status (report))) (pr-str (report)))
      (is (= [(uuid 1) (uuid 3)] (mapv :worker-id (get-in (report) [:phases 0 :sessions]))))
      (is (= [1 1] (mapv :seq (get-in (report) [:phases 0 :dispatches]))))
      (is (= :none (:authority (report))))
      (is (= :not-observed (:descendant-termination (report))))
      (doseq [bad [(clojure.string/replace body marker "")
                   (clojure.string/replace body marker (str marker marker))
                   (clojure.string/replace body marker (str "SHARD JVM REPLACEMENT ADMITTED " (uuid 2) " -> " (uuid 3) "\n"))
                   (clojure.string/replace body marker (str "SHARD JVM REPLACEMENT ADMITTED " (uuid 1) " -> " (uuid 2) "\n"))
                   (clojure.string/replace (clojure.string/replace body marker "")
                                           "SHARD JOB successor passed\n" (str "SHARD JOB successor passed\n" marker))]]
        (spit log bad)
        (is (= :incomplete (:status (report)))))
      (spit log body)
      (let [changed (assoc-in receipts [0 :status] :passed)]
        (spit log (clojure.string/replace body "job timed-out" "job passed"))
        (is (= :incomplete (:status (managed/observe-worker-records! source manifest changed dir))))
        (spit log body))
      (let [changed (assoc-in receipts [1 :worker-id] (uuid 3))]
        (is (= :incomplete (:status (managed/observe-worker-records! source manifest changed dir)))))
      (let [changed (assoc-in receipts [1 :completed-at] (time-at 7))]
        (is (= :terminal-records-matched (:status (managed/observe-worker-records! source manifest changed dir))))
        (is (= :incomplete (get-in (managed/observe-worker-records! source manifest changed dir)
                                   [:namespace-execution-observations :status]))))
      (let [changed (assoc-in manifest [:runtimes :jvm :execution] :subprocess)]
        (is (= :incomplete (:status (managed/observe-worker-records! source changed receipts dir)))))
      (.delete retirement-file)
      (is (= :incomplete (:status (report))))
      (spit retirement-file (pr-str (assoc (:pin original) :event :retired)))
      (doseq [bad [(assoc-in (last rows) [:request :seq] 2)
                   (assoc (last rows) :binding original)]]
        (spit dispatch-file (pr-str bad))
        (is (= :incomplete (:status (report)))))
      (spit dispatch-file (pr-str (last rows)))
      (doseq [bad [(assoc successor :bound-at (time-at 5))
                   (assoc-in successor [:execution :session :session-id] (get-in original [:execution :session :session-id]))]]
        (spit (binding-file successor) (pr-str bad))
        (spit dispatch-file (pr-str (assoc (last rows) :binding bad
                                         :request (merge (:request (last rows)) (get-in bad [:execution :session])))))
        (is (= :incomplete (:status (report)))))
      (spit (binding-file successor) (pr-str successor))
      (spit dispatch-file (pr-str (last rows)))
      (is (= :dispatch-records-matched (:status (report))))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))
