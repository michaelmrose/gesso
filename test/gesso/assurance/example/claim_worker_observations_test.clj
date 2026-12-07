(ns gesso.assurance.example.claim-worker-observations-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-worker-observations :as supervisor])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- instant [n] (format "2026-12-01T00:00:%02dZ" n))
(defn- id [n] (format "00000000-0000-0000-0000-%012x" n))

(deftest supervisor-pairs-correspond-to-terminal-records-and-all-clone-phases
  (let [dir (.toFile (Files/createTempDirectory "managed-observations-"
                                                (make-array FileAttribute 0)))
        clones (mapv (fn [n] {:dataset (str "pool/clone-" n) :guid (str n)
                              :mountpoint (str "/recorded/" n) :mounted? true}) [1 2])
        source {:clones clones :preflight {:completed-at (instant 0)}}
        manifest {:inventory-sha256 "inventory" :runtimes {:jvm {} :browser {}}
                  :jobs [{:id "one" :timeout-ms 1000} {:id "two" :timeout-ms 2000}]}
        receipts [{:id "one" :worker-id (id 1) :runtime :jvm :status :passed
                   :started-at (instant 2) :completed-at (instant 3)}
                  {:id "two" :worker-id (id 2) :runtime :browser :status :blocked
                   :started-at (instant 7) :completed-at (instant 7)}]
        phases [{:index 1 :phase 0 :worker 1 :runtime :jvm :begin 1 :end 4 :request 0 :exit 5
                 :jobs (str "SHARD JOB START one " (instant 2) " timeout-ms 1000\nSHARD JOB one passed\n")}
                {:index 1 :phase 1 :worker 2 :runtime :browser :begin 6 :end 8 :request 5 :exit 9
                 :jobs "SHARD JOB two blocked\n"}
                {:index 2 :phase 0 :worker 3 :runtime :jvm :begin 1 :end 3 :request 0 :exit 4 :jobs ""}]
        log-name (fn [{:keys [index phase]}]
                   (str "worker-" index (when (pos? phase) (str "-phase-" phase)) ".log"))
        file (fn [{:keys [index phase]} event]
               (io/file dir (str "worker-" index "-phase-" phase "-" (name event) ".edn")))
        launch (fn [{:keys [index phase worker runtime request begin] :as p}]
                 {:format :shard/worker-observation :version 1 :scope :worker-wrapper :event :launch
                  :run-directory (.getName dir) :inventory-sha256 "inventory"
                  :clone-index index :phase phase :runtime runtime :clone (nth clones (dec index))
                  :log (log-name p) :launch-id (id (+ 100 worker)) :pid (+ 300 worker)
                  :launch-requested-at (instant request) :launch-observed-at (instant begin)})
        write-pair! (fn [p l]
                      (spit (file p :launch) (pr-str l))
                      (spit (file p :exit) (pr-str (assoc l :event :exit :exit-code 0
                                                        :exit-observed-at (instant (:exit p))))))
        restore! #(doseq [p phases] (write-pair! p (launch p)))
        observe #(managed/observe-worker-records! source manifest receipts dir)
        report #(get (observe) :supervisor-observations)
        status #(:status (report))
        [p q idle] phases]
    (try
      (doseq [{:keys [worker runtime begin end jobs] :as phase} phases]
        (spit (io/file dir (log-name phase))
              (str "SHARD WORKER " (id worker) " runtime " runtime " jobs 1\n"
                   "SHARD WORKER LOOP START " (id worker) " " (instant begin) "\n"
                   jobs "SHARD WORKER LOOP END " (id worker) " " (instant end) "\n")))
      (is (= :terminal-records-matched (:status (observe))))
      (is (= :incomplete (status)))
      (restore!)
      (let [r (report)]
        (is (= :wrapper-records-matched (:status r)))
        (is (= 6 (:record-count r)))
        (is (= 3 (count (:phases r))))
        (is (every? #(= :wrapper-record-matched (:observation %)) (:phases r)))
        (is (= #{(id 101) (id 102) (id 103)} (set (map :launch-id (:phases r)))))
        (is (= :not-observed (:historical-worker-custody r) (:descendant-termination r)))
        (is (= :not-observed (:worker-termination (observe))))
        (is (= :not-performed (:qualification r)))
        (is (= :none (:authority r))))
      ;; A worker launch request must follow the once-only project preflight,
      ;; even when the phase has no jobs and all terminal receipts agree.
      (doseq [phase [p idle]]
        (write-pair! phase (assoc (launch phase) :launch-requested-at
                                  "2026-11-30T23:59:59.999999999Z"))
        (is (= :terminal-records-matched (:status (observe))))
        (is (= :incomplete (status)))
        (is (= :launch-mismatch
               (:observation (some #(when (= (id (:worker phase)) (:worker-id %)) %)
                                   (:phases (report))))))
        (restore!))
      (doseq [changed [(dissoc source :preflight)
                       (assoc-in source [:preflight :completed-at] "invalid")
                       (assoc-in source [:preflight :completed-at] (instant 1))]]
        (is (= :incomplete (get-in (managed/observe-worker-records! changed manifest receipts dir)
                                   [:supervisor-observations :status]))))
      (is (= :wrapper-records-matched (status)))
      (doseq [[label changed] [[:wrong-run (assoc (launch p) :run-directory "foreign")]
                               [:wrong-inventory (assoc (launch p) :inventory-sha256 "foreign")]
                               [:wrong-clone (assoc (launch p) :clone (second clones))]
                               [:wrong-index (assoc (launch p) :clone-index 2)]
                               [:wrong-phase (assoc (launch p) :phase 1)]
                               [:wrong-runtime (assoc (launch p) :runtime :browser)]
                               [:wrong-log (assoc (launch p) :log (log-name q))]
                               [:bad-pid (assoc (launch p) :pid 0)]
                               [:bad-uuid (assoc (launch p) :launch-id "copied")]
                               [:late-request (assoc (launch p) :launch-requested-at (instant 2))]
                               [:bad-time (assoc (launch p) :launch-observed-at "invalid")]
                               [:extra-field (assoc (launch p) :authority :release)]]]
        (testing (name label)
          (write-pair! p changed)
          (is (= :incomplete (status)))
          (is (= :launch-mismatch
                 (:observation (some #(when (= (id 1) (:worker-id %)) %) (:phases (report))))))
          (restore!)))
      (doseq [changed [(assoc (launch p) :event :exit :exit-code 7 :exit-observed-at (instant 5))
                       (assoc (launch p) :event :exit :exit-code 0 :exit-observed-at (instant 3))
                       (assoc (launch p) :event :exit :exit-code 0 :exit-observed-at (instant 5) :pid 999)]]
        (spit (file p :exit) (pr-str changed))
        (is (= :incomplete (status)))
        (restore!))
      ;; Loop intervals still match; actual wrapper intervals now overlap.
      (write-pair! q (assoc (launch q) :launch-requested-at (instant 4)))
      (is (= :terminal-records-matched (:status (observe))))
      (is (= :incomplete (status)))
      (restore!)
      (write-pair! q (assoc (launch q) :launch-id (:launch-id (launch p))))
      (is (= :incomplete (status)))
      (restore!)
      (write-pair! idle (assoc (launch idle) :pid (:pid (launch p))))
      (is (= :incomplete (status)))
      (restore!)
      ;; Sequential PID reuse after observed exit is allowed.
      (write-pair! q (assoc (launch q) :pid (:pid (launch p))))
      (is (= :wrapper-records-matched (status)))
      (restore!)
      (.delete (file idle :exit))
      (is (= :incomplete (status)))
      (restore!)
      ;; A completely omitted idle clone is also incomplete.
      (let [log (io/file dir (log-name idle)) body (slurp log)]
        (.delete log) (.delete (file idle :launch)) (.delete (file idle :exit))
        (is (= :terminal-records-matched (:status (observe))))
        (is (= :incomplete (status)))
        (spit log body) (restore!))
      (let [extra (io/file dir "worker-1-phase-9-launch.edn")]
        (spit extra (pr-str (launch p)))
        (is (= :incomplete (status)))
        (.delete extra))
      (doseq [suffix [" {}" " :gesso.assurance.example.claim-worker-observations/eof"]]
        (spit (file p :launch) (str (pr-str (launch p)) suffix))
        (is (= :incomplete (status)))
        (restore!))
      (.delete (file p :launch))
      (Files/createSymbolicLink (.toPath (file p :launch)) (.toPath (file q :launch))
                                (make-array FileAttribute 0))
      (is (= :incomplete (status)))
      (.delete (file p :launch)) (restore!)
      (let [original supervisor/snapshot calls (atom 0)]
        (with-redefs [supervisor/snapshot (fn [d]
                                          (when (= 2 (swap! calls inc))
                                            (spit (file p :exit) "\n" :append true))
                                          (original d))]
          (is (= :records-changed (status)))))
      (restore!)
      (is (= :wrapper-records-matched (status)))
      (let [log (io/file dir (log-name p))]
        (spit log (str/replace (slurp log) "one passed" "one failed"))
        (is (= :incomplete (:status (observe))))
        (is (= :incomplete (status))))
      (finally (doseq [f (reverse (file-seq dir))] (.delete f))))))
