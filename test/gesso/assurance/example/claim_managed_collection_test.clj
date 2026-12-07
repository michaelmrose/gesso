(ns gesso.assurance.example.claim-managed-collection-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.subject :as semantic-subject]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-managed-inventory-test :as inventory]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-retry-test :as retry-fixture]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-retry :as retry]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.live.application-preflight.fixture :as temp]))

(defn- managed-input [root r n standalone]
  (let [m (#'inventory/manifest root (run/managed-inventory! r root))
        digest (:inventory-sha256 m)
        basket (format "20261201-000000-%08x" n)
        head (get-in r [:binding :revision])
        worker "00000000-0000-0000-0000-000000000099"
        started "2026-12-01T00:00:00Z"
        receipts (mapv #(assoc % :inventory-sha256 digest :worker-id worker
                              :started-at started :completed-at "2026-12-01T00:01:00Z"
                              :duration-ms 60000) (:receipts standalone))
        by-id (into {} (map (juxt :id identity)) receipts)
        rows (mapv (fn [j]
                     (if-let [receipt (by-id (:id j))]
                       (assoc receipt :execution-outcome :completed
                                      :start-evidence {:worker-id worker :started-at started
                                                       :timeout-ms (:timeout-ms j)})
                       (assoc (select-keys j [:id :runtime]) :status :claimed-without-result
                              :execution-outcome :unresolved))) (:jobs m))]
    (assoc standalone :manifest m :receipts receipts
           :supervisor-report (assoc (:supervisor-report standalone) :inventory-sha256 digest :jobs rows)
           :managed-source {:format :shard/source :version 1 :selection :gesso-assurance
                            :git-head head :scope nil :path nil :namespace nil
                            :preflight {:format :shard/preflight :version 1 :status :passed :git-head head
                                        :command ["bb" "script/gesso_test.clj" "preflight"]
                                        :duration-ms 1 :completed-at started}
                            :ygg-run-id basket :ygg-snapshot (str "pool/gesso@ygg-" basket)
                            :inventory-sha256 digest
                            :clones [{:dataset (str "pool/gesso/ygg-" basket "-1")
                                      :mountpoint (str (io/file root ".ygg" "workers" "1"))
                                      :guid (str n) :mounted? true}]})))

(defn- id [n] (format "00000000-0000-0000-0000-%012d" n))
(def requirements :claim-job/requirements)
(def subject :claim-job/subject-admission)

(deftest managed-interruption-and-retry-retain-original-evidence
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           r (run/bind-checkout! (selection/freeze! fixture/request) (id 1) root)
           make-input (fn [r n exits observe?]
                        (managed-input root r n (:attempt-input (#'retry-fixture/attempt r exits observe?))))
           evaluate #(run/evaluate-collected-attempt! %1 root %2)
           input (make-input r 1 {requirements 0} true)
           stopped (evaluate r input)
           first (#'retry/replay-history! r root [stopped] (id 2))
           next-run (:next-run first)
           failed-input (make-input next-run 2 {subject 7} false)
           timeout-input (-> failed-input
                             (assoc :exit-markers {})
                             (update :receipts #(mapv (fn [row] (assoc row :status :timed-out :exit-code nil)) %))
                             (update-in [:supervisor-report :jobs]
                                        #(mapv (fn [row] (assoc row :status :timed-out :exit-code nil
                                                               :execution-outcome :timed-out)) %)))
           timeout (evaluate next-run timeout-input)
           second (#'retry/replay-history! r root [stopped timeout] (id 3))
           failed-run (:next-run second)
           failed (evaluate failed-run (make-input failed-run 3 {subject 7} false))
           third (#'retry/replay-history! r root [stopped timeout failed] (id 4))
           final-run (:next-run third)
           success-input (make-input final-run 4 {subject 0} true)
           success (evaluate final-run success-input)
           history (#'retry/replay-history! r root [stopped timeout failed success] (id 5))]
       (is (= #{subject} (:retry-job-ids first) (:retry-job-ids second) (:retry-job-ids third)))
       (is (= :selected-execution-complete (:status history)))
       (is (= (:managed-source stopped) (get-in history [:jobs requirements :managed-source])))
       (is (= (:binding r) (get-in history [:jobs requirements :binding])))
       (is (= (:managed-source success) (get-in history [:jobs subject :managed-source])))
       (is (= [:incomplete :fail :fail :pass] (mapv :shard-overall (:attempt-dispositions history))))
       (is (= :timed-out (get-in timeout [:jobs "claim-job-subject-admission" :receipt :status])))
       (is (= 7 (get-in failed [:jobs "claim-job-subject-admission" :receipt :exit-code])))
       (is (= :none (:authority history)))
       (is (= :not-performed (:qualification history)))
       (doseq [bad [(dissoc input :managed-source)
                    (assoc-in input [:collection-boundary :workspace] :rechecked)
                    (assoc-in input [:managed-source :selection] :ordinary)
                    (assoc-in input [:managed-source :preflight :status] :failed)
                    (assoc-in input [:managed-source :inventory-sha256] "foreign")
                    (assoc-in input [:managed-source :git-head] fixture/revision)
                    (assoc-in input [:managed-source :clones 0 :mountpoint] "/foreign")
                    (assoc-in input [:supervisor-report :overall] :fail)
                    (update-in input [:supervisor-report :jobs]
                               #(mapv (fn [row] (if (= :claimed-without-result (:status row))
                                                 (assoc row :status :invented-interruption) row)) %))
                    (assoc-in input [:supervisor-report :jobs 0 :start-evidence :worker-id] "foreign")
                    (update-in input [:supervisor-report :jobs 0] dissoc :start-evidence)]]
         (is (thrown? clojure.lang.ExceptionInfo (evaluate r bad))))
       (is (thrown? clojure.lang.ExceptionInfo
                    (#'retry/replay-history! r root [stopped (#'retry-fixture/attempt next-run {subject 7} false)] (id 3))))
       (let [duplicate (evaluate next-run (make-input next-run 1 {subject 7} false))]
         (is (thrown? clojure.lang.ExceptionInfo (#'retry/replay-history! r root [stopped duplicate] (id 3)))))
       (is (thrown? clojure.lang.ExceptionInfo (evaluate final-run (assoc success-input :managed-source (:managed-source stopped)))))
       (spit (io/file root "tracked") "changed")
       (#'inventory/commit! root)
       (is (thrown? clojure.lang.ExceptionInfo (retry/recover! r root [stopped] (id 2))))))))

(deftest managed-dispositions-match-shard-report-protocol
  ;; Shard v3525 derives the overall result from terminal receipts and
  ;; unpublished artifacts, not from a caller-selected failure label.
  (let [t "2026-12-01T00:00:00Z"
        worker (id 99)
        manifest {:jobs [{:id "one" :timeout-ms 1000} {:id "two" :timeout-ms 1000}]}
        source {:preflight {:completed-at t}}
        receipt {:id "one" :status :passed :worker-id worker
                 :started-at t :completed-at t :duration-ms 0}
        start {:worker-id worker :started-at t :timeout-ms 1000}
        terminal (assoc receipt :start-evidence start)
        report {:overall :incomplete :unpublished []
                :jobs [terminal {:id "two" :status :claimed-without-result :start-evidence start}]}
        verify #(managed/verify-dispositions! manifest source %1 %2)
        reason #(-> (temp/error-data (fn [] (verify %1 %2))) :reason)
        both [receipt (assoc receipt :id "two")]
        complete (assoc report :overall :pass :jobs [terminal (assoc terminal :id "two")])
        failed (assoc receipt :id "two" :status :failed)
        failure (assoc complete :overall :fail :jobs [terminal (assoc failed :start-evidence start)])]
    (is (nil? (verify report [receipt])))
    (is (nil? (verify complete both)))
    (is (nil? (verify failure [receipt failed])))
    (is (nil? (verify (assoc complete :overall :incomplete :unpublished ["pending"]) both)))
    (doseq [[bad receipts] [[(assoc-in report [:jobs 1 :status] :invented-interruption) [receipt]]
                            [(assoc report :overall :fail) [receipt]]
                            [(assoc complete :overall :fail) both]
                            [(assoc complete :overall :incomplete) both]
                            [(assoc failure :overall :pass) [receipt failed]]
                            [(assoc failure :overall :incomplete) [receipt failed]]]]
      (is (= :wrong-managed-disposition (reason bad receipts))))))

(deftest managed-subprocess-outcomes-match-shard-evidence
  ;; The original selected managed inventory uses subprocess runtimes.
  (let [t "2026-12-01T00:00:00Z"
        worker (id 99)
        manifest {:runtimes {:jvm {:execution :subprocess}}
                  :jobs [{:id "one" :runtime :jvm :timeout-ms 1000}]}
        source {:preflight {:completed-at t}}
        receipt {:id "one" :runtime :jvm :status :passed :worker-id worker
                 :started-at t :completed-at t :duration-ms 0}
        start {:worker-id worker :started-at t :timeout-ms 1000}
        terminal (assoc receipt :start-evidence start :execution-outcome :completed)
        pending {:id "one" :runtime :jvm :status :claimed-without-result
                 :start-evidence start :execution-outcome :unresolved}
        report (fn [overall row] {:overall overall :unpublished [] :jobs [row]})
        verify #(managed/verify-dispositions! manifest source %1 %2)
        reason #(-> (temp/error-data (fn [] (verify %1 %2))) :reason)
        timed-out (assoc receipt :status :timed-out :duration-ms 1000)
        timeout-row (assoc timed-out :start-evidence start :execution-outcome :timed-out)
        evidence {:reason :response-timeout :seq 1 :observed-at t
                  :timeout-ms 1000 :elapsed-ms 1000}]
    (is (nil? (verify (report :pass terminal) [receipt])))
    (is (nil? (verify (report :incomplete pending) [])))
    (is (nil? (verify (report :fail timeout-row) [timed-out])))
    (doseq [[bad receipts]
            [[(report :pass (dissoc terminal :execution-outcome)) [receipt]]
             [(report :pass (assoc terminal :execution-outcome :timed-out)) [receipt]]
             [(report :pass (assoc terminal :timeout-evidence evidence)) [receipt]]
             [(report :fail (assoc timeout-row :timeout-evidence evidence)) [timed-out]]
             [(report :incomplete (assoc pending :execution-outcome :completed)) []]
             [(report :incomplete (assoc pending :execution-outcome :timed-out
                                                 :timeout-evidence evidence)) []]]]
      (is (= :wrong-managed-disposition (reason bad receipts))))))

(deftest managed-dispositions-respect-declared-prerequisites
  (let [t "2026-12-01T00:00:00Z"
        worker (id 99)
        manifest {:jobs [{:id "one" :timeout-ms 1000 :depends-on []}
                         {:id "two" :timeout-ms 1000 :depends-on []}]}
        dependent (assoc-in manifest [:jobs 1 :depends-on] ["one"])
        source {:preflight {:completed-at t}}
        receipt {:id "one" :status :passed :worker-id worker
                 :started-at t :completed-at t :duration-ms 0}
        start {:worker-id worker :started-at t :timeout-ms 1000}
        terminal (assoc receipt :start-evidence start)
        failed (assoc receipt :status :failed)
        blocked (assoc receipt :id "two" :status :blocked :blocked-by ["one"])
        partial {:overall :incomplete :unpublished []
                 :jobs [terminal {:id "two" :status :ready}]}
        failure {:overall :fail :unpublished []
                 :jobs [(assoc failed :start-evidence start) blocked]}
        waiting (assoc-in partial [:jobs 1 :status] :waiting)
        failed-partial (assoc-in waiting [:jobs 0 :status] :failed)
        complete (assoc partial :overall :pass :jobs [terminal (assoc terminal :id "two")])
        verify (fn [m report receipts] (managed/verify-dispositions! m source report receipts))
        reason (fn [m report receipts]
                 (:reason (temp/error-data #(verify m report receipts))))]
    (is (nil? (verify manifest partial [receipt])))
    (is (nil? (verify dependent partial [receipt])))
    (is (nil? (verify dependent failed-partial [failed])))
    (is (nil? (verify dependent failure [failed blocked])))
    (is (nil? (verify dependent complete [receipt (assoc receipt :id "two")])))
    (doseq [[m report receipts]
            [[manifest waiting [receipt]]
             [dependent waiting [receipt]]
             [dependent (assoc-in failed-partial [:jobs 1 :status] :ready) [failed]]
             [manifest failure [failed blocked]]
             [dependent (assoc-in failure [:jobs 1 :blocked-by] ["foreign"])
              [failed (assoc blocked :blocked-by ["foreign"])]]
             [dependent (assoc-in failure [:jobs 1 :blocked-by] [])
              [failed (assoc blocked :blocked-by [])]]
             [dependent (assoc-in failure [:jobs 1 :blocked-by] ["one" "one"])
              [failed (assoc blocked :blocked-by ["one" "one"])]]
             [dependent (assoc-in failure [:jobs 1 :blocked-by] ["foreign"]) [failed blocked]]
             [dependent (assoc failure :jobs [terminal blocked]) [receipt blocked]]
             [dependent (assoc complete :overall :fail :jobs [(assoc failed :start-evidence start) (assoc terminal :id "two")])
              [failed (assoc receipt :id "two")]]]]
      (is (= :wrong-managed-disposition (reason m report receipts))))))

(deftest managed-basket-collection-rechecks-source-and-origin
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           r (run/bind-checkout! (selection/freeze! fixture/request) (id 1) root)
           input (managed-input root r 1 (:attempt-input (#'retry-fixture/attempt r {requirements 0} true)))
           source (:managed-source input)
           basket (io/file (managed/basket-path root source))
           source-file (io/file basket "source.edn")
           workspace (io/file (get-in source [:clones 0 :mountpoint]))
           mode (atom :stable)
           reports (atom 0)
           shell! shell/sh]
       (.mkdirs workspace)
       (.mkdirs (io/file basket "results"))
       (.mkdirs (io/file basket "logs"))
       (spit (io/file basket "jobs.edn") (pr-str (:manifest input)))
       (spit source-file (pr-str source))
       (doseq [{:keys [id log] :as row} (:receipts input)]
         (spit (io/file basket "results" (str id ".edn")) (pr-str row))
         (spit (io/file basket log)
               (apply str (concat (map #(str "GESSO-ASSURANCE-EXECUTION " (pr-str %) "\n")
                                       (get-in input [:exit-markers id]))
                                  (map #(str controls/marker-prefix (pr-str %) "\n")
                                       (get-in input [:control-markers id]))))))
       (with-redefs [shell/sh (fn [& args]
                                (if (= ["shard" "report"] (vec (take 2 args)))
                                  (do (when (and (= 2 (swap! reports inc)) (= :changed @mode))
                                        (spit source-file (pr-str (assoc-in source [:preflight :duration-ms] 2))))
                                      {:exit 1 :out (pr-str (:supervisor-report input)) :err ""})
                                  (apply shell! args)))]
         (let [result (run/collect! r root (str basket))]
           (is (= source (:managed-source result)))
           (is (= :incomplete (:shard-overall result)))
           (is (= :not-observed (get-in result [:collection-boundary :workspace])))
           (is (= result (run/evaluate-collected-attempt! r root (:attempt-input result))))
           ;; Simulate removal of a stopped predecessor workspace, not ZFS
           ;; cleanup or custody. Its original basket must remain readable.
           (is (.isDirectory workspace))
           (io/delete-file workspace)
           (is (not (.exists workspace)))
           (is (= result (run/collect! r root (str basket))))
           (let [fresh (run/bind-checkout! (:plan r) (id 3) root)]
             (is (= (:plan r) (:plan fresh)))
             (is (not= (get-in r [:binding :run-id]) (get-in fresh [:binding :run-id])))
             (is (not= (get-in r [:binding :run-fingerprint]) (get-in fresh [:binding :run-fingerprint])))
             (is (= (dissoc (:binding r) :run-id :run-fingerprint)
                    (dissoc (:binding fresh) :run-id :run-fingerprint))))
           (is (= #{subject} (:retry-job-ids (retry/recover! r root [result] (id 2)))))
           (spit source-file (pr-str (assoc-in source [:preflight :duration-ms] 3)))
           (is (= :managed-retry-basket-changed
                  (:reason (temp/error-data #(retry/recover! r root [result] (id 2))))))
           (spit source-file (pr-str source))
           ;; A well-formed source record can still claim that preflight
           ;; finished after a job started. Check the actual collector.
           (spit source-file (pr-str (assoc-in source [:preflight :completed-at]
                                               "2026-12-01T00:00:00.000000001Z")))
           (is (= :wrong-managed-disposition
                  (:reason (temp/error-data #(run/collect! r root (str basket))))))
           (spit source-file (pr-str source))
           ;; An interrupted job may have start evidence without a receipt.
           (let [idx (first (keep-indexed (fn [i row]
                                           (when (= :claimed-without-result (:status row)) i))
                                         (get-in input [:supervisor-report :jobs])))
                 job (get-in input [:manifest :jobs idx])
                 early (assoc-in input [:supervisor-report :jobs idx :start-evidence]
                                 {:worker-id (get-in input [:receipts 0 :worker-id])
                                  :started-at "2026-11-30T23:59:59.999999999Z"
                                  :timeout-ms (:timeout-ms job)})]
             (is (some? idx))
             (is (= :wrong-managed-disposition
                    (:reason (temp/error-data #(run/evaluate-collected-attempt! r root early)))))))
         (reset! reports 0) (reset! mode :changed)
         (is (= :report-changed-during-collection
                (:reason (temp/error-data #(run/collect! r root (str basket))))))
         (spit source-file (pr-str (assoc source :ygg-run-id "20261201-000000-00000002")))
         (is (thrown? clojure.lang.ExceptionInfo (run/collect! r root (str basket)))))))))

(deftest candidate-recollects-managed-attempt-once
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           r (run/bind-checkout! (selection/freeze! (assoc fixture/request :selected-job-ids #{requirements}))
                                 (id 1) root)
           input (managed-input root r 1 (:attempt-input (#'retry-fixture/attempt r {requirements 0} true)))
           source (:managed-source input)
           basket (io/file (managed/basket-path root source))
           source-file (io/file basket "source.edn")
           shell! shell/sh
           evaluate! run/evaluate-collected-attempt!
           describe semantic-subject/describe-subject
           calls (atom 0)
           encodings (atom 0)]
       (.mkdirs (io/file basket "results"))
       (.mkdirs (io/file basket "logs"))
       (spit (io/file basket "jobs.edn") (pr-str (:manifest input)))
       (spit source-file (pr-str source))
       (doseq [{:keys [id log] :as row} (:receipts input)]
         (spit (io/file basket "results" (str id ".edn")) (pr-str row))
         (spit (io/file basket log)
               (apply str (concat (map #(str "GESSO-ASSURANCE-EXECUTION " (pr-str %) "\n")
                                       (get-in input [:exit-markers id]))
                                  (map #(str controls/marker-prefix (pr-str %) "\n")
                                       (get-in input [:control-markers id]))))))
       (with-redefs [shell/sh (fn [& args]
                                (if (= ["shard" "report"] (vec (take 2 args)))
                                  {:exit 0 :out (pr-str (:supervisor-report input)) :err ""}
                                  (apply shell! args)))]
         (let [collected (run/collect! r root (str basket))
               reconstruct! (fn [attempt] (#'candidate/reconstruct-attempt! root r attempt))
               elapsed (System/nanoTime)
               reconstructed (with-redefs [run/evaluate-collected-attempt! (fn [& args]
                                                                            (swap! calls inc)
                                                                            (apply evaluate! args))
                                           semantic-subject/describe-subject (fn [x]
                                                                               (swap! encodings inc)
                                                                               (describe x))]
                               (reconstruct! collected))]
           (prn {:candidate-reconstruction-ms (quot (- (System/nanoTime) elapsed) 1000000)
                 :evaluations @calls :subject-encodings @encodings})
           (is (= collected reconstructed))
           (is (= :passed (get-in reconstructed [:gate-report :gates :claim-control/original-assembly :status])))
           (is (= 1 @calls))
           (is (= :altered-collected-attempt
                  (:reason (temp/error-data #(reconstruct! (assoc collected :status :invented))))))
           (is (= :wrong-managed-source
                  (:reason (temp/error-data #(reconstruct! (assoc-in collected [:attempt-input :managed-source :ygg-run-id] "../../foreign"))))))
           (spit source-file (pr-str (update-in source [:preflight :duration-ms] inc)))
           (is (= :managed-basket-changed
                  (:reason (temp/error-data #(reconstruct! collected)))))))))))

(deftest retained-workspace-observation-is-not-historical-custody
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           r (run/bind-checkout! (selection/freeze! fixture/request) (id 1) root)
           input (managed-input root r 1 (:attempt-input (#'retry-fixture/attempt r {requirements 0} false)))
           source (:managed-source input)
           {:keys [dataset guid mountpoint]} (first (:clones source))
           mode (atom :matched)
           reads (atom 0)
           mount-id (atom "42")
           shell! shell/sh
           observe #(run/observe-managed-workspaces! (:binding r) source)
           status #(get-in (observe) [:workspaces 0 :observation])]
       (is (= :workspace-absent (status)))
       (.mkdirs (.getParentFile (io/file mountpoint)))
       (#'inventory/git! root "clone" "-q" root mountpoint)
       ;; Real Git checkout, synthetic native command responses. Do not
       ;; treat this positive control as an actual ZFS/mount observation.
       (with-redefs [shell/sh (fn [& args]
                                (case (first args)
                                  "zfs" (do (swap! reads inc)
                                            (if (= :unavailable @mode)
                                              (throw (java.io.IOException. "missing zfs"))
                                              {:exit 0 :out (str dataset "\t"
                                                               (if (or (= :foreign-guid @mode)
                                                                       (and (= :changed @mode) (> @reads 1))) "foreign" guid)
                                                               "\t" (:ygg-snapshot source) "\t" mountpoint "\tyes\n") :err ""}))
                                  "findmnt" (let [row (str (if (= :foreign-mount @mode) "other" dataset)
                                                           " zfs " (cond (= :malformed-id @mode) "0"
                                                                         (and (= :remounted @mode) (> @reads 1)) "43"
                                                                         :else @mount-id)
                                                           (if (and (= :changed-device @mode) (> @reads 1)) " 0:99 " " 0:42 ")
                                                           (if (= :subtree @mode) "/subtree" "/") "\n")]
                                              (is (= ["findmnt" "-n" "-r" "-o" "SOURCE,FSTYPE,ID,MAJ:MIN,FSROOT"
                                                      "--mountpoint" mountpoint] (vec args)))
                                              {:exit 0 :out (if (= :stacked @mode) (str row row) row) :err ""})
                                  (apply shell! args)))]
         (let [result (observe)]
           (is (= :current-mounts-matched (:status result)))
           (is (= :current-checkout-matched (get-in result [:workspaces 0 :observation])))
           (let [identity (get-in result [:workspaces 0 :mount-identity])]
             (is (= {:source dataset :filesystem "zfs" :mount-id "42" :device "0:42" :root "/"}
                    (select-keys identity [:source :filesystem :mount-id :device :root])))
             (is (re-matches #"mnt:\[[0-9]+\]" (:mount-namespace identity)))
             (is (integer? (get-in identity [:directory :inode])))
             ;; A later independently matched sample must retain its changed
             ;; kernel identity, rather than collapsing to the old assessment.
             (reset! mount-id "44")
             (let [successor (observe)]
               (is (= :current-mounts-matched (:status successor)))
               (is (= "44" (get-in successor [:workspaces 0 :mount-identity :mount-id])))
               (is (not= result successor)))
             (reset! mount-id "42"))
           (is (= :not-observed (:historical-worker-custody result)))
           (is (= :not-performed (:qualification result)))
           (is (= :none (:authority result))))
         (doseq [[m expected] [[:unavailable :native-observer-unavailable]
                              [:foreign-guid :dataset-identity-mismatch]
                              [:foreign-mount :mount-identity-mismatch]
                              [:malformed-id :mount-identity-mismatch]
                              [:subtree :mount-identity-mismatch]
                              [:stacked :mount-identity-mismatch]
                              [:changed :mount-changed-during-check]
                              [:remounted :mount-changed-during-check]
                              [:changed-device :mount-changed-during-check]]]
           (reset! reads 0) (reset! mode m)
           (is (= expected (status))))
         (reset! mode :matched)
         (spit (io/file mountpoint "tracked") "changed")
         (is (= :checkout-mismatch (status)))
         (#'inventory/git! mountpoint "checkout" "--" "tracked")
         (is (= :current-checkout-matched (status))))))))

(deftest retained-worker-records-correlate-terminal-jobs-with-indexed-phases
  (temp/with-temp-dir
   (fn [dir]
     (let [worker (id 91) successor (id 92)
           t0 "2026-12-01T00:00:00Z" t1 "2026-12-01T00:00:01Z"
           t2 "2026-12-01T00:00:02Z" t3 "2026-12-01T00:00:03Z"
           t4 "2026-12-01T00:00:04Z" t5 "2026-12-01T00:00:05Z"
           clone {:dataset "pool/gesso/clone-1" :guid "1" :mountpoint "/recorded/1"}
           source {:clones [clone]}
           manifest {:jobs [{:id "one" :timeout-ms 1000} {:id "two" :timeout-ms 2000}]}
           receipts [{:id "one" :worker-id worker :runtime :jvm :status :passed
                      :started-at t1 :completed-at t2}
                     {:id "two" :worker-id successor :runtime :browser :status :blocked
                      :started-at t4 :completed-at t4}]
           log (io/file dir "worker-1.log")
           phase (io/file dir "worker-1-phase-1.log")
           first-log (str "SHARD WORKER " worker " runtime :jvm jobs 1\n"
                          "SHARD WORKER LOOP START " worker " " t0 "\n"
                          "SHARD JOB START one " t1 " timeout-ms 1000\n"
                          "SHARD JOB one passed\n"
                          "SHARD WORKER LOOP END " worker " " t3 "\n")
           second-log (str "SHARD WORKER " successor " runtime :browser jobs 1\n"
                           "SHARD WORKER LOOP START " successor " " t3 "\n"
                           "SHARD JOB two blocked\n"
                           "SHARD WORKER LOOP END " successor " " t5 "\n")
           observe #(managed/observe-worker-records! source manifest receipts dir)
           observations #(mapv :observation (:jobs (observe)))]
       (is (= [:worker-record-missing :worker-record-missing] (observations)))
       (spit log first-log) (spit phase second-log)
       (let [result (observe)]
         (is (= :terminal-records-matched (:status result)))
         (is (= [:record-matched :record-matched] (mapv :observation (:jobs result))))
         (is (= [clone clone] (mapv #(get-in % [:record :clone]) (:jobs result))))
         (is (= [0 1] (mapv #(get-in % [:record :phase]) (:jobs result))))
         (is (= :not-observed (:historical-worker-custody result) (:worker-termination result)))
         (is (= :none (:authority result)))
         (is (= :not-performed (:qualification result))))
       (doseq [changed [(str/replace first-log "1000" "1001")
                        (str/replace first-log "one passed" "one failed")
                        (str/replace first-log "runtime :jvm" "runtime :browser")
                        (str/replace first-log (str "one " t1) (str "one " t0))
                        (str/replace first-log (str "LOOP END " worker " " t3)
                                     (str "LOOP END " worker " " t1))
                        (str/replace first-log "SHARD JOB one passed\n"
                                     "SHARD JOB one passed\nSHARD JOB one passed\n")]]
         (spit log changed)
         (is (= :incomplete (:status (observe))))
         (is (= :worker-record-mismatch (first (observations)))))
       (spit log first-log)
       ;; Duplicate identity in another phase is ambiguous, even if the
       ;; terminal receipt and its original log have not been modified.
       (spit (io/file dir "worker-1-phase-2.log") first-log)
       (is (= :worker-record-ambiguous (first (observations))))
       (.delete (io/file dir "worker-1-phase-2.log"))
       ;; A second worker claiming the same job cannot be ignored.
       (spit phase (str/replace second-log "SHARD JOB two blocked"
                                "SHARD JOB one passed\nSHARD JOB two blocked"))
       (is (= :worker-record-mismatch (first (observations))))
       (spit phase (str/replace second-log (str "LOOP START " successor " " t3)
                                (str "LOOP START " successor " " t2)))
       (is (= :incomplete (:status (observe))))
       (spit phase second-log)
       (is (= :terminal-records-matched (:status (observe))))
       ;; Every observed job belongs to a correlated terminal receipt, even
       ;; in ordinary phases without a persistent JVM replacement. A valid
       ;; receipt for one must not conceal an unrelated job in the log.
       (doseq [extra [(str "SHARD JOB START ghost " t2 " timeout-ms 1000\n")
                      "SHARD JOB ghost passed\n"
                      (str "SHARD JOB START ghost " t2 " timeout-ms 1000\n"
                           "SHARD JOB ghost passed\n")]]
         (spit log (str/replace first-log "SHARD JOB one passed\n"
                                (str "SHARD JOB one passed\n" extra)))
         (let [result (observe)]
           (is (= :incomplete (:status result)))
           (is (= [:record-matched :record-matched] (mapv :observation (:jobs result))))
           (is (= :none (:authority result)))))
       (spit log first-log)
       (is (= :terminal-records-matched (:status (observe))))
       ;; Disallow a linked file even when its contents look correct.
       (.delete phase)
       (java.nio.file.Files/createSymbolicLink (.toPath phase) (.toPath log)
                                               (make-array java.nio.file.attribute.FileAttribute 0))
       (is (= :incomplete (:status (observe))))))))

(deftest retained-single-owner-jobs-must-be-serial
  (temp/with-temp-dir
   (fn [dir]
     (let [worker (id 91)
           t0 "2026-12-01T00:00:00Z" t1 "2026-12-01T00:00:01Z"
           t2 "2026-12-01T00:00:02Z" t3 "2026-12-01T00:00:03Z"
           t4 "2026-12-01T00:00:04Z" t5 "2026-12-01T00:00:05Z"
           source {:clones [{:dataset "pool/gesso/clone-1" :guid "1" :mountpoint "/recorded/1"}]}
           manifest {:jobs [{:id "one" :timeout-ms 1000}
                            {:id "two" :timeout-ms 2000}
                            {:id "three" :timeout-ms 1000}]}
           receipts [{:id "one" :worker-id worker :runtime :jvm :status :passed
                      :started-at t1 :completed-at t2}
                     {:id "two" :worker-id worker :runtime :jvm :status :passed
                      :started-at t2 :completed-at t4}
                     {:id "three" :worker-id worker :runtime :jvm :status :blocked
                      :started-at t4 :completed-at t4}]
           log (io/file dir "worker-1.log")
           one-start (str "SHARD JOB START one " t1 " timeout-ms 1000\n")
           one-end "SHARD JOB one passed\n"
           two-start #(str "SHARD JOB START two " % " timeout-ms 2000\n")
           two-end "SHARD JOB two passed\n"
           blocked "SHARD JOB three blocked\n"
           observe (fn [rows & body]
                     (spit log (str "SHARD WORKER " worker " runtime :jvm jobs 3\n"
                                    "SHARD WORKER LOOP START " worker " " t0 "\n"
                                    (apply str body)
                                    "SHARD WORKER LOOP END " worker " " t5 "\n"))
                     (managed/observe-worker-records! source manifest rows dir))]
       (is (= :terminal-records-matched
              (:status (observe receipts one-start one-end (two-start t2) two-end blocked))))
       ;; Both receipts match individually, but their intervals overlap.
       (doseq [result [(observe (assoc-in receipts [1 :started-at] t1)
                               one-start one-end (two-start t1) two-end blocked)
                       ;; Even nonoverlapping times cannot excuse concurrent dispatch markers.
                       (observe receipts one-start (two-start t2) one-end two-end blocked)
                       ;; Blocked receipts also belong to the serial worker loop.
                       (observe (-> receipts (assoc-in [2 :started-at] t3)
                                             (assoc-in [2 :completed-at] t3))
                                one-start one-end (two-start t2) blocked two-end)]]
         (is (= [:record-matched :record-matched :record-matched] (mapv :observation (:jobs result))))
         (is (= :incomplete (:status result)))
         (is (= :none (:authority result))))
       (is (= :terminal-records-matched
              (:status (observe receipts one-start one-end (two-start t2) two-end blocked))))))))
