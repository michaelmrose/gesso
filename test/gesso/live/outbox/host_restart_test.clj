(ns gesso.live.outbox.host-restart-test
  "v2107: the concrete canonical Gesso/Biff host survives three distinct JVMs.

   Unlike the earlier node-only restart fixture, each phase independently
   assembles a current Gesso application and starts the fixed host inventory
   with real persistent XTDB/Live providers and managed outbox lifecycle.
   The first host hard-halts AFTER source acceptance, BEFORE acknowledgment.
   The second reclaims and re-emits; the third verifies terminal durability.
   Each phase uses a distinct JVM default timezone over the same store.
   This demonstrates at-least-once-compatible source acceptance, NOT browser
   receipt, exactly-once execution, or arbitrary storage-failure tolerance."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]])
  (:import [java.nio.file Files Path]
           [java.util.concurrent TimeUnit]))

;; The outer deadline includes a cold JVM, Clojure loading, XTDB startup
;; and the bounded physical transport observations. Under parallel Ygg
;; load the child reached the transport probe only near the old 100s cap.
;; Keep the phase deadline finite without changing any inner deadlines.
(def ^:private child-timeout-seconds 240)

(defn- capture-thread-dump! [^Process process ^Path log]
  ;; Preserve a live stack before forcibly terminating a timed-out child.
  ;; Attach can be unavailable in an isolated worker; failure to capture
  ;; diagnostics must not conceal the original timeout or prevent cleanup.
  (try
    (let [jcmd (str (System/getProperty "java.home") "/bin/jcmd")
          builder (ProcessBuilder.
                   (into-array String [jcmd (str (.pid process)) "Thread.print" "-l"]))]
      (.redirectErrorStream builder true)
      (.redirectOutput builder (.toFile log))
      (let [diagnostic (.start builder)]
        (try
          (if (.waitFor diagnostic 5 TimeUnit/SECONDS)
            {:exit (.exitValue diagnostic)}
            {:exit :timed-out})
          (finally
            (when (.isAlive diagnostic)
              (.destroyForcibly diagnostic)
              (.waitFor diagnostic 2 TimeUnit/SECONDS))))))
    (catch java.io.IOException error
      {:exit :unavailable :message (.getMessage error)})))

(defn- await-child! [^Process process timeout-seconds ^Path thread-log]
  (try
    (if (.waitFor process timeout-seconds TimeUnit/SECONDS)
      {:exit (.exitValue process)}
      {:exit :timed-out
       :thread-dump (capture-thread-dump! process thread-log)})
    (finally
      (when (.isAlive process)
        (.destroyForcibly process)
        (.waitFor process 5 TimeUnit/SECONDS)))))

(defn- child! [^Path root phase zone]
  (let [java (str (System/getProperty "java.home") "/bin/java")
        output (.resolve root (str phase ".edn"))
        log (.resolve root (str phase ".log"))
        thread-log (.resolve root (str phase ".threads.log"))
        cmd [java "-Xmx1024m"
             "--add-opens=java.base/java.nio=ALL-UNNAMED"
             "--enable-native-access=ALL-UNNAMED"
             "-Dio.netty.tryReflectionSetAccessible=true"
             "-Dio.netty.noUnsafe=false"
             "-cp" (System/getProperty "java.class.path")
             "clojure.main" "-m" "gesso.live.outbox.host-restart-child"
             phase (str root) (str output)]
        builder (ProcessBuilder. (into-array String cmd))]
    (.put (.environment builder) "TZ" zone)
    (.redirectErrorStream builder true)
    (.redirectOutput builder (.toFile log))
    (let [started (System/nanoTime)
          process (.start builder)
          {:keys [exit thread-dump]} (await-child! process child-timeout-seconds thread-log)
          elapsed-ms (quot (- (System/nanoTime) started) 1000000)
          report (when (and (= 0 exit)
                            (Files/exists output
                                          (make-array java.nio.file.LinkOption 0)))
                   (edn/read-string (slurp (.toFile output))))]
      {:exit exit
       :elapsed-ms elapsed-ms
       :timeout-seconds child-timeout-seconds
       :report report
       :log (when-not (= 0 exit)
              (let [contents (slurp (.toFile log))]
                (str (subs contents (max 0 (- (count contents) 6000)))
                     (when thread-dump
                       (str "\nTimed-out child thread dump: " (pr-str thread-dump) "\n"
                            (when (Files/exists thread-log (make-array java.nio.file.LinkOption 0))
                              (slurp (.toFile thread-log))))))))})))

(defn- require-completed-phase! [phase {:keys [exit report] :as result}]
  ;; No phase-dependent assertions or successor launch without a completed
  ;; child and its report. Preserve the original failure and thread dump.
  (when-not (and (= 0 exit) (map? report))
    (throw (ex-info "Host restart phase did not complete"
                    (assoc (select-keys result [:exit :elapsed-ms :timeout-seconds :log])
                           :error/type ::incomplete-phase :phase phase))))
  result)

(deftest incomplete-child-phase-is-refused-test
  (doseq [result [{:exit :timed-out :elapsed-ms 100000 :timeout-seconds 100
                   :log "captured stack" :report nil}
                  {:exit 2 :elapsed-ms 1200 :timeout-seconds 100
                   :log "child failed" :report {:phase :crash}}
                  {:exit 0 :elapsed-ms 1200 :timeout-seconds 100 :report nil}]]
    (is (= (assoc (select-keys result [:exit :elapsed-ms :timeout-seconds :log])
                  :error/type ::incomplete-phase :phase "crash")
           (try (require-completed-phase! "crash" result) nil
                (catch clojure.lang.ExceptionInfo error (ex-data error))))))
  (let [result {:exit 0 :report {:phase :crash}}]
    (is (identical? result (require-completed-phase! "crash" result)))))

(defn- cleanup! [^Path root]
  (doseq [entry (reverse (file-seq (.toFile root)))]
    (io/delete-file entry true)))

(deftest timed-out-child-is-inspected-before-termination-test
  (let [root (Files/createTempDirectory
              "gesso-host-timeout-"
              (make-array java.nio.file.attribute.FileAttribute 0))
        log (.resolve root "child.log")
        thread-log (.resolve root "child.threads.log")
        java (str (System/getProperty "java.home") "/bin/java")
        builder (ProcessBuilder.
                 (into-array String [java "-cp" (System/getProperty "java.class.path")
                                     "clojure.main" "-e" "(Thread/sleep 60000)"]))]
    (.redirectErrorStream builder true)
    (.redirectOutput builder (.toFile log))
    (try
      (let [process (.start builder)
            observed (atom nil)]
        ;; Exercise the timeout and teardown even where JDK attach is forbidden.
        (with-redefs [capture-thread-dump!
                      (fn [child path]
                        (reset! observed [(.pid ^Process child) (.isAlive ^Process child) path])
                        {:exit :unavailable})]
          (is (= {:exit :timed-out :thread-dump {:exit :unavailable}}
                 (await-child! process 0 thread-log))))
        (is (= [(.pid process) true thread-log] @observed))
        (is (not (.isAlive process))))
      (finally (cleanup! root)))))

(deftest concrete-host-crash-reclaim-and-terminal-reopen-across-jvms-test
  (let [root (Files/createTempDirectory
              "gesso-v2107-host-restart-"
              (make-array java.nio.file.attribute.FileAttribute 0))]
    (try
      (let [crash (require-completed-phase! "crash" (child! root "crash" "America/Los_Angeles"))]
        (is (= 0 (:exit crash)) (:log crash))
        (is (= "America/Los_Angeles" (get-in crash [:report :default-zone])))
        (is (= :crash (get-in crash [:report :phase])))
        (is (true? (get-in crash [:report :source-accepted?])))
        (is (= :leased (get-in crash [:report :pre-ack-status])))
        (is (nil? (get-in crash [:report :pre-ack-receipt])))
        (is (uuid? (get-in crash [:report :lease-id])))
        (let [{:keys [intent attempted-ack lease-id]} (:report crash)]
          (is (= (:xt/id intent) (:intent-id attempted-ack)))
          (is (= lease-id (:gesso.live.outbox/lease-id intent) (:lease-id attempted-ack)))
          (is (= "before-hard-crash" (:gesso.live.outbox/lease-owner intent) (:worker-id attempted-ack)))
          (is (uuid? (get-in attempted-ack [:receipt :receipt-id]))))
        (is (true? (get-in crash [:report :progression?])))
        (is (= 9 (count (get-in crash [:report :cut :domain]))))
        (is (= {:leased 1 :pending 9}
               (frequencies (map :gesso.live.outbox/status (get-in crash [:report :cut :outbox])))))
        (is (= {:route 1 :source 1 :listener 2}
               (select-keys (get-in crash [:report :physical-cut]) [:route :source :listener])))
        (is (= 1 (get-in crash [:report :write-timeouts])))
        (is (pos? (get-in crash [:report :healthy-frames] 0)))
        (is (= :pending (get-in crash [:report :foreign-status])))
        (is (integer? (get-in crash [:report :pid])))
        (is (= 4 (count (get-in crash [:report :module-ids]))))
        (when (and (= 0 (:exit crash)) (:report crash))
          (let [recovery (require-completed-phase! "recover" (child! root "recover" "Asia/Kolkata"))]
            (is (= 0 (:exit recovery)) (:log recovery))
            (is (= "Asia/Kolkata" (get-in recovery [:report :default-zone])))
            (is (= :recover (get-in recovery [:report :phase])))
            (is (true? (get-in recovery [:report :recovered?])))
            (is (= :leased (get-in recovery [:report :before-status])))
            (is (= :dispatch-accepted
                   (get-in recovery [:report :after-status])))
            (is (true? (get-in recovery [:report :reclaimed?])))
            (is (true? (get-in recovery [:report :new-lease?])))
            (is (true? (get-in recovery [:report :receipt?])))
            (let [{:keys [prior-intent successor terminal]} (:report recovery)]
              (is (= (get-in crash [:report :intent]) prior-intent))
              (is (= :stale-lease (get-in successor [:old-ack-refusal :reason])))
              (is (= (:xt/id prior-intent) (:xt/id (:lease successor)) (:xt/id terminal)))
              (is (= (:gesso.live.outbox/lease-id (:lease successor))
                     (:gesso.live.outbox/lease-id terminal)))
              (is (= (:receipt-id successor) (:gesso.live.outbox/dispatch-receipt-id terminal)))
              (is (not= (get-in crash [:report :attempted-ack :receipt :receipt-id])
                        (:receipt-id successor))))
            (is (true? (get-in recovery [:report :progression?])))
            (is (= (get-in crash [:report :cut]) (get-in recovery [:report :initial-cut])))
            (is (= (get-in crash [:report :cut :domain]) (get-in recovery [:report :cut :domain])))
            (is (= {:dispatch-accepted 9 :pending 1}
                   (frequencies (map :gesso.live.outbox/status (get-in recovery [:report :cut :outbox])))))
            (is (true? (get-in recovery [:report :transport-cleanup?])))
            (is (zero? (get-in recovery [:report :write-timeouts] -1)))
            (is (pos? (get-in recovery [:report :healthy-frames] 0)))
            (is (= :pending (get-in recovery [:report :foreign-status])))
            (is (= (get-in crash [:report :logical-event])
                   (get-in recovery [:report :logical-event])))
            (is (= (get-in crash [:report :module-ids])
                   (get-in recovery [:report :module-ids])))
            (is (not= (get-in crash [:report :pid])
                      (get-in recovery [:report :pid])))
            (when (and (= 0 (:exit recovery)) (:report recovery))
              (let [verification (require-completed-phase! "verify" (child! root "verify" "Asia/Tokyo"))]
                (is (= 0 (:exit verification)) (:log verification))
                (is (= "Asia/Tokyo" (get-in verification [:report :default-zone])))
                (is (= :verify (get-in verification [:report :phase])))
                (is (true? (get-in verification [:report :verified?])))
                (is (= (get-in recovery [:report :terminal])
                       (get-in verification [:report :terminal])))
                (is (= :dispatch-accepted
                       (get-in verification [:report :status])))
                (is (= :pending
                       (get-in verification [:report :foreign-status])))
                (is (zero? (get-in verification [:report :resends] -1)))
                (is (= (get-in crash [:report :module-ids])
                       (get-in verification [:report :module-ids])))
                (is (= (get-in recovery [:report :cut]) (get-in verification [:report :cut])))
                (is (true? (get-in verification [:report :transport-cleanup?])))
                (is (zero? (get-in verification [:report :write-timeouts] -1)))
                (is (pos? (get-in verification [:report :healthy-frames] 0)))
                (doseq [phase [crash recovery verification]]
                  (let [r (:report phase)]
                    (is (pos? (:sample-count r 0)))
                    (is (every? true? (map (fn [[k bound]]
                                             (<= 0 (get (:transport-maxima r) k -1) bound))
                                           {:route 2 :source 2 :authorization 2 :pending 4 :queue 2 :listener 4})))))
                (prn :restart-phase-elapsed-ms (mapv #(select-keys % [:elapsed-ms :timeout-seconds])
                                                     [crash recovery verification]))
                (prn :restart-pressure (mapv #(select-keys (:report %) [:phase :physical-cut :transport-maxima :sample-count :healthy-frames :write-timeouts :transport-cleanup?])
                                             [crash recovery verification]))
                (is (= 3
                       (count (set (map #(get-in % [:report :pid])
                                        [crash recovery verification]))))))))))
      (finally (cleanup! root)))))
