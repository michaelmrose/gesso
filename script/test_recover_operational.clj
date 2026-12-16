;; bb -cp src script/test_recover_operational.clj
(load-file "script/recover_operational.clj")
(require '[clojure.test :refer [deftest is run-tests]])

(def workspace {:version 1 :source-path "/repo" :source-dataset "tank/repo"
                :status :ready :run-id "original" :clones [{:guid "1"}]})
(def bound {:binding {:run-id "adverse"}})
(def fixture-source {:clones (:clones workspace) :inventory-sha256 "digest" :preflight {:completed-at "2026-01-01T00:00:00Z"}})
(def jobs (mapv #(hash-map :id (str "job-" %)) (range 18)))
(def manifest {:version 2 :jobs jobs :inventory-sha256 "digest"})
(def attempt
  {:format :gesso.assurance/run-correlation :version 1 :run bound :binding (:binding bound)
   :managed-source fixture-source :shard-overall :incomplete
   :attempt-input
   {:managed-source fixture-source :manifest manifest :receipts []
    :supervisor-report {:format :shard/report :overall :incomplete :inventory-sha256 "digest"
                        :jobs (assoc jobs 0 {:id "job-0" :status :claimed-without-result
                                            :start-evidence {:started-at "2026-01-01T00:00:01Z"}})}}})

(deftest require-started-adverse-predecessor
  (let [check #(adverse! % bound fixture-source manifest (java.time.Instant/parse "2026-01-01T00:00:02Z"))]
    (is (nil? (check attempt)))
    (doseq [invalid [(assoc attempt :run {})
                     (assoc attempt :managed-source {})
                     (assoc-in attempt [:attempt-input :supervisor-report :jobs] jobs)
                     (assoc-in attempt [:attempt-input :supervisor-report :jobs 0 :status] :passed)
                     (assoc-in attempt [:attempt-input :receipts] [{:completed-at "2026-01-01T00:00:03Z"}])
                     (-> attempt (assoc :shard-overall :pass)
                         (assoc-in [:attempt-input :supervisor-report :overall] :pass))]]
      (is (thrown? Exception (check invalid))))))

(defn exercise [scenario]
  (fs/with-temp-dir [tmp {}]
    (let [dir (str (fs/canonicalize tmp))
          run (str (fs/create-dir (fs/file dir "original basket")))
          calls (atom [])
          ;; Each stop inspection reads the same inventory twice. Change it
          ;; only between inspections, when the first collector has run.
          mounted! (fn [& _]
                     (if (and (seq @calls) (= scenario :changed))
                       (assoc workspace :run-id "replacement") workspace))
          phases (fn [& _]
                   (let [change (when (seq @calls) scenario)]
                     [{:launch {:launch-id (if (= change :launch) "other" "original")}
                       :records [{:job "job-0" :wrapper (if (= change :wrapper) 21 11)
                                  :pin {:id (if (= change :pin) "new" "old")}}]}]))
          process (fn [{:keys [out]} & args]
                    (let [cmd (vec args)
                          collect ["bb" "assurance:collect" (str dir "/run.edn") run]
                          op (cond
                               (= cmd collect) (if (empty? @calls) :first :second)
                               (= cmd ["ygg" "clean" "--expect-status" (pr-str workspace)]) :clean
                               (= cmd ["ygg" "status" "--edn"]) :idle
                               :else (throw (ex-info "Unexpected command" {:cmd cmd})))]
                      (swap! calls conj op)
                      (when (#{:first :second} op)
                        (spit out (str (when (= op :second) "\n")
                                       (pr-str (cond
                                                 (= scenario :foreign) (assoc attempt :binding {})
                                                 (and (= scenario :mismatch) (= op :second))
                                                 (assoc attempt :extra true)
                                                 :else attempt)))))
                      (delay {:exit (if (= scenario op) 1 0) :err ""
                              :out (pr-str (if (= scenario :busy) workspace
                                               (assoc (select-keys workspace [:version :source-path :source-dataset])
                                                      :status :idle :clones [])))})))]
      (spit (fs/file dir "run.edn") (pr-str bound))
      (spit (fs/file run "jobs.edn") (pr-str manifest))
      (spit (fs/file run "source.edn") (pr-str fixture-source))
      (spit (fs/file dir "interrupt-request.edn") (pr-str {:basket run :job "job-0"}))
      (spit (fs/file dir "manifest-check.edn")
            (pr-str {:status :inventory-matched :binding (:binding bound)}))
      (with-redefs [managed/basket-path (constantly run) managed/verify-source! (constantly fixture-source)
                    mounted mounted! inventory phases inspect! (constantly nil) p/process process]
        (binding [*out* (java.io.StringWriter.)]
          (if (= scenario :ok)
            (recover! dir run "1")
            (is (thrown? Exception (recover! dir run "1"))))))
      (is (java.time.Instant/parse (str/trim (slurp (fs/file dir "adverse-stopped-at.txt")))))
      (when (= scenario :ok)
        (let [summary (row dir "stop-check.edn")]
          (is (= 1 (:phases summary) (:retired summary)))
          (is (not (contains? summary :worker-records)))))
      (when (#{:ok :mismatch} scenario)
        (is (= attempt (row dir "adverse-attempt.edn")))
        (is (= (= scenario :ok) (= attempt (row dir "adverse-recollected.edn")))))
      [@calls (slurp (fs/file dir "recovery.status"))])))

(deftest original-path-and-guarded-cleanup
  (doseq [[scenario calls status]
          [[:first [:first] "adverse-collection-refused"]
           [:foreign [:first] "adverse-collection-refused"]
           [:changed [:first] "cleanup-preconditions-changed"]
           [:launch [:first] "cleanup-preconditions-changed"]
           [:pin [:first] "cleanup-preconditions-changed"]
           [:wrapper [:first] "cleanup-preconditions-changed"]
           [:clean [:first :clean] "cleanup-unconfirmed"]
           [:busy [:first :clean :idle] "cleanup-unconfirmed"]
           [:second [:first :clean :idle :second] "recollection-refused"]
           [:mismatch [:first :clean :idle :second] "evidence-mismatch"]
           [:ok [:first :clean :idle :second] "adverse-preserved"]]]
    (is (= [calls status] (exercise scenario)) (name scenario))))

(let [{:keys [fail error]} (run-tests)]
  (when (pos? (+ fail error)) (System/exit 1)))
