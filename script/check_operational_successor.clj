;; Compare the two managed attempts without importing predecessor results
;; into the successor. The normal binder and manifest checker validate each
;; run individually, including the derived fingerprint and prepared commands.
(load-file (str (babashka.fs/parent *file*) "/recover_operational.clj"))

(defn selected-ids [inventory]
  (let [jobs (:jobs inventory)
        ids (set (map :id jobs))]
    (ensure! (and (= 18 (count jobs) (count ids)) (every? string? ids))
             "Expected eighteen distinct managed jobs")
    ids))

(defn check-bindings! [plan previous current]
  (let [a (:binding previous) b (:binding current)]
    (ensure! (and (= plan (:plan previous) (:plan current))
                  (get-in a [:artifact-binding :receipt])
                  (every? (fn [k] (and (seq (k a)) (seq (k b)) (not= (k a) (k b))))
                          [:run-id :run-fingerprint])
                  (= (dissoc a :run-id :run-fingerprint)
                     (dissoc b :run-id :run-fingerprint)))
             "Expected fresh run identity with unchanged plan, revision, environment and artifact")))

(defn check-sources! [prior source stopped]
  (ensure! (and (not= (:ygg-run-id prior) (:ygg-run-id source))
                (not= (:ygg-snapshot prior) (:ygg-snapshot source))
                (not-any? (set (map :guid (:clones prior))) (map :guid (:clones source)))
                (not (.isAfter stopped (java.time.Instant/parse (get-in source [:preflight :completed-at])))))
           "Successor reused a workspace or preceded the observed stop"))

(defn check-pass! [attempt ids]
  (let [{:keys [supervisor-report receipts]} (:attempt-input attempt)]
    (ensure! (and (= :pass (:overall supervisor-report) (:shard-overall attempt))
                  (= :selected-checks-passed-only (get-in attempt [:execution-summary :combined-selected :status]))
                  (= ids (selected-ids supervisor-report) (selected-ids {:jobs receipts}))
                  (every? #(= :passed (:status %)) (concat receipts (:jobs supervisor-report))))
             "Successor jobs or combined selected checks did not pass")))

(defn check-result! [root dir basket previous current ids stopped]
  (let [attempt (row dir "attempt.edn")
        {:keys [manifest managed-source]} (:attempt-input attempt)
        source (row basket "source.edn")]
    (ensure! (and (= current (:run attempt)) (= (:binding current) (:binding attempt))
                  (= manifest (row basket "jobs.edn"))
                  (= source managed-source (:managed-source attempt))
                  (= basket (managed/basket-path root source))
                  (= ids (selected-ids manifest)))
             "Expected successor collection on its own bound basket")
    (check-pass! attempt ids)
    (managed/verify-source! (:binding current) root manifest source)
    (check-sources! previous source stopped)
    (spit (fs/file dir "retained.edn") (pr-str (mounted root source)))))

(defn check-successor! [work predecessor & [basket]]
  (let [root (str (fs/canonicalize "."))
        dir (checked-file work "successor")
        previous (row work "run.edn")
        attempt (row work "adverse-attempt.edn")
        source (row predecessor "source.edn")
        manifest (row predecessor "jobs.edn")
        stopped (java.time.Instant/parse (str/trim (slurp (checked-file work "adverse-stopped-at.txt"))))
        current (row dir "run.edn")
        ids (selected-ids manifest)]
    (ensure! (and (= predecessor (managed/basket-path root source))
                  (= attempt (row work "adverse-recollected.edn"))
                  (= ids (selected-ids (row dir "inventory.edn"))))
             "Predecessor evidence or successor selection changed")
    (managed/verify-source! (:binding previous) root manifest source)
    (adverse! attempt previous source manifest stopped)
    (check-bindings! (row work "plan.edn") previous current)
    (when basket
      (check-result! root dir basket source current ids stopped))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply check-successor! *command-line-args*))
