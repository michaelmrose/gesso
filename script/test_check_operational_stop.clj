;; bb -cp src script/test_check_operational_stop.clj
(load-file "script/check_operational_stop.clj")
(require '[clojure.test :refer [deftest is run-tests]])

(def idle {:exit 1 :out "" :err ""})
(def clones [{:mountpoint "/a"} {:mountpoint "/b"}])

(defn observe [ps ns-list last-mount]
  (with-redefs [probe (fn [_ _ command & _] (case command "ps" ps "lsns" ns-list))
                mount-users #(case % "/a" idle "/b" last-mount)]
    (inspect! [{:launch {:pid 11}
                :records [{:wrapper 12 :pin {:init-pid 13 :watcher-pid 14 :namespace "pid:[123]"}}]}]
              clones)))

(deftest inspect-every-identity
  (is (nil? (observe " 1 1 1\n" "321\n" idle)))
  (doseq [line ["11 1 1" "55 12 55" "55 55 12" "13 1 1" "14 1 1" "unknown"]]
    (is (thrown? Exception (observe line "321" idle))))
  (doseq [namespaces ["321\n123" "invalid"]]
    (is (thrown? Exception (observe "1 1 1" namespaces idle))))
  (doseq [busy [(assoc idle :exit 0) (assoc idle :out " 245")
                (assoc idle :err "permission denied") (assoc idle :exit 2)]]
    (is (thrown? Exception (observe "1 1 1" "321" busy)))))

(deftest retained-state
  (let [source {:ygg-run-id "run" :ygg-snapshot "pool@run" :clones clones}
        state {:status :ready :version 1 :source-path "/repo" :run-id "run" :snapshot "pool@run"
               :source-guid "1" :snapshot-guid "2" :clones clones}]
    (doseq [change [{:run-id "other"} {:snapshot "other"} {:clones (reverse clones)}
                    {:status :idle} {:source-path "/foreign"}]]
      (with-redefs [probe (constantly (pr-str (merge state change)))]
        (is (thrown? Exception (mounted "/repo" source)))))
    (with-redefs [probe (constantly (pr-str state))]
      (is (= state (mounted "/repo" source))))))

(deftest interrupted-subprocess
  (fs/with-temp-dir [tmp {}]
    (let [run (str (fs/canonicalize tmp))
          prefix "worker-1-phase-0-custody"
          owner {:clone-index 1 :phase 0}
          common {:version 1 :inventory-sha256 "inventory" :runtime :jvm}
          launch (merge common owner {:format :shard/worker-observation :scope :worker-wrapper
                                      :event :launch :pid 11 :run-directory (fs/file-name run)
                                      :clone (first clones)})
          pin {:format :shard/namespace-custody :version 1 :event :pin :id "abcd"
               :namespace "pid:[123]" :owner-pid 11 :init-pid 13 :init-start-ticks "1" :watcher-pid 14}
          start (assoc common :format :shard/job-start :worker-id "worker" :id "selected")
          binding (merge owner {:format :shard/namespace-execution-binding :version 1
                                :wrapper-pid 12 :run-directory run :boot-id "boot" :pin pin
                                :execution (assoc common :kind :subprocess :worker-id "worker"
                                                  :run-directory run :dispatch start)})
          put! #(spit (fs/file run %1) (pr-str %2))
          retired (str prefix "/abcd-retired.edn")
          check #(inventory run run "boot" {:inventory-sha256 "inventory" :clones [(first clones)]}
                            "selected")]
      (doseq [d [prefix (str prefix "-bindings") (str prefix "-dispatches") "claims/selected"]]
        (fs/create-dirs (fs/file run d)))
      (put! "worker-1-phase-0-launch.edn" launch)
      (put! "jobs.edn" {:inventory-sha256 "inventory" :jobs [start]})
      (put! "claims/selected/start.edn" start)
      (put! "claims/selected/session.edn" {:format :shard/job-session :version 1 :pid 12})
      (put! (str prefix "-bindings/abcd-binding.edn") binding)
      (put! (str prefix "/abcd-pin.edn") pin)
      (is (thrown? Exception (check)))
      (put! retired (assoc pin :event :retired :owner-pid 55))
      (is (thrown? Exception (check)))
      (put! retired (assoc pin :event :retired))
      (let [original (check)]
        (is (= 1 (count original)))
        (fs/delete (fs/file run "claims/selected/start.edn"))
        (is (thrown? Exception (check)))
        ;; Even a consistent rewrite of the dispatch and its binding
        ;; must be distinguishable across the two observations.
        (let [changed (assoc start :worker-id "replacement")]
          (put! "claims/selected/start.edn" changed)
          (put! (str prefix "-bindings/abcd-binding.edn")
                (update binding :execution assoc :dispatch changed :worker-id "replacement"))
          (is (not= original (check))))
        (put! "claims/selected/start.edn" start)
        (put! (str prefix "-bindings/abcd-binding.edn") binding)
        (is (= original (check))))
      (put! (str prefix "-bindings/abcd-binding.edn") (assoc binding :boot-id "wrong"))
      (is (thrown? Exception (check)))
      (put! (str prefix "-bindings/abcd-binding.edn") binding)
      (fs/create-dirs (fs/file run "claims/other"))
      (is (thrown? Exception (check))))))

(let [{:keys [fail error]} (run-tests)]
  (when (pos? (+ fail error)) (System/exit 1)))
