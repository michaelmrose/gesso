;; bb -cp src script/test_check_operational_successor.clj
(load-file "script/check_operational_successor.clj")
(require '[clojure.test :refer [deftest is run-tests]])

(deftest fresh-binding-on-original-subject
  (let [plan {:selection :both}
        previous {:plan plan :binding {:run-id "a" :run-fingerprint "first"
                                       :revision "rev" :environment {:jdk 25}
                                       :artifact-binding {:path "claim.js" :receipt {:digest "123"}}}}
        current (update previous :binding assoc :run-id "b" :run-fingerprint "second")
        check #(check-bindings! plan previous %)]
    (is (nil? (check current)))
    (doseq [changed [(assoc current :plan {})
                     (assoc-in current [:binding :run-id] "a")
                     (assoc-in current [:binding :run-fingerprint] "first")
                     (assoc-in current [:binding :artifact-binding :receipt :digest] "456")
                     (assoc-in current [:binding :environment :jdk] 26)
                     (assoc-in current [:binding :revision] "other")]]
      (is (thrown? Exception (check changed))))))

(deftest distinct-workspaces-after-stop
  (let [previous {:ygg-run-id "earlier" :ygg-snapshot "s1" :clones [{:guid "a"} {:guid "b"}]}
        current {:ygg-run-id "later" :ygg-snapshot "s2" :clones [{:guid "c"} {:guid "d"}]
                 :preflight {:completed-at "2026-12-01T10:00:01Z"}}
        check #(check-sources! previous % (java.time.Instant/parse "2026-12-01T10:00:00Z"))]
    (is (nil? (check current)))
    (doseq [changed [(assoc current :ygg-run-id "earlier")
                     (assoc current :ygg-snapshot "s1")
                     (assoc-in current [:clones 1 :guid] "a")
                     (assoc-in current [:preflight :completed-at] "2026-12-01T09:59:59Z")]]
      (is (thrown? Exception (check changed))))))

(deftest full-successor-required
  (let [jobs (mapv #(hash-map :id (str %) :status :passed) (range 18))
        attempt {:shard-overall :pass
                 :execution-summary {:combined-selected {:status :selected-checks-passed-only}}
                 :attempt-input {:supervisor-report {:overall :pass :jobs jobs} :receipts jobs}}
        check #(check-pass! % (set (map :id jobs)))]
    (is (nil? (check attempt)))
    (doseq [changed [(assoc-in attempt [:execution-summary :combined-selected :status] :blocked)
                     (update-in attempt [:attempt-input :receipts] pop)
                     (assoc-in attempt [:attempt-input :receipts 1 :id] "0")
                     (assoc-in attempt [:attempt-input :receipts 2 :status] :failed)
                     (assoc-in attempt [:attempt-input :supervisor-report :jobs 0 :id] "foreign")
                     (assoc-in attempt [:attempt-input :supervisor-report :overall] :incomplete)]]
      (is (thrown? Exception (check changed))))))

(let [{:keys [fail error]} (run-tests)]
  (when (pos? (+ fail error)) (System/exit 1)))
