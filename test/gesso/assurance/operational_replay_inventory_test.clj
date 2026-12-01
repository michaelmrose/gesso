(ns gesso.assurance.operational-replay-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-replay-inventory :as inventory]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as xtdb]))

(def accepted :fixture.claim.helper-1/replay-accepted)
(def rejected :fixture.claim.helper-2/replay-rejected)
(def remaining #{:fixture.claim.helper-1/replay-rejected :fixture.claim.helper-2/replay-accepted})
(def route [:example/two-helper-claim :command-route :request/claim])

(defn- sample! [{:keys [node source-fingerprint invocations projections post! settlement!]} original command helper gate]
  (let [id (identity/raw-value (:command-id command))
        rows #(xtdb/q-from node ["SELECT * FROM gesso_commands WHERE _id = ?" id])
        history #(coverage/observe-local-processed-retained-replay-inputs! node)
        before (rows) history-before (history) calls @invocations projection-count (count @projections)
        response (post! gate helper command)
        request (.request response)
        status (.statusCode response)]
    {:source-fingerprint source-fingerprint :original-command original :command command
     :principal (identity/principal (.orElse (.firstValue (.headers request) "fixture-principal") "missing"))
     :record-before (when (= 1 (count before)) (first before)) :record-after (rows)
     :history-before history-before :history-after (history)
     :invocations-before calls :invocations-after @invocations
     :projections (subvec @projections projection-count)
     :response {:route {:method (keyword (.toLowerCase (.method request) java.util.Locale/ROOT))
                        :path (.getPath (.uri request))}
                :http-status status
                :settlement (when (= 200 status) (settlement! {:status status :body (.body response)}))}}))

(deftest installed-http-replays-and-deficits
  (let [samples (atom nil)]
    (binding [fixture/*source-owned-claim-compete* :http
              fixture/*source-owned-claim-replay-observer*
              (fn [{:keys [commands submission-mode] :as ctx}]
                (let [[winner loser] commands
                      attempt (fn [original helper mode suffix gate]
                                (reset! submission-mode mode)
                                (sample! ctx original (assoc original :execution-id (identity/execution-id suffix)) helper gate))]
                  (reset! samples
                          [(attempt winner "helper-1" :submit "replay-winner-submit" "yes")
                           (attempt loser "helper-2" :reconcile "replay-loser-reconcile" "yes")
                           (attempt winner "helper-1" :reconcile "replay-winner-denied" "no")])))]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (let [[a b denied] @samples
          report (inventory/compare-replays! @samples)]
      (is (= [200 200 403] (mapv #(get-in % [:response :http-status]) @samples)))
      (is (= #{accepted rejected} (:observed-read-only report)))
      (is (= remaining (:unobserved-read-only report)))
      (is (= #{2} (:unmatched-sample-indices report)))
      (is (= #{route} (:observed-dispatch report)))
      (is (= #{[:example/two-helper-claim :fragment-route :request-list]
               [:example/two-helper-claim :stream-route :request-list]} (:unobserved-dispatch report)))
      (is (= #{accepted} (:observed-read-only (inventory/compare-replays! [a]))))
      (is (= #{rejected} (:observed-read-only (inventory/compare-replays! [b]))))
      (is (= :none (:authority report)))
      (is (= :not-issued (:certificate report)))
      (is (= :not-established (:generation-correspondence report)))
      (is (empty? (:observed-dispatch (inventory/compare-replays! []))))
      ;; Negative controls alter captured evidence, not the actual provider.
      (doseq [bad [(assoc a :source-fingerprint "foreign")
                   (assoc a :principal (identity/principal "helper-2"))
                   (assoc a :projections [])
                   (assoc-in b [:projections 0 :status] :incorporated)
                   (assoc-in a [:response :route :path] "/wrong")
                   (assoc-in a [:response :settlement :execution-id] (identity/execution-id "wrong"))
                   (assoc-in a [:command :arguments] {:request-id "r2"})
                   (assoc a :record-after [])
                   (assoc-in a [:history-after :status] :unavailable)
                   (update a :invocations-after conj (first (:invocations-before a)))
                   denied]]
        (let [r (inventory/compare-replays! [bad])]
          (is (= #{0} (:unmatched-sample-indices r)))
          (is (empty? (:observed-read-only r)))
          (is (empty? (:observed-dispatch r)))))
      (is (= #{0 1} (:unmatched-sample-indices (inventory/compare-replays! [a a])))))))
