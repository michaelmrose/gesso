(ns gesso.assurance.operational-replay-inventory-test
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-replay-inventory :as inventory]
            [gesso.assurance.operational-acceptance-jobs :as jobs]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.assurance.operational-construction :as construction]
            [gesso.assurance.operational-choreo :as choreo]
            [gesso.assurance.operational-role-source :as role-source]
            [gesso.assurance.operational-claim-writers :as claim-writers]
            [gesso.assurance.operational-publication :as publication]
            [gesso.live.outbox.history-coverage :as history]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-writer-inventory :as writer]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.outbox.host :as host]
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
        history #(coverage/observe-local-processed-retained-clocked-inputs! node)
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
                   (-> a (assoc-in [:history-before :processed-retained-clocked-inputs-profile] :obsolete)
                       (assoc-in [:history-after :processed-retained-clocked-inputs-profile] :obsolete))
                   (update a :invocations-after conj (first (:invocations-before a)))
                   denied]]
        (let [r (inventory/compare-replays! [bad])]
          (is (= #{0} (:unmatched-sample-indices r)))
          (is (empty? (:observed-read-only r)))
          (is (empty? (:observed-dispatch r)))))
      (is (= #{0 1} (:unmatched-sample-indices (inventory/compare-replays! [a a])))))))


(defn- observe-order! [mode winning-helper losing-helper]
  (let [start host/start! stop boot/stop! owner (atom nil) report (atom nil) audit (atom nil) samples (atom nil)]
    (binding [fixture/*source-owned-claim-compete* mode
              fixture/*source-owned-claim-replay-observer*
              (fn [{:keys [commands submission-mode] :as ctx}]
                (let [[winner loser] commands
                      attempt (fn [original helper mode suffix]
                                (reset! submission-mode mode)
                                (sample! ctx original
                                         (assoc original :execution-id
                                                (identity/execution-id (str helper "-" suffix)))
                                         helper "yes"))]
                  (reset! samples [(attempt winner winning-helper :submit "accepted")
                                   (attempt loser losing-helper :reconcile "rejected")])))]
      (with-redefs [host/start! (fn [assembly delegate config & startup-checks]
                                 (let [system (apply start assembly delegate config startup-checks)]
                                   (reset! owner [system assembly delegate (get-in config [:mapped-writer-policy :admission])])
                                   system))
                    boot/stop! (fn [running]
                                 (try
                                   (when (identical? (:system running) (first @owner))
                                     (reset! report (apply writer/observe-claim! @owner))
                                     (reset! audit (history/audit! (:xtdb/connectable (first @owner))
                                                                  (nth @owner 3) 32)))
                                   (finally (stop running))))]
        (fixture/check-source-owned-claim-startup-with-recorded-artifact!)))
    (let [w @report a @audit
          by-id (into {} (map (juxt :tx-id identity)) (:steps a))
          selected (mapv #(get by-id (:tx-id %)) (:transactions w))
          matched-fields [:recorded-envelope :intended-guard-prefix :intended-mapped-writes
                          :transition-evidence-write :publication-outbox :write-table-closure
                          :publication-expectation]]
      (is (= :observed-interval-checked (:status a)) (pr-str (:steps a)))
      (is (= [:verified-mapped-transition :aborted-stutter :verified-mapped-transition]
             (mapv :classification selected)))
      (is (= [true false true] (mapv :committed? selected)))
      (is (every? #(= :matched (get (first selected) %)) matched-fields))
      (is (every? #(= :matched (get (peek selected) %)) matched-fields))
      (is (= :restricted-envelope (:aborted-operations (second selected))))
      (let [publication-history (publication/history-report a)]
        (is (publication/claim-history-matched? w publication-history))
        (let [[accepted _ refused] (:transactions w)
              swapped (-> w
                          (assoc-in [:transactions 0 :alternative] (:alternative refused))
                          (assoc-in [:transactions 2 :alternative] (:alternative accepted)))]
          (is (not (publication/claim-history-matched? swapped publication-history))))
        {:writer w :replay (inventory/compare-replays! @samples)
         :publication-history publication-history}))))

(deftest complementary-installed-orders
  (let [first-order (observe-order! :http "helper-1" "helper-2")
        second-order (observe-order! :http-reversed "helper-2" "helper-1")
        [w1 w2] (mapv :writer [first-order second-order])
        [r1 r2] (mapv :replay [first-order second-order])
        committed-1 #{:fixture.claim.helper-1/accept :fixture.claim.helper-2/refuse}
        committed-2 #{:fixture.claim.helper-2/accept :fixture.claim.helper-1/refuse}
        replay-1 #{accepted rejected}]
    (doseq [[w r commits replays aborted] [[w1 r1 committed-1 replay-1 :fixture.claim.helper-2/accept]
                                          [w2 r2 committed-2 remaining :fixture.claim.helper-1/accept]]]
      (is (= :observed (:retained-cut w)))
      (is (= commits (:committed-alternatives w)))
      (is (= #{aborted} (:aborted-alternatives w)))
      (is (= [true false true] (mapv :committed (:transactions w))))
      (is (empty? (:unmatched-transactions w)))
      (is (= replays (:observed-read-only r)))
      (is (empty? (:unmatched-sample-indices r)))
      (is (= #{route} (:observed-dispatch r)))
      (is (= :none (:authority w) (:authority r)))
      (is (= :not-established (:generation-correspondence w) (:generation-correspondence r))))
    (let [id :operational-job/claim-orders
          offered {id {:helper-1 first-order :helper-2 second-order}}
          report (jobs/review! offered)]
      (is (claim-writers/orders-match? (get offered id)))
      ;; Only the managed lane needs to repeat the original authoring
      ;; regressions; ordinary test discovery already schedules them.
      (when (= id (:job-id (observation/current-context)))
        (when-not (every? #(publication/claim-history-matched? (:writer %) (:publication-history %))
                          [first-order second-order])
          (throw (ex-info "Incomplete originating Claim publication history." {})))
        (let [original (:fingerprint (source/describe!))
              binding (:binding (observation/current-context))
              role-before (role-source/observe! binding)
              construction-report {:scope :reviewed-public-operation-construction-v1
                                   :source-fingerprint original
                                   :tests (reader-job/observe-tests! construction/required-tests)}
              choreo-report {:scope :reviewed-global-choreo-admission-v1
                             :source-fingerprint original
                             :tests (reader-job/observe-tests! choreo/required-tests)}]
          (when-not (and (= original (:fingerprint (source/describe!)))
                         (construction/complete-report? construction-report original)
                         (choreo/complete-report? choreo-report original)
                         (= role-before (role-source/observe! binding))
                         (role-source/matches? binding role-before))
            (throw (ex-info "Incomplete original construction or Choreo observations." {})))
          (observation/emit! id (assoc (get offered id) :construction construction-report
                                      :choreo choreo-report :role-source role-before))))
      (is (= #{id} (:matched-jobs report)))
      (is (= #{:operational-job/claim-acquisition :operational-job/reservation-installed :operational-job/portable-rules :operational-job/claim-browser :operational-job/claim-recovery :operational-job/writer-isolation-lifecycle} (:missing-jobs report)))
      (is (= :incomplete-or-mismatched (:selected-status report)))
      (doseq [bad [(dissoc (get offered id) :helper-2)
                   {:helper-1 first-order :helper-2 first-order}
                   {:helper-1 second-order :helper-2 first-order}
                   (assoc-in (get offered id) [:helper-2 :writer :aborted-alternatives] #{})
                   {:status :passed :exit-code 0}]]
        (is (= #{id} (:mismatched-jobs (jobs/review! {id bad}))))))
    ;; Keep the two histories separate: the same tx IDs or command IDs in
    ;; independent stores are not interchangeable evidence.
    (is (= (:required-writers w1) (:required-writers w2) (set/union committed-1 committed-2)))
    (is (= (:required-read-only r1) (:required-read-only r2) (set/union replay-1 remaining)))
    (is (= committed-2 (:missing-committed-alternatives w1)))
    (is (= committed-1 (:missing-committed-alternatives w2)))
    (is (= remaining (:unobserved-read-only r1)))
    (is (= replay-1 (:unobserved-read-only r2)))
    (is (= (:source-fingerprint w1) (:source-fingerprint w2)
           (:source-fingerprint r1) (:source-fingerprint r2)))))
