(ns gesso.assurance.example.claim-completion-observation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.operational-in-process-writer :as writer]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http]
            [xtdb.api :as xt]
            [xtdb.node :as xtn])
  (:import [java.time Instant]))

(deftest completion-reader-requires-provider-verified-progression
  (let [target "request-list-l1"
        t (Instant/parse "2026-01-01T00:00:00Z")
        earlier (xtdb/basis "xtdb" 1 t)
        later (xtdb/basis "xtdb" 2 (.plusSeconds t 1))
        foreign (xtdb/basis "other" 2 (.plusSeconds t 1))
        regressing (xtdb/basis "xtdb" 3 (.minusSeconds t 1))
        minimum (progression/requirement earlier)
        encode (fn [id minimum basis advances]
                 (http/encode-response-witness
                  {:version 1 :fragment-id id :minimum minimum :basis basis :advances advances}))
        advance (fn [basis] [(progression/advance earlier basis)])
        initial (encode target nil earlier [])
        valid (encode target minimum later (advance later))
        observe #'completion/reader-progression-basis]
    (is (= earlier (observe target nil [initial])))
    (is (= earlier (observe target minimum [(encode target minimum earlier [])])))
    (is (= later (observe target minimum [valid])))
    (doseq [[label wires] [[:missing []]
                           [:duplicate [valid valid]]
                           [:malformed ["malformed"]]
                           [:foreign-target [(encode "other-target" minimum later (advance later))]]
                           [:missing-minimum [(encode target nil later [])]]
                           [:foreign-provider [(encode target minimum :opaque (advance :opaque))]]
                           [:foreign-database [(encode target minimum foreign (advance foreign))]]
                           [:regressing-time [(encode target minimum regressing (advance regressing))]]]]
      (is (nil? (observe target minimum wires)) label))
    (is (nil? (observe target (progression/requirement later)
                       [(encode target (progression/requirement later) earlier
                                [(progression/advance later earlier)])])))))

(deftest completion-refuses-changes-during-observations
  (doseq [phase [:initial-owner :durable-reobservation :final-owner :unchanged]]
    (let [assessment {:candidate-report :candidate
                      :requirements {:required-evidence #{:duty}}
                      :candidate-blockers {:profile :operational-release-qualification-required}}
          current (atom assessment)
          scope :fixture/private-installation
          owner {:system :system}
          observations (atom 0)
          effects (atom 0)
          change! #(swap! current assoc :missing #{:duty})
          entry {:assessment assessment :current! (fn [] @current)
                 :qualify! (fn [a] {:scope scope :assessment a :qualified-duties #{:duty}})}]
      (with-redefs-fn
        {#'admission/require-installed! (fn [_ _] entry)
         #'boot/read-active-private-installation!
         (fn [_]
           (let [n (swap! observations inc)]
             (when (or (and (= phase :initial-owner) (= n 1))
                       (and (= phase :final-owner) (= n 2)))
               (change!))
             {:candidate :candidate :activation :generation}))
         #'completion/exercise!
         (fn [_ _]
           (swap! effects inc)
           (fn []
             (when (= phase :durable-reobservation) (change!))
             :observed))}
        (fn []
          (let [result (try (#'admission/complete! scope owner {})
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
            (if (= phase :unchanged)
              (is (= :selected-completion-matched (:status result)))
              (is (= :candidate-changed-at-completion (:reason result)) phase))
            (is (= (if (= phase :initial-owner) 0 1) @effects) phase)))))))

(deftest operational-completion-reserves-before-effectful-exercise
  (let [scope :release-scope/operational
        record (atom nil)
        entry {:assessment {:binding :candidate} :completion-record record}
        owner {:system :system}
        entered (promise)
        release (promise)
        calls (atom 0)
        fail? (atom true)
        observed {:owner {:activation :generation}}
        complete! #(admission/complete-admitted! owner {})
        reason (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
    (with-redefs-fn
      {#'admission/require-installed! (fn [s o] (is (= scope s)) (is (identical? owner o)) entry)
       #'admission/observe-completion-owner! (constantly observed)
       #'host/with-private-exercise! (fn [system f] (is (= :system system)) (f))
       #'completion/exercise!
       (fn [_ _ retain? before-submission!]
         (is retain?)
         (swap! calls inc)
         (if @fail?
           (throw (ex-info "Fixture refusal before effects" {:reason :fixture-refusal}))
           (do (before-submission!)
               (deliver entered true)
               (when-not (= true (deref release 10000 :timeout))
                 (throw (ex-info "Fixture release timed out" {})))
               (constantly :witness))))}
      (fn []
        (is (= :fixture-refusal (reason complete!)))
        (is (nil? @record))
        (reset! fail? false)
        (let [first-attempt (future (complete!))]
          (try
            (is (= true (deref entered 10000 :timeout)))
            (is (= :completion-in-progress (reason complete!)))
            (is (= :completion-in-progress
                   (reason #(admission/request-operational-completion-review! owner))))
            (is (= 2 @calls))
            (finally (deliver release true)))
          (is (= :selected-completion-matched (:status (deref first-attempt 10000 :timeout))))
          (is (= :witness (:result @record)))
          (is (= :completion-already-recorded (reason complete!)))
          (is (= 2 @calls)))))))

(deftest operational-completion-refuses-retry-after-possible-submission
  (doseq [phase [:submission :reobservation :final-owner]]
    (let [record (atom nil)
          entry {:assessment {:binding :candidate} :completion-record record}
          owner {:system :system}
          calls (atom 0)
          observations (atom 0)
          error (ex-info "Fixture failure after submission" {:reason :fixture-failure})
          complete! #(admission/complete-admitted! owner {})
          reason (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))]
      (with-redefs-fn
        {#'admission/require-installed! (constantly entry)
         #'host/with-private-exercise! (fn [_ f] (f))
         #'admission/observe-completion-owner!
         (fn [& _]
           (when (and (= :final-owner phase) (= 2 (swap! observations inc)))
             (throw error))
           {:owner {:activation :generation}})
         #'completion/exercise!
         (fn [_ _ _ before-submission!]
           (swap! calls inc)
           (before-submission!)
           (when (= :submission phase) (throw error))
           (fn [] (if (= :reobservation phase) (throw error) :witness)))}
        (fn []
          (is (= :fixture-failure (reason complete!)) phase)
          (is (= :completion-outcome-unresolved (reason complete!)) phase)
          (is (= :completion-outcome-unresolved
                 (reason #(admission/request-operational-completion-review! owner))) phase)
          (is (= 1 @calls) phase))))))

(deftest completion-review-requires-the-retained-current-witness
  (doseq [phase [:missing :before :witness :after :matched]]
    (let [observation {:owner {:activation :generation} :matched-writer-premises #{:writer}}
          result {:positive :selected :witness :retained}
          reads (atom 0)
          reobservations (atom 0)
          entry {:assessment {:binding :candidate :requirements {:required-evidence #{:duty}}}
                 :completion-record
                 (atom (when-not (= :missing phase)
                         {:observation observation :result result
                          :reobserve! (fn [] (swap! reobservations inc)
                                        (if (= :witness phase) (assoc result :witness :changed) result))}))}]
      (with-redefs-fn
        {#'admission/require-installed! (fn [_ _] entry)
         #'admission/observe-completion-owner!
         (fn [& _]
           (let [n (swap! reads inc)]
             (if (or (and (= :before phase) (= n 1))
                     (and (= :after phase) (= n 2)))
               (assoc-in observation [:owner :activation] :foreign)
               observation)))
         #'completion/exercise! (fn [& _] (throw (AssertionError. "Review repeated the command")))}
        (fn []
          (let [review (try (admission/request-operational-completion-review! :owner)
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
            (is (= (case phase
                     :missing :completion-not-recorded
                     (:before :after) :completion-generation-changed
                     :witness :completion-witness-changed
                     :matched :independent-review-required)
                   (or (:reason review) (:status review))) phase)
            (is (= (if (#{:missing :before} phase) 0 1) @reobservations) phase)
            (when (= :matched phase)
              (is (= :none (:release-authority review)))
              (is (= result (get-in review [:subject :completion]))))))))))

(deftest final-completion-requires-current-original-candidate-and-closed-writer-floor
  (let [floor (requirements/describe!)
        required (:required-evidence floor)
        writers (into #{} (filter #(= :writer-premise (first %))) required)
        duties (reduce disj required writers)
        scope :release-scope/operational
        assessment {:requirements floor :binding :original
                    :collection-evidence {:status :managed-recollected :managed-source :fixture
                                          :boundary {:workspace :not-observed}}
                    :candidate-blockers {:profile :operational-release-qualification-required
                                         :workspace :not-observed}}
        qualification {:scope scope :assessment assessment :qualified-duties duties
                       :workspace-custody :independently-qualified :prepared-writer-premises writers}
        review {:status :independent-closed-review-matched :continuous-isolation :independently-qualified
                :qualified-writer-premises writers
                :subject {:active-prefix {:binding :original :writer-code :code
                                          :required-evidence required
                                          :required-writer-premises (:writer-premises floor)}}
                :closed-deployment-approval :signed-fixture}]
    (doseq [[phase reason] [[:missing-writer :operational-completion-floor-mismatch]
                            [:foreign-binding :operational-completion-floor-mismatch]
                            [:foreign-code :operational-completion-floor-mismatch]
                            [:reduced-floor :operational-completion-floor-mismatch]
                            [:missing-candidate-duty :qualification-incomplete]
                            [:candidate-changed :candidate-changed-at-final-completion]
                            [:changed-review :closed-completion-review-changed]
                            [:matched nil]]]
      (let [reads (atom 0)
            current (atom assessment)
            entry {:assessment (if (= phase :reduced-floor)
                                 (update-in assessment [:requirements :required-evidence] disj (first duties))
                                 assessment)
                   :current! (fn [] @current)
                   :qualify! (fn [_]
                               (if (= phase :missing-candidate-duty)
                                 (update qualification :qualified-duties disj (first duties))
                                 qualification))
                   :writer-code :code}]
        (with-redefs-fn
          {#'admission/require-installed! (fn [_ _] entry)
           #'requirements/describe! (constantly floor)
           #'writer/require-current! (fn [code] (is (= :code code)))
           #'admission/approve-operational-closed-review!
           (fn [_]
             (let [n (swap! reads inc)]
               (case phase
                 :missing-writer (update review :qualified-writer-premises disj (first writers))
                 :foreign-binding (assoc-in review [:subject :active-prefix :binding] :foreign)
                 :foreign-code (assoc-in review [:subject :active-prefix :writer-code] :foreign)
                 :candidate-changed (do (swap! current assoc :binding :changed) review)
                 :changed-review (if (= n 2) (assoc review :closed-deployment-approval :changed) review)
                 review)))}
          (fn []
            (let [result (try (admission/finalize-operational-completion! :owner)
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))]
              (if reason
                (do (is (= reason (:reason result)) phase)
                    (is (not= :issued (:certificate result)) phase))
                (do (is (= :operational-completion-qualified (:status result)))
                    (is (= required (:qualified-duties result)))
                    (is (= duties (:candidate-duties result)))
                    (is (= :none (:release-authority result) (:runtime-effect-permission result)))
                    (is (= 2 @reads)))))))))))

(deftest completion-observes-one-snapshot-per-sample
  (let [calls (atom [])
        snapshots (atom 0)
        tables [:requests :request_assignments]
        observe #'completion/rows
        node :fixture-node]
    (with-redefs [frontier/query-options! (fn [n] (is (= node n)) {:await-token "await"})
                  xtdb/q-from (fn [n query opts]
                                (is (= node n))
                                (swap! calls conj [query opts])
                                (if (= "SHOW SNAPSHOT_TOKEN" query)
                                  [{:snapshot-token (str "snapshot-" (swap! snapshots inc))}]
                                  [{:xt/id query :xt/system-from (:snapshot-token opts)}]))]
      (let [first-cut (observe node tables)
            second-cut (observe node tables)
            [[_ first-await] [_ first-opts] [_ same-first-opts]
             [_ second-await] [_ second-opts] [_ same-second-opts]] @calls]
        (is (= 2 @snapshots))
        (is (= {:await-token "await"} first-await second-await))
        (is (= first-opts same-first-opts))
        (is (= second-opts same-second-opts))
        (is (= "snapshot-1" (:snapshot-token first-opts)))
        (is (= "snapshot-2" (:snapshot-token second-opts)))
        (is (every? #(instance? Instant (:current-time %)) [first-opts second-opts]))
        (is (not= first-cut second-cut))
        (is (= [{:xt/id "SELECT *, _system_from FROM requests"}]
               (#'completion/documents first-cut :requests)))))))

(deftest completion-refuses-unavailable-snapshot-before-table-reads
  (doseq [snapshot [[] [{:snapshot-token nil}] [{:snapshot-token ""}]
                    [{:snapshot-token "a"} {:snapshot-token "b"}]]]
    (let [calls (atom [])]
      (with-redefs [frontier/query-options! (constantly {:await-token "await"})
                    xtdb/q-from (fn [_ query _] (swap! calls conj query) snapshot)]
        (is (= :completion-snapshot-unavailable
               (try (#'completion/rows :node [:requests]) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
        (is (= ["SHOW SNAPSHOT_TOKEN"] @calls))))))

(deftest physical-completion-sample-excludes-intervening-transaction
  (with-open [node (xtn/start-node {})]
    (let [tables [:requests :request_assignments :gesso_commands]
          from (Instant/parse "2020-01-01T00:00:00Z")
          document (fn [table revision] {:xt/id (name table) :revision revision})
          write! (fn [revision]
                   ;; Backdate every version to the same valid-time interval.
                   ;; A pinned clock alone cannot hide the intervening write.
                   (xt/execute-tx node
                                  (mapv (fn [table]
                                          [:put-docs {:into table :valid-from from}
                                           (document table revision)])
                                        tables)))
          q! xtdb/q-from
          observe #'completion/rows
          documents #'completion/documents
          revisions (fn [sample]
                      (mapv (fn [table] (mapv :revision (documents sample table))) tables))
          run-cut! (fn [next-revision pinned?]
                     (let [reads (atom [])]
                       (let [sample
                             (with-redefs [xtdb/q-from
                                           (fn [n query opts]
                                             (let [table? (not= "SHOW SNAPSHOT_TOKEN" query)
                                                   result (q! n query (if (and table? (not pinned?))
                                                                        (dissoc opts :snapshot-token) opts))]
                                               (when table?
                                                 (when (= 1 (count (swap! reads conj query)))
                                                   ;; Commit atomically after the first real table read,
                                                   ;; before the remaining table reads can execute.
                                                   (write! next-revision)
                                                   (is (= [{:revision next-revision}]
                                                          (xt/q node "SELECT revision FROM request_assignments")))))
                                               result))]
                               (observe node tables))]
                         (is (= (mapv #(str "SELECT *, _system_from FROM " (name %)) tables) @reads))
                         sample)))]
      (write! 0)
      (let [pinned (run-cut! 1 true)
            fresh (observe node tables)]
        (is (= [[0] [0] [0]] (revisions pinned)))
        (is (= [[1] [1] [1]] (revisions fresh)))
        (is (= (mapv #(vector (document % 0)) tables)
               (mapv #(documents pinned %) tables)))
        (is (= (mapv #(vector (document % 1)) tables)
               (mapv #(documents fresh %) tables)))
        (is (every? (fn [table]
                      (let [before (:xt/system-from (first (get pinned table)))
                            after (:xt/system-from (first (get fresh table)))]
                        (and (some? before) (some? after) (not= before after)))) tables)))
      ;; Negative control: the same physical schedule and valid-time clock,
      ;; with only the snapshot-token removed, actually yields a mixed cut.
      (is (= [[1] [2] [2]] (revisions (run-cut! 2 false))))
      (is (= [[2] [2] [2]] (revisions (observe node tables)))))))
