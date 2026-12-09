(ns gesso.assurance.reference-installed-claim-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-provider :as provider]
            [gesso.assurance.reference-mapped-writes :as writes]
            [gesso.assurance.reference-mapped-evidence :as evidence]
            [gesso.assurance.reference-mapped-publication :as reference-publication]
            [gesso.assurance.reference-mapped-residual :as residual]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-transaction :as current]
            [gesso.assurance.xtdb-envelope :as envelope]
            [gesso.choreo.identity :as identity]
            [gesso.live.consistency.xtdb :as live-xtdb]
            [gesso.live.optimistic.resolved-operation :as adapter]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.schema :as schema]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.model.command :as command]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.inductive-plan :as induction]
            [gesso.model.certified-plan :as plan]
            [gesso.model.mapped-frame :as frame]
            [xtdb.api :as xt]
            [xtdb.db-catalog :as db]
            [xtdb.node :as xtn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.time Duration)))

(defn- submit-refusal! [node admission opts prepare execute source-id tables winner-binding winner-outcome winner-row assignment]
  (let [helper "helper-2" alternative (claim/alternative-id helper :refuse)
        source (claim/source helper :refuse)
        binding {:command-id (identity/command-id "claim-2") :principal (identity/principal helper)
                 :operation :request/claim :arguments {:request-id "r1"}}
        cmd (assoc binding :execution-id (identity/execution-id "e2"))
        outcome {:outcome :request/not-claimable :reason :already-claimed}
        guards #{[:requests "r1" :status :claimed] [:requests "r1" :revision 1] [:requests "r1" :updated-at "t1"]}
        guard-targets #{[:requests "r1"]}
        version {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at}
        captured (atom []) prepared (atom nil)
        before-outbox (set (xt/q node "SELECT * FROM gesso_live_outbox"))
        winner-record (resolution/command-record winner-binding winner-outcome "t1")
        refusal-opts (assoc opts
                            :construction-contract {:required-guard-tables #{:requests} :allowed-guard-tables #{:requests}
                                                    :required-write-tables #{:gesso_commands} :allowed-write-tables #{:gesso_commands}}
                            :target-contract! (fn [& _] {:required-guard-targets guard-targets :allowed-guard-targets guard-targets
                                                        :required-write-targets #{} :allowed-write-targets #{}})
                            :predicate-contract! (fn [& _] {:required-guard-checks guards :allowed-guard-checks guards
                                                           :required-update-checks #{} :allowed-update-checks #{}})
                            :command-operation-contract! (fn [& _] {:required-command-operations #{} :allowed-command-operations #{}})
                            :post-state-contract! (fn [& _] {:required-post-state-values #{} :allowed-post-state-values #{}})
                            :outcome-contract! (fn [& _] {:expected-outcome outcome})
                            :construct! (fn [{:keys [ctx] :as invocation}]
                                          (let [snapshot (claim/snapshot-at-frontier! ctx)]
                                            (reset! prepared snapshot)
                                            (admission :prepare! alternative (select-keys invocation [:command-id :principal :operation :arguments]) snapshot {}))
                                          {:spec nil :model-plan {:guards [(command/guard :requests winner-row
                                                                                         (assoc version :compare-keys [:revision :updated-at :status]))]}
                                           :outcome outcome :now "t2"}))
        executor (publication/build-executor refusal-opts)
        prepare (with-meta prepare (assoc (meta prepare) ::publication/binding (constantly binding)
                                          ::publication/prepare-model (fn [& _] (throw (ex-info "Refusal must not publish" {})))))
        result (with-redefs [adapter/project-resolution! (fn [invocation result _]
                                                           (assoc result :authoritative
                                                                  {:basis (live-xtdb/latest-completed-basis
                                                                           (live-xtdb/connectable-from (:ctx invocation)))}))
                             live-xtdb/execute-tx-from! (fn [ctx ops & [options]]
                                                         (let [receipt (execute ctx ops options)]
                                                           (swap! captured conj {:ops ops :receipt receipt}) receipt))]
                 (executor (assoc cmd :command cmd :ctx {:xtdb/connectable node publication/preparation-key prepare})))
        {:keys [ops receipt]} (first @captured)
        basis (live-xtdb/tx-result-basis (:tx-result receipt))
        expected {:tx-id (live-xtdb/basis-tx-id basis) :system-time (live-xtdb/basis-system-time basis) :ops ops}
        docs (:document-rows @prepared) journal (vec (vals (:records @prepared)))
        admitted (induction/describe-mapped-admission admission)
        cases {["helper-1" :request/claim {:request-id "r1"} winner-outcome] :accepted
               [helper :request/claim {:request-id "r1"} outcome] :rejected}
        spec {:alternative alternative :inputs {} :effects {} :binding binding :outcome outcome :now "t2" :outcome-cases cases}
        context (assoc (select-keys admitted [:catalog-fingerprint :induction-fingerprint])
                       :selectors (get-in admitted [:input-derivations alternative]))
        prefix-count (count (frame/formatted-prestate-assertions! (plan/check-target-mapping! source claim/target-map) docs journal))
        compose! (fn [n tx scope]
                   (evidence/compare-local-processed-retained-mapped-executor!
                    n scope source claim/target-map docs journal tx prefix-count spec context source-id
                    (:publication-derivations admitted) (:residual-assertion-derivations admitted)))
        refusal-record (resolution/command-record binding outcome "t2")]
    (.awaitSourceBlocking (db/primary-db node) (:tx-id expected) (Duration/ofSeconds 30))
    (is (= :incorporated (:status result)))
    (is (= outcome (:outcome result)))
    (is (= 1 (count @captured)))
    (is (= [winner-record] journal))
    (is (= :accepted (get-in @prepared [:state :journal/one])))
    (is (nil? (get-in @prepared [:state :journal/two])))
    (is (= :checked-commit-basis-projection (get-in result [:transaction :mapped-readback :physical-correspondence])))
    (is (= [[:put-docs :gesso_commands refusal-record]]
           (filterv #(and (= :put-docs (first %)) (not= :gesso_transition_evidence (second %))) ops)))
    (is (= [winner-row] (xt/q node "SELECT * FROM requests")))
    (is (= [assignment] (xt/q node "SELECT * FROM request_assignments")))
    (is (= #{winner-record refusal-record} (set (xt/q node "SELECT * FROM gesso_commands"))))
    (is (= before-outbox (set (xt/q node "SELECT * FROM gesso_live_outbox"))))
    (is (= #{"claim-1" "claim-2"} (set (map :xt/id (xt/q node "SELECT * FROM gesso_transition_evidence")))))
    (let [report (compose! node expected tables)]
      (is (= :matched (:status report)) (pr-str report))
      (is (= :matched-retained-predecessor (:prepared-prestate report)))
      (is (= :matched-source-relative-record (:transition-evidence report)))
      (is (= :matched-source-relative-publication (:publication-fragment report)))
      (is (= :matched-source-relative-residual (:residual-fragment report)))
      (is (= :matched-source-derived-puts (:mapped-write-suffix report)))
      (is (= :not-asserted (:selected-transaction-commitment report))))
    (is (= :unsupported (:status (compose! node expected (disj tables :gesso_live_outbox)))))
    {:expected expected :compose! compose!}))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- drain-admitted-write! [node owner claimed submit!]
  ;; Pause after the original framed admission, immediately before the real
  ;; synchronous provider call. Do not replace the policy or its handoff.
  (let [{:keys [status fence-and-await! release!]} owner
        token (live-xtdb/current-submission-policy-token node)
        handle (live-xtdb/adapter-connectable! node)
        entered (promise) proceed (promise)
        provider @#'live-xtdb/*execute-tx*
        before (coverage/observe-local-processed-retained-clocked-inputs! node)
        journal (xt/q node "SELECT * FROM gesso_commands")
        calls (atom 0)
        writer (future
                 (with-bindings {#'live-xtdb/*execute-tx*
                                 (fn [actual-node ops options]
                                   (is (identical? node actual-node))
                                   (swap! calls inc)
                                   (deliver entered ops)
                                   (when-not (true? (deref proceed 60000 false))
                                     (throw (ex-info "Held admitted write timed out" {})))
                                   (provider actual-node ops options))}
                   (submit!)))]
    (try
      (let [ops (deref entered 20000 ::timeout)]
        (when (= ::timeout ops)
          (throw (ex-info "Admitted provider boundary not reached" {})))
        (is (= 2 @claimed))
        (is (= 1 @calls))
        (is (envelope/bound-transition-envelope? ops))
        (is (= {:phase :open :in-flight 1} (status)))
        (is (identical? token (live-xtdb/current-submission-policy-token node)))
        (is (= :owned-submission-drain-timeout (reason #(fence-and-await! 0))))
        (is (= {:phase :fenced :in-flight 1} (status)
               (live-xtdb/owned-submission-policy-state node token)))
        (is (= :owned-submission-not-drained (reason release!)))
        (doseq [ingress [live-xtdb/execute-tx! live-xtdb/submit-tx!]
                target [node handle]]
          (is (= :owned-submission-fenced (reason #(ingress target ops)))))
        (is (= 2 @claimed))
        (is (= journal (xt/q node "SELECT * FROM gesso_commands")))
        (is (= :observed (:status before)))
        (is (= before (coverage/observe-local-processed-retained-clocked-inputs! node)))
        (deliver proceed true)
        (is (= {:phase :fenced :in-flight 0} (fence-and-await! 20000)))
        (let [result (deref writer 30000 ::timeout)]
          (when (= ::timeout result)
            (throw (ex-info "Admitted write did not settle" {})))
          (is (= ops (get-in result [:expected :ops])))
          (is (= 1 @calls))
          (is (= 2 @claimed))
          (doseq [ingress [live-xtdb/execute-tx! live-xtdb/submit-tx!]
                  target [node handle]]
            (is (= :owned-submission-fenced (reason #(ingress target ops)))))
          result))
      (finally
        (deliver proceed false)
        (deref writer 30000 ::timeout)))))

(defn- retired-writer-refused! [{:keys [node handle owner]} ops]
  (is (= {:phase :released :in-flight 0} ((:status owner))))
  (is (nil? (live-xtdb/current-submission-policy-token node)))
  (doseq [ingress [live-xtdb/execute-tx! live-xtdb/submit-tx!]]
    (is (= :owned-submission-retired (reason #(ingress node ops))))
    (is (= :invalid-adapter-connectable (reason #(ingress handle ops)))))
  (is (= :owned-submission-retired
         (reason #(live-xtdb/register-submission-policy! node (constantly true))))))

(deftest issued-claim-executor-retained-transaction
  (let [root (Files/createTempDirectory "gesso-issued-claim-replay-" (make-array FileAttribute 0))
        config {:log [:local {:path (str root "/log")}] :storage [:local {:path (str root "/storage")}]}
        source-id "retained-claim"
        helper "helper-1" alternative (claim/alternative-id helper :accept)
        before {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0" :request/location-id "l1"}
        member {:xt/id helper :active true :revision 0 :created-at "t0" :updated-at "t0"}
        after (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment {:xt/id "primary-r1" :request-id "r1" :helper helper :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        docs {:requests [before] :request_assignments [] :memberships [member (assoc member :xt/id "helper-2")]}
        version {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at}
        binding {:command-id (identity/command-id "claim-1") :principal (identity/principal helper)
                 :operation :request/claim :arguments {:request-id "r1"}}
        cmd (assoc binding :execution-id (identity/execution-id "e1"))
        outcome {:outcome :request/claimed :helper helper}
        tables #{:requests :request_assignments :memberships :gesso_commands :gesso_transition_evidence :gesso_live_outbox}
        write-tables #{:requests :request_assignments :gesso_commands}
        targets #{[:requests "r1"] [:request_assignments "primary-r1"]}
        guard-targets #{[:memberships helper]}
        guards #{[:memberships helper :active true] [:memberships helper :revision 0] [:memberships helper :updated-at "t0"]}
        updates #{[:requests "r1" :status :open] [:requests "r1" :revision 0] [:requests "r1" :updated-at "t0"]}
        operations #{[:requests "r1" :claim] [:request_assignments "primary-r1" :create]}
        values (into #{} (mapcat (fn [[table row]] (map (fn [[k v]] [table (:xt/id row) k v]) row)))
                     [[:requests after] [:request_assignments assignment]])
        capture (atom nil) prepared (atom nil) claimed (atom 0) composition (atom nil) refusal (atom nil)
        retired (atom nil)]
    (try
      (let [selected
            (let [node (xtn/start-node config)]
              (try
                (let [ddl (into (filterv #(contains? #{"gesso_commands" "gesso_transition_evidence" "gesso_live_outbox"}
                                                       (second (re-find #"^CREATE TABLE ([^ ]+) " (first %))))
                                          (schema/infrastructure-declaration-ops))
                                [["CREATE TABLE \"public\".\"requests\" (\"_id\", \"status\", \"revision\", \"created_at\", \"updated_at\", \"request$location_id\")"]
                                 ["CREATE TABLE \"public\".\"request_assignments\" (\"_id\", \"request_id\", \"helper\", \"revision\", \"created_at\", \"updated_at\", \"request$location_id\")"]
                                 ["CREATE TABLE \"public\".\"memberships\" (\"_id\", \"active\", \"revision\", \"created_at\", \"updated_at\")"]])
                      _ (xt/execute-tx node ddl)]
                  (is (= [{:committed true}] (xt/q node "SELECT committed FROM xt.txs"))))
                (xt/execute-tx node [[:put-docs :requests before] (into [:put-docs :memberships] (:memberships docs))])
              (let [admission (induction/build-inductive-mapped-admission! (claim/physical-mapped-admission-source (claim/bound-inductive-source!)))
                    opts {:operation :request/claim :submission-mode! (constantly :submit) :mapped-admission admission
                          :single-command-per-principal? true :may-disclose? (constantly true)
                          :construction-contract {:required-guard-tables #{:memberships} :allowed-guard-tables #{:memberships}
                                                  :required-write-tables write-tables :allowed-write-tables write-tables}
                          :target-contract! (fn [& _] {:required-guard-targets guard-targets :allowed-guard-targets guard-targets
                                                      :required-write-targets targets :allowed-write-targets targets})
                          :predicate-contract! (fn [& _] {:required-guard-checks guards :allowed-guard-checks guards
                                                         :required-update-checks updates :allowed-update-checks updates})
                          :command-operation-contract! (fn [& _] {:required-command-operations operations :allowed-command-operations operations})
                          :post-state-contract! (fn [& _] {:required-post-state-values values :allowed-post-state-values values})
                          :outcome-contract! (fn [& _] {:expected-outcome outcome})
                          :construct! (fn [{:keys [ctx] :as invocation}]
                                        (let [snapshot (claim/snapshot-at-frontier! ctx)]
                                          (reset! prepared snapshot)
                                          (admission :prepare! alternative (select-keys invocation [:command-id :principal :operation :arguments]) snapshot {}))
                                        {:spec {:purpose :gesso.live/refresh}
                                         :model-plan {:guards [(command/guard :memberships member (assoc version :compare-keys [:revision :updated-at :active]))]
                                                      :commands [(command/update-command :requests :claim before after (assoc version :compare-keys [:revision :updated-at :status]))
                                                                 (command/create :request_assignments assignment version)]}
                                         :outcome outcome :now "t1"})
                          :project! (fn [& _] (throw (ex-info "Unexpected browser projection" {})))}
                    executor (publication/build-executor opts)
                    subjects {:request :request/location-id :request-assignment :request/location-id}
                    prepare (with-meta (fn [_ _] (throw (ex-info "Raw publication forbidden" {})))
                              {::publication/source-id source-id ::publication/binding (constantly binding)
                               ::publication/topics #{:request :request-assignment} ::publication/require-derived-model? true
                               ::publication/derive-model-fragment #( #'publication/derive-model-fragment % subjects {:requests #{:request} :request_assignments #{:request-assignment}})
                               ::publication/prepare-model (fn [spec changes]
                                                             (outbox/prepare! (assoc spec :source-id source-id :operation :request/claim :command-id "claim-1"
                                                                                     :intent-ids (mapv #(outbox/derived-intent-id source-id :request/claim helper "claim-1" %) (range (count changes))))
                                                                              (mapv (fn [{:keys [topic] :as change}] {:topic topic :id (get change (subjects topic))}) changes)))})
                    owner (live-xtdb/register-owned-submission-policy! node (fn [submission]
                              (when-let [_ (publication/claim-framed-submission! admission node submission)]
                                (swap! claimed inc) true)))
                    execute live-xtdb/execute-tx-from!]
                (reset! retired {:node node :owner owner :handle (live-xtdb/adapter-connectable! node)})
                (try
                  (let [r (with-redefs [adapter/project-resolution! (fn [invocation result _]
                                                                      (assoc result :authoritative
                                                                             {:basis (live-xtdb/latest-completed-basis
                                                                                      (live-xtdb/connectable-from (:ctx invocation)))}))
                                        live-xtdb/execute-tx-from! (fn [ctx ops & [options]]
                                                                    (let [receipt (execute ctx ops options)]
                                                                      (reset! capture {:ops ops :receipt receipt}) receipt))]
                            (executor (assoc cmd :command cmd :ctx {:xtdb/connectable node publication/preparation-key prepare})))
                        basis (live-xtdb/tx-result-basis (:tx-result (:receipt @capture)))
                        id (live-xtdb/basis-tx-id basis)
                        expected {:tx-id id :system-time (live-xtdb/basis-system-time basis) :ops (:ops @capture)}]
                    (let [source (claim/source helper :accept)
                          admitted (induction/describe-mapped-admission admission)
                          prepared-docs (:document-rows @prepared)
                          cases {[helper :request/claim {:request-id "r1"} outcome] :accepted}
                          spec {:alternative alternative :inputs {} :effects (get claim/document-effects alternative)
                                :binding binding :outcome outcome :now "t1" :outcome-cases cases}
                          context (assoc (select-keys admitted [:catalog-fingerprint :induction-fingerprint])
                                         :selectors (get-in admitted [:input-derivations alternative]))
                          ops (:ops expected)
                          prefix (subvec ops 1 10)
                          derived (writes/derive-transition! source claim/target-map prepared-docs [] spec)
                          publication-catalog (:publication-derivations admitted)
                          residual-catalog (:residual-assertion-derivations admitted)
                          publication (reference-publication/derive-publication! source claim/target-map prepared-docs [] spec source-id publication-catalog)
                          residuals (residual/derive-assertions! source claim/target-map prepared-docs [] binding residual-catalog)
                          actual-puts (filterv #(and (= :put-docs (first %)) (write-tables (second %))) ops)
                          actual-witness (apply dissoc (peek (peek ops)) envelope/binding-keys)
                          actual-outbox (filterv #(and (= :put-docs (first %)) (= :gesso_live_outbox (second %))) ops)
                          actual-remaining-guards (filterv #(string? (first %)) (subvec ops 10))
                          compose! (fn [n tx scope]
                                     (evidence/compare-local-processed-retained-mapped-executor!
                                      n scope source claim/target-map prepared-docs [] tx 9 spec context
                                      source-id publication-catalog residual-catalog))
                          compare! (partial compose! node)
                          rebind (fn [xs] (envelope/bind-transition-envelope!
                                          (update-in xs [(dec (count xs)) 2] #(apply dissoc % envelope/binding-keys))))
                          residual-index (+ 10 (count (:guard-ops publication)))
                          put-index (+ residual-index (count residuals))]
                      (reset! composition compose!)
                      (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 30))
                      (let [report (compare! expected tables)]
                        (is (= :matched (:status report)) (pr-str report))
                        (is (= evidence/executor-retained-profile (:mapped-retained-evidence-profile report)))
                        (is (= :matched-retained-predecessor (:prepared-prestate report)))
                        (is (= :absent-at-retained-predecessor (:publication-ids report)))
                        (is (= :matched-source-relative-residual (:residual-fragment report)))
                        (is (= :matched-source-relative-publication (:publication-fragment report)))
                        (is (= :matched-source-relative-record (:transition-evidence report)))
                        (is (= :matched-source-derived-puts (:mapped-write-suffix report)))
                        (is (= :matched (:transition-envelope-binding report)))
                        (is (= :not-asserted (:selected-transaction-commitment report)))
                        (is (= :none (:authority report)))
                        (is (= :not-issued (:certificate report))))
                      (doseq [[bad reason] [[(assoc-in ops [10 1] (java.util.UUID. 0 1)) :publication-fragment-mismatch]
                                            [(assoc ops residual-index ["ASSERT TRUE"]) :residual-assertion-fragment-mismatch]
                                            [(assoc ops put-index [:put-docs :requests (assoc after :revision 99)]) :selected-retained-write-suffix-mismatch]
                                            [(assoc-in ops [(dec (count ops)) 2 :poststate-fingerprint] "bad") :transition-evidence-record-mismatch]
                                            [(assoc ops residual-index (nth ops (inc residual-index))
                                                        (inc residual-index) (nth ops residual-index)) :selected-retained-transaction-mismatch]]]
                        (let [report (compare! (assoc expected :ops (rebind bad)) tables)]
                          (is (= :mismatch (:status report)) (pr-str report))
                          (is (= reason (:reason report)) (pr-str report))
                          (is (not (contains? report :transition-evidence)))))
                      (is (= :unsupported (:status (compare! expected (disj tables :gesso_live_outbox)))))
                      (is (not= alternative (:operation binding)))
                      (is (= (:state @prepared) (:before derived)))
                      (is (= :accepted (get-in derived [:after :journal/one])))
                      (is (= :claimed (get-in derived [:after :request/status])))
                      (is (= (writes/put-row-frequencies! (:puts derived)) (writes/put-row-frequencies! actual-puts)))
                      (is (= :matched (:status (evidence/check-record! source claim/target-map prepared-docs [] prefix spec context actual-witness))))
                      (is (= alternative (:alternative actual-witness)))
                      (is (= (:put-ops publication) actual-outbox))
                      (is (every? #(= :request/claim (:gesso.live.outbox/operation %)) (:intents publication)))
                      (is (= (frequencies (into (:guard-ops publication) residuals)) (frequencies actual-remaining-guards)))
                      (doseq [bad [(assoc spec :alternative :request/claim)
                                   (assoc-in spec [:binding :operation] alternative)
                                   (assoc-in spec [:binding :principal] (identity/principal "helper-2"))
                                   (assoc-in spec [:binding :arguments :request-id] "r2")
                                   (assoc spec :outcome {:outcome :request/claimed :helper "helper-2"})
                                   (assoc spec :outcome-cases (constantly :accepted))
                                   (assoc spec :outcome-cases (update-vals cases (constantly :rejected)))]]
                        (is (thrown? clojure.lang.ExceptionInfo (writes/derive-puts! source claim/target-map prepared-docs [] bad))))
                      (is (thrown? clojure.lang.ExceptionInfo
                                   (reference-publication/derive-publication! source claim/target-map prepared-docs [] spec source-id
                                                                            {:request/claim (get publication-catalog alternative)})))
                      (is (thrown? clojure.lang.ExceptionInfo
                                   (residual/derive-assertions! source claim/target-map prepared-docs [] binding
                                                               {:request/claim (get residual-catalog alternative)}))))
                    (is (= :incorporated (:status r)))
                    (is (= 1 @claimed))
                    (is (= :checked-commit-basis-projection (get-in r [:transaction :mapped-readback :physical-correspondence])))
                    (is (= (update-vals docs set) (update-vals (:document-rows @prepared) set)))
                    (is (= {} (:records @prepared)))
                    (is (envelope/bound-transition-envelope? (:ops expected)))
                    (.awaitSourceBlocking (db/primary-db node) id (Duration/ofSeconds 30))
                    (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)
                          report (provider/compare-local-processed-retained-transaction! node tables expected)
                          ;; Three required document rows each contribute two
                          ;; assertions, one nullable document and two empty slots.
                          prestate (provider/compare-local-processed-retained-mapped-evidence-absence!
                                    node tables (claim/source helper :accept) claim/target-map
                                    (:document-rows @prepared) [] expected 9 "claim-1")]
                      (is (= :observed (:status sample)) (pr-str (dissoc sample :clocked-replay-inputs)))
                      (is (= :retained-replay-provider-not-migrated
                             (:reason (coverage/observe-local-processed-retained-replay-inputs! node))))
                      (is (= expected (:transaction (peek (:clocked-replay-inputs sample)))))
                      (is (= :matched (:status report)) (pr-str report))
                      (is (= :matched (:selected-transaction-binding report)))
                      (is (= :matched (:status prestate)) (pr-str prestate))
                      (is (= :checked-exact-prefix (:source-lowering prestate)))
                      (is (= :matched-retained-predecessor (:prepared-prestate prestate)))
                      (is (= :absent-at-retained-predecessor (:global-evidence-id prestate)))
                      (is (= :absent-at-retained-predecessor (:global-command-id prestate)))
                      (is (nil? (current/operation-tables ["ASSERT ? = (SELECT COUNT(*) FROM unrelated WHERE _id = ?)" 0 "r1"])))
                      (is (= :not-asserted (:selected-transaction-commitment report)))
                      (is (= :none (:authority report)))
                      (is (= :not-issued (:certificate report)))
                      (is (= :mismatch (:status (provider/compare-local-processed-retained-transaction! node tables (update expected :ops pop)))))
                      (is (= :unsupported (:status (provider/compare-local-processed-retained-transaction! node (disj tables :memberships) expected)))))
                    (reset! refusal (drain-admitted-write! node owner claimed
                                      #(submit-refusal! node admission opts prepare execute source-id tables binding outcome after assignment)))
                    (is (= 2 @claimed))
                    (let [sample (coverage/observe-local-processed-retained-clocked-inputs! node)]
                      (is (= [expected (:expected @refusal)] (mapv :transaction (subvec (:clocked-replay-inputs sample) 2))))
                      (is (= :matched (:status (@composition node expected tables)))))
                    expected)
                  (finally ((:fence-and-await! owner) 20000))))
                (finally
                  ;; Release only after the actual provider close succeeds.
                  (.close ^java.lang.AutoCloseable node)
                  (when @retired ((:release! (:owner @retired)))))))]
        (retired-writer-refused! @retired (get-in @refusal [:expected :ops]))
        (with-open [node (xtn/start-node config)]
          (.awaitSourceBlocking (db/primary-db node) (:tx-id (:expected @refusal)) (Duration/ofSeconds 30))
          (is (= :matched (:status (provider/compare-local-processed-retained-transaction! node tables selected))))
          (let [report (@composition node selected tables)]
            (is (= :matched (:status report)) (pr-str report))
            (is (= :matched-source-relative-record (:transition-evidence report)))
            (is (= :absent-at-retained-predecessor (:publication-ids report))))
          (let [report ((:compose! @refusal) node (:expected @refusal) tables)]
            (is (= :matched (:status report)) (pr-str report))
            (is (= :matched-source-relative-record (:transition-evidence report)))
            (is (= :matched-source-relative-publication (:publication-fragment report))))
          (let [history (coverage/observe-local-processed-retained-clocked-inputs! node)]
            (is (= :observed (:status history)))
            (is (= [selected (:expected @refusal)] (mapv :transaction (subvec (:clocked-replay-inputs history) 2))))
            (retired-writer-refused! @retired (get-in @refusal [:expected :ops]))
            (is (= history (coverage/observe-local-processed-retained-clocked-inputs! node))))))
      (finally (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))))))

(deftest distinct-alternative-and-command-identities-with-occupied-journal
  (let [alternative (claim/alternative-id "helper-2" :refuse)
        source (claim/source "helper-2" :refuse)
        bind (fn [id helper] {:command-id (identity/command-id id) :principal (identity/principal helper)
                              :operation :request/claim :arguments {:request-id "r1"}})
        accepted {:outcome :request/claimed :helper "helper-1"}
        rejected {:outcome :request/not-claimable :reason :already-claimed}
        prior (resolution/command-record (bind "claim-1" "helper-1") accepted "t1")
        binding (bind "claim-2" "helper-2")
        docs {:requests [{:xt/id "r1" :status :claimed :revision 1 :updated-at "t1"}]
              :request_assignments [{:xt/id "primary-r1" :helper "helper-1" :request-id "r1"}]
              :memberships [{:xt/id "helper-1" :active true} {:xt/id "helper-2" :active true}]}
        cases {["helper-1" :request/claim {:request-id "r1"} accepted] :accepted
               ["helper-2" :request/claim {:request-id "r1"} rejected] :rejected}
        spec {:alternative alternative :inputs {} :effects {} :binding binding
              :outcome rejected :now "t2" :outcome-cases cases}
        derive #(writes/derive-transition! source claim/target-map docs [prior] %)
        result (derive spec)]
    (is (= :accepted (get-in result [:before :journal/one])))
    (is (nil? (get-in result [:before :journal/two])))
    (is (= :accepted (get-in result [:after :journal/one])))
    (is (= :rejected (get-in result [:after :journal/two])))
    (is (= [[:put-docs :gesso_commands (resolution/command-record binding rejected "t2")]] (:puts result)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (derive (assoc spec :outcome-cases (dissoc cases ["helper-1" :request/claim {:request-id "r1"} accepted])))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (derive (assoc spec :outcome-cases (assoc cases ["helper-2" :request/claim {:request-id "r1"} rejected] :accepted)))))
    (is (= {:intents [] :guard-ops [] :put-ops []}
           (reference-publication/derive-publication! source claim/target-map docs [prior] spec "retained-claim" {alternative nil})))))
