(ns gesso.assurance.example.claim-deployment-test
  (:require [clojure.test :refer [deftest is testing]]
            [gesso.assurance.example.claim-deployment :as deployment]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.reference-mapped-decoder :as decoder]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.schema :as schema]
            [xtdb.api :as xt]
            [xtdb.node :as xtn]
            [gesso.model.command :as cmd]
            [gesso.model.resolved-operation :as resolved]
            [gesso.model.tx :as tx]
            [gesso.model.command-resolution :as resolution]
            [gesso.model.inductive-plan :as induction]))

(defn- command [helper id]
  {:principal (identity/principal helper) :command-id (identity/command-id id)
   :operation :request/claim :arguments {:request-id "r1"}})

(defn- admit! [admission alternative binding snapshot ops]
  (admission :prepare! alternative binding snapshot {})
  (let [original {:api :execute-tx :tx-options {} :tx-ops ops}]
    (admission :admit-framed-publication! original (admission :frame-submission! original) "source")))

(defn- check-refusal! [admission helper snapshot]
  (let [binding (command helper "loser")
        alternative (model/alternative-id helper :refuse)
        record (resolution/command-record binding {:outcome :request/not-claimable :reason :already-claimed} "t1")
        guards (:assertions (induction/reconstruct-mapped-residual-assertions!
                              admission alternative record (:document-rows snapshot)))
        ops (conj guards [:put-docs :gesso_commands record])
        {:keys [identity candidate]} (admit! admission alternative binding snapshot ops)]
    (is (= {:alternative alternative :command-id "loser"} identity))
    (is (= :matched (:publication-expectation candidate)))
    (is (= :matched (:residual-assertion-expectation candidate)))))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- check-order! [admission seed state helper other]
  (let [id (str "command-" helper)
        binding (command helper id)
        record (resolution/command-record binding {:outcome :request/claimed :helper helper} "t1")
        alternative (model/alternative-id helper :accept)
        before (get-in seed [0 2])
        docs {:requests [before] :memberships (subvec (second seed) 2) :request_assignments []}
        snapshot {:document-rows docs :records {} :state state}
        pub (outbox/prepare! {:intent-ids (mapv #(outbox/derived-intent-id "source" :request/claim helper id %) [0 1])
                              :source-id "source" :operation :request/claim :purpose :gesso.live/refresh :command-id id}
                             [{:topic :request :id "l1"} {:topic :request-assignment :id "l1"}])
        guards (:assertions (induction/reconstruct-mapped-residual-assertions! admission alternative record docs))
        writes [[:put-docs :requests (assoc before :status :claimed :revision 1 :updated-at "t1")]
                [:put-docs :request_assignments {:xt/id "primary-r1" :request-id "r1" :helper helper
                                                 :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}]
                [:put-docs :gesso_commands record] (:tx-op pub)]
        ops (vec (concat guards (:guard-ops pub) writes))
        check! #(admit! admission alternative binding snapshot %)]
    (let [{:keys [identity candidate]} (check! ops)]
      (is (= {:alternative alternative :command-id id} identity))
      (is (= :matched (:publication-expectation candidate)))
      (is (= :matched (:residual-assertion-expectation candidate))))
    (is (= :candidate-residual-assertion-mismatch (reason #(check! (subvec ops 1)))))
    (is (= :candidate-publication-expectation-mismatch
           (reason #(check! (assoc-in ops [(dec (count ops)) 2 :gesso.live.outbox/subject-id] "other")))))
    (check-refusal! admission other
                    {:document-rows (assoc docs :requests [(get-in writes [0 2])]
                                                :request_assignments [(get-in writes [1 2])])
                     :records {id record}
                     :state (assoc state :request/status :claimed :request/revision 1
                                   :assignment/helper helper (first (model/helpers helper)) :accepted)})))

(deftest live-mapped-claim-construction
  (let [{:keys [mapped-source admission initializer]} (deployment/mapped-inputs!)
        checked (induction/check-mapped-initialization! admission initializer)
        footprint (:transaction-footprint! mapped-source)]
    (is (= :matched (:status (decoder/compare-issued-closed! admission mapped-source (model/outcome-declarations)))))
    (is (= :none (:authority checked)))
    (is (= {:request/status :open :request/revision 0 :assignment/helper nil
            :membership/one true :membership/two true :journal/one nil :journal/two nil}
           (:state checked)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (induction/check-mapped-initialization! admission (assoc-in initializer [0 2 :revision] 1))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (induction/require-current-mapped-admission! admission
                   (assoc mapped-source :decode-outcome! (fn [r] ((:decode-outcome! mapped-source) r))))))
    (doseq [[helper other] [["helper-1" "helper-2"] ["helper-2" "helper-1"]]]
      (testing helper
        (check-order! admission initializer (:state checked) helper other)
        (let [record (resolution/command-record (command helper "loser")
                       {:outcome :request/not-claimable :reason :already-claimed} "t1")
              ops [[:put-docs :gesso_commands record]]]
          (is (= {:alternative (model/alternative-id helper :refuse) :command-id "loser"} (footprint ops)))
          (is (thrown? clojure.lang.ExceptionInfo (footprint (conj ops (first ops)))))
          (is (thrown? clojure.lang.ExceptionInfo
                       (footprint (conj ops [:put-docs :requests {:xt/id "r1"}])))))))))

(defn- check-contract! [branch invocation {:keys [model-plan outcome now]}]
  (let [b (dissoc invocation :ctx)
        c (#'deployment/contract branch)
        tables (:construction-contract c)
        declared #((get c %) (:ctx invocation) b)
        targets (resolved/admit-document-targets! tables (declared :target-contract!) b)
        predicates (resolved/require-predicate-contract! (declared :predicate-contract!) targets)
        operations (resolved/require-command-operation-contract! (declared :command-operation-contract!) targets b)
        post (resolved/require-post-state-contract! (declared :post-state-contract!) targets)
        result (resolved/require-outcome-contract! (declared :outcome-contract!) b)
        journal (cmd/create resolution/command-entity-type (resolution/command-record b outcome now)
                            resolution/record-version)
        incorporated {:plan (tx/normalize-plan (-> (tx/fragment model-plan)
                                                   (assoc :emit false)
                                                   (update :commands conj journal)))}]
    (resolved/require-document-target-coverage! tables targets incorporated)
    (resolved/require-plan-command-operation-coverage! operations incorporated)
    (resolved/require-plan-predicate-coverage! predicates incorporated)
    (resolved/require-plan-post-state-coverage! post incorporated)
    (resolved/require-plan-outcome-coverage! result outcome)
    (is (thrown? clojure.lang.ExceptionInfo
                 (resolved/require-plan-predicate-coverage! predicates (assoc-in incorporated [:plan :guards] []))))))

(deftest selected-executor-and-settlement
  (let [policy {:submission-mode! (constantly :submit) :may-disclose? (constantly false)}
        {:keys [admission initializer executor] :as inputs} (deployment/executor-inputs! policy)
        project! (publication/registered-projector executor)]
    (is (identical? admission (:mapped-admission (#'publication/executor-registration executor))))
    (is (fn? project!))
    (doseq [bad [(dissoc policy :may-disclose?) (assoc policy :project! identity)
                 (assoc policy :submission-mode! :submit)]]
      (is (= :invalid-claim-policy (reason #(deployment/executor-inputs! bad)))))
    (with-open [node (xtn/start-node {})]
      (schema/ensure-owned-schema! node (induction/mapped-table-columns! admission initializer))
      (xt/execute-tx node initializer)
      (let [ctx {:xtdb/connectable node}
            winner (assoc (command "helper-2" "win") :ctx ctx)
            loser (assoc (command "helper-1" "lose") :ctx ctx)
            won (#'deployment/construct! inputs winner :accept)
            [request assignment] (map :model/after (get-in won [:model-plan :commands]))
            record (resolution/command-record (dissoc winner :ctx) (:outcome won) (:now won))]
        (is (= :invalid-claim-binding
               (reason #(#'deployment/construct! inputs (assoc winner :arguments {:request-id "r2"}) :accept))))
        (is (= {:outcome :request/claimed :helper "helper-2"} (:outcome won)))
        (check-contract! :accept winner won)
        (is (= :claimed (:status request)))
        (is (= "helper-2" (:helper assignment)))
        ;; Install a committed prestate for the losing helper and settlement reader.
        (xt/execute-tx node [[:put-docs :requests request] [:put-docs :request_assignments assignment]
                             [:put-docs :gesso_commands record]])
        (let [lost (#'deployment/construct! inputs loser :refuse)]
          (check-contract! :refuse loser lost)
          (is (nil? (:spec lost)))
          (is (empty? (get-in lost [:model-plan :commands])))
          (is (= 1 (count (get-in lost [:model-plan :guards]))))
          (is (= {:outcome :request/not-claimable :reason :already-claimed} (:outcome lost)))
          (doseq [[i plan status expected] [[winner won :incorporated :confirmed]
                                            [winner won :replay :already-incorporated]
                                            [loser lost :incorporated :rejected]
                                            [loser lost :replay :rejected]]]
            (is (= expected (:resolution (project! i {:status status :outcome (:outcome plan)})))))
          (is (= :settlement-outcome-mismatch
                 (reason #(project! loser {:status :incorporated :outcome (:outcome won)})))))))))
