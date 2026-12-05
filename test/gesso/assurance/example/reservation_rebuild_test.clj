(ns gesso.assurance.example.reservation-rebuild-test
  "One public rule edit across construction, projection and evidence scope."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.admission :as admission]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original]
            [gesso.assurance.example.reservation-transition :as transition]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.example.single-node-proving :as pilot]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.assurance.proof.operation-interface-provenance :as provenance]
            [gesso.assurance.proof.operation-set :as operation-set]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.proof.transition :as abstract-transition]
            [gesso.assurance.transition :as construction]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.ui :as ui]))

(defn- strengthen-release [catalog]
  (update catalog :operations
          (fn [ops]
            (mapv (fn [op]
                    (if (= :slot/release (:id op))
                      (-> op
                          (update-in [:construction :reads] conj :slot/active-claims)
                          (update-in [:construction :guard :readers] conj :slot/active-claims)
                          (update-in [:construction :guard :expression]
                                     (fn [guard] [:and guard [:= [:read :slot/active-claims] [:literal 1]]])))
                      op)) ops))))

(defn- nodes-by-id [graph]
  (into {} (map (juxt :id identity)) (:nodes graph)))

(defn- rebuild []
  (assoc (pilot/assemble-abstract-assurance!)
         :commands (into {} (map (fn [op] [op (reservation/derive-command! op)]))
                         (:operation-ids (reservation/describe!)))
         :prepared (reservation/prepare-backbone!
                    {:executors {:slot/reserve identity :slot/release identity}
                     :principal-fn (constantly fixture/trusted-principal)
                     :authorized? (constantly false) :query (fn [_ id] {:id id})
                     :render (fn [{:keys [id]}] [:section {:id id}])})))

(deftest source-change-rebuilds-only-valid-dependencies
  (let [original (pilot/reservation-catalog)
        changed (update original :operations
                        (fn [ops]
                          (mapv #(if (= :slot/release (:id %))
                                   (assoc-in % [:construction :subject :interface :revision] 2)
                                   %) ops)))
        old (rebuild)
        available {:slot/status :available :slot/active-claims 0 :slot/audit-tag :audit/original}
        reserved (assoc available :slot/status :reserved :slot/active-claims 1)
        empty-reserved (assoc reserved :slot/active-claims 0)
        observed {:slot-id "s1" :state empty-reserved :csrf "csrf"
                  :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
                  :permitted-operations #{:slot/release}}
        context #(ui/with-optimistic-operation-capabilities {} (get-in % [:prepared :capabilities]))
        check! (fn [r before] (transition/require-transition! (:graph r) (:closure r) :slot/release before {} available))]
    (is (not= original changed))
    (is (some? (view/operation-control (context old) :slot/release observed)))
    (is (= :matched-abstract-transition (:status (check! old empty-reserved))))
    (with-redefs [pilot/reservation-catalog (constantly changed)]
      ;; The generic source graph may change, but the independently selected
      ;; Operational application is not automatically re-selected by that edit.
      (let [expected (get-in original [:operations 1 :construction :subject])
            actual (get-in changed [:operations 1 :construction :subject])]
        (doseq [attempt [rebuild
                         reservation/describe!
                         #(reservation/derive-command! :slot/release)
                         #(reservation/require-command! :slot/release (get-in old [:commands :slot/release]))
                         #(view/operation-control (context old) :slot/release observed)
                         #(check! old reserved)]]
          (let [error (fixture/error-data attempt)]
            (is (= ::original/operation-subject-mismatch (:error/type error)))
            (is (= reservation/application-id (:application error)))
            (is (= {:slot/release {:expected expected :actual actual}}
                   (:mismatched-subjects error))))))
      (let [fresh (pilot/assemble-abstract-assurance!)
            before (get-in old [:provenance :lineage])
            after (get-in fresh [:provenance :lineage])
            old-nodes (nodes-by-id (:graph old))
            new-nodes (nodes-by-id (:graph fresh))
            reserve-id (get-in after [:operations :slot/reserve :source-node-id])
            release-id (get-in after [:operations :slot/release :source-node-id])
            evidence-id (get-in after [:operations :slot/reserve :evidence-node-id])
            ;; Only reuse structural handles whose full transitive source
            ;; subgraph matches. The fresh source checker still checks all nodes.
            same? (fn same? [id]
                    (let [a (old-nodes id) b (new-nodes id)]
                      (and a b (= (dissoc a :subject-handle) (dissoc b :subject-handle))
                           (every? (comp same? :id) (:depends-on b)))))
            retained (into #{} (filter same?) (keys new-nodes))
            reused (update (:graph fresh) :nodes
                           (fn [nodes] (mapv #(if (retained (:id %)) (old-nodes (:id %)) %) nodes)))
            closure (dependency/check-application-dependencies! changed reused)]
        (is (not= (:catalog-fingerprint before) (:catalog-fingerprint after)))
        (is (not= (get-in before [:operations :slot/release :transition-fingerprint])
                  (get-in after [:operations :slot/release :transition-fingerprint])))
        (is (= (get-in before [:operations :slot/reserve :transition-fingerprint])
               (get-in after [:operations :slot/reserve :transition-fingerprint])))
        (is (contains? retained reserve-id))
        (is (not (contains? retained release-id)))
        (is (not (contains? retained evidence-id)))
        (is (contains? retained (get-in after [:source-roots :initial-condition :id])))
        (is (every? #(contains? retained (:source-node-id %)) (vals (:invariants after))))
        (is (identical? (:subject-handle (old-nodes reserve-id))
                        (:subject-handle ((nodes-by-id reused) reserve-id))))
        (is (dependency/checked-application-dependencies? closure))
        (is (= :wrong-subject (:reason (fixture/error-data #(admission/require-admitted-subject!
                                                            (:subject-handle (old-nodes release-id))
                                                            (:subject (new-nodes release-id)))))))
        (is (= :stale-application-source
               (:reason (fixture/error-data #(dependency/require-current-application-dependencies!
                                              (:closure old) changed reused)))))
        (is (= :stale-or-substituted-composition-provenance
               (:reason (fixture/error-data #(provenance/require-current-composition-provenance!
                                              (:provenance old) (:composition fresh) changed reused closure)))))
        (is (= (:provenance fresh) (provenance/require-current-composition-provenance!
                                    (:provenance fresh) (:composition fresh) changed reused closure)))
        ;; Explicitly simulate a different independent selection for the
        ;; projection checks ONLY. This is not Operational admission of the
        ;; edited source. The real selection above must reject it unmodified.
        (with-redefs [original/require-original-rules!
                      (fn [application catalog]
                        (when-not (and (= reservation/application-id application)
                                       (= changed catalog))
                          (throw (ex-info "Unexpected hypothetical selection." {})))
                        (operation-set/check-operation-set! catalog))]
          (let [projected (rebuild)]
            (is (= :stale-application-source (:reason (fixture/error-data #(check! old reserved)))))
            (doseq [op [:slot/reserve :slot/release]]
              (is (= ::reservation/command-mismatch (:error/type (fixture/error-data #(reservation/require-command! op (get-in old [:commands op]))))))
              (is (= (get-in projected [:commands op]) (reservation/require-command! op (get-in projected [:commands op]))))
              ;; Generic protocol branches do not encode the business guard.
              (is (= (get-in old [:commands op :plans]) (get-in projected [:commands op :plans]))))
            (is (some? (view/operation-control (context projected) :slot/release observed)))
            (is (some? (view/operation-control (context projected) :slot/release (assoc observed :state reserved))))
            (is (= :matched-abstract-transition (:status (check! projected empty-reserved))))
            (is (= :matched-abstract-transition (:status (check! projected reserved))))))
        ;; Restoration must restore the exact original selected source.
        (is (= ::original/operation-subject-mismatch
               (:error/type (fixture/error-data reservation/describe!))))))
    (is (= (get-in old [:commands :slot/release])
           (reservation/require-command! :slot/release (get-in old [:commands :slot/release]))))
    (is (= :matched-abstract-transition (:status (check! old empty-reserved))))))

(deftest changed-business-guard-is-not-the-selected-reservation
  (let [catalog (pilot/reservation-catalog)
        changed (strengthen-release catalog)
        old (rebuild)
        before {:slot/status :reserved :slot/active-claims 0 :slot/audit-tag :audit/original}
        after (assoc before :slot/status :available)
        observed {:slot-id "s1" :state before :csrf "csrf"
                  :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
                  :permitted-operations #{:slot/release}}
        context (ui/with-optimistic-operation-capabilities {} (get-in old [:prepared :capabilities]))
        build (fn [source operation]
                (construction/build-guarded-replacement!
                 (:construction (first (filter #(= operation (:id %)) (:operations source))))))
        old-release (build catalog :slot/release)
        old-witness (:observation (transition/require-transition! (:graph old) (:closure old)
                                                                 :slot/release before {} after))
        old-independent (independent/observe-transition! (:transition old-release) before {} after)]
    (is (some? (view/operation-control context :slot/release observed)))
    (is (true? (:matches? old-witness)))
    (is (true? (:matches? old-independent)))
    (with-redefs [pilot/reservation-catalog (constantly changed)]
      ;; The generic abstract catalog still supports this business change.
      ;; It is not the independently selected Operational application.
      (let [abstract (pilot/assemble-abstract-assurance!)
            fresh-release (build changed :slot/release)
            declaration (:transition fresh-release)
            eligible (assoc before :slot/active-claims 1)
            old-nodes (nodes-by-id (:graph old))
            new-nodes (nodes-by-id (:graph abstract))
            lineage (get-in abstract [:provenance :lineage])
            reserve-id (get-in lineage [:operations :slot/reserve :source-node-id])
            release-id (get-in lineage [:operations :slot/release :source-node-id])
            same? (fn same? [id]
                    (let [a (old-nodes id) b (new-nodes id)]
                      (and a b (= (dissoc a :subject-handle) (dissoc b :subject-handle))
                           (every? (comp same? :id) (:depends-on b)))))
            retained (into #{} (filter same?) (keys new-nodes))
            reused (update (:graph abstract) :nodes
                           (fn [nodes] (mapv #(if (retained (:id %)) (old-nodes (:id %)) %) nodes)))
            closure (dependency/check-application-dependencies! changed reused)]
        (is (not= (:transition-fingerprint old-release) (:transition-fingerprint fresh-release)))
        (is (= (build catalog :slot/reserve) (build changed :slot/reserve)))
        (is (contains? retained reserve-id))
        (is (not (contains? retained release-id)))
        (is (identical? (:subject-handle (old-nodes reserve-id))
                        (:subject-handle ((nodes-by-id reused) reserve-id))))
        (is (dependency/checked-application-dependencies? closure))
        (is (= :stale-application-source
               (:reason (fixture/error-data #(dependency/require-current-application-dependencies!
                                              (:closure old) changed reused)))))
        (is (= :observation-source-mismatch
               (:reason (fixture/error-data #(abstract-transition/require-original-observation!
                                              (:subject-fingerprint fresh-release)
                                              (:transition-fingerprint fresh-release)
                                              before {} after old-witness)))))
        (is (= :observation-source-mismatch
               (:reason (fixture/error-data #(independent/require-original-observation!
                                              declaration before {} after old-independent)))))
        (doseq [observe! [abstract-transition/observe-transition! independent/observe-transition!]]
          (is (= {:guard-holds? false :assignments-hold? true :frame-holds? true :matches? false}
                 (select-keys (observe! declaration before {} after)
                              [:guard-holds? :assignments-hold? :frame-holds? :matches?])))
          (is (true? (:matches? (observe! declaration eligible {} after)))))
        (is (dependency/checked-application-dependencies? (:closure abstract)))
        (is (not= (get-in old [:provenance :lineage :catalog-fingerprint])
                  (get-in abstract [:provenance :lineage :catalog-fingerprint])))
        (doseq [attempt [rebuild
                         #(reservation/derive-command! :slot/release)
                         #(view/operation-control context :slot/release observed)
                         #(transition/require-transition! (:graph abstract) (:closure abstract)
                                                          :slot/release before {} after)]]
          (let [error (fixture/error-data attempt)]
            (is (= ::original/rule-use-site-mismatch (:error/type error)))
            (is (contains? (:mismatched-use-sites error) [:guards :slot/release]))))))))
