(ns gesso.assurance.operational-claim-writers
  "Selected Claim protected writers and maintenance inventory, not writer exclusion."
  (:require [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.live.outbox.writer-policy :as policy]
            [gesso.model.certified-plan :as plan]))

(def duty :claim-writers)
(def requirement {:source "gesso.live.outbox.writer-policy/build-policy!"
                  :missing :complete-protected-writer-and-maintenance-inventory})
(def consumers ['gesso.live.outbox.writer-policy/build-policy!
                'gesso.live.outbox.writer-policy/managed-worker-maintenance-admission
                'gesso.live.outbox.worker-capture/qualify-installed-worker!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(def a1 :fixture.claim.helper-1/accept)
(def a2 :fixture.claim.helper-2/accept)
(def r1 :fixture.claim.helper-1/refuse)
(def r2 :fixture.claim.helper-2/refuse)
(def writers #{a1 a2 r1 r2})
(def replay-1 #{:fixture.claim.helper-1/replay-accepted :fixture.claim.helper-2/replay-rejected})
(def replay-2 #{:fixture.claim.helper-2/replay-accepted :fixture.claim.helper-1/replay-rejected})
(def read-only (into replay-1 replay-2))
(def journal-1 [:journal-slot "helper-1" :request/claim])
(def journal-2 [:journal-slot "helper-2" :request/claim])
(def accepted-targets #{[:document :requests "r1"] [:document :request_assignments "primary-r1"]})
(def required-inventory
  {:targets {:request/status [:document :requests "r1" :status]
             :request/revision [:document :requests "r1" :revision]
             :assignment/helper [:nullable-document :request_assignments "primary-r1" :helper]
             :membership/one [:document :memberships "helper-1" :active]
             :membership/two [:document :memberships "helper-2" :active]
             :journal/one journal-1 :journal/two journal-2}
   :write-targets (merge (zipmap read-only (repeat #{}))
                         {a1 (conj accepted-targets journal-1) a2 (conj accepted-targets journal-2)
                          r1 #{journal-1} r2 #{journal-2}})
   :publication-writers #{a1 a2}
   :maintenance-tables {:gesso_publication_manifests :manifest :gesso_live_outbox :worker}
   :reserved-tables #{:gesso_commands :gesso_transition_evidence :gesso_initializations
                      :gesso_publication_manifests :gesso_live_outbox}})

(defn observe-inventory! []
  (let [{:keys [catalog target-map publication-derivations]} (model/model-source)]
    {:targets target-map
     :write-targets (into {} (map (fn [{:keys [id construction]}]
                                   [id (:write-targets (plan/check-target-mapping! construction target-map))]))
                          (:operations catalog))
     :publication-writers (into #{} (keep (fn [[id derivation]] (when derivation id))) publication-derivations)
     ;; Inspect the actual selected policy table declarations, not a report
     ;; from an installed worker claiming its own completeness.
     :maintenance-tables (var-get #'policy/maintenance-kinds)
     :reserved-tables (var-get #'policy/reserved-tables)}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!))
                   (= required-inventory observed))
      (throw (ex-info "Original selected Claim writer inventory changed." {})))
    {:scope :reviewed-claim-writers-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(def required-tests
  {"gesso.live.outbox.maintenance-policy-test"
   #{"exact-maintenance-policy-preserves-physical-payload"
     "historical-worker-relation-checks-clock-and-complete-payload"
     "historical-worker-envelope-checks-retained-operations"}
   "gesso.live.outbox.initialization-test"
   #{"selected-writer-policy-reserves-infrastructure-tables"
     "worker-maintenance-requires-current-activated-generation"}
   "gesso.live.outbox.lifecycle-test"
   #{"exact-maintenance-handoffs-within-real-scheduled-cycle"}
   "gesso.assurance.reference-mapped-host-recovery-test"
   #{"worker-authentication-premises-bind-original-maintenance"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-claim-writers-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn orders-match? [orders]
  (every? (fn [[helper committed aborted replays]]
            (let [{:keys [writer replay]} (get orders helper)]
              (and (= writers (:required-writers writer))
                   (= read-only (:required-read-only writer))
                   (= (into writers read-only) (:installed-alternatives writer))
                   (= committed (:committed-alternatives writer))
                   (= #{aborted} (:aborted-alternatives writer))
                   (= replays (:observed-read-only replay))
                   (= :none (:authority writer) (:authority replay))
                   (= :not-established (:generation-correspondence writer) (:generation-correspondence replay)))))
          [[:helper-1 #{a1 r2} a2 replay-1] [:helper-2 #{a2 r1} a1 replay-2]]))
