(ns gesso.assurance.operational-reservation-writers
  "Independent selected Reservation writer floor, not exclusion of external writers."
  (:require [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-reservation-writer-boundary :as boundary]
            [gesso.assurance.operational-reservation-writer-inventory :as retained]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.model.tx :as tx]))

(def duty :reservation-writers)
(def requirement {:source "gesso.assurance.example.physical-single-node-proving/execute-slot!"
                  :missing :complete-installed-writer-and-callback-inventory})
(def consumers ['gesso.assurance.example.physical-single-node-proving/execute-slot!
                'gesso.assurance.example.physical-single-node-proving/selected-submission-policy!
                'gesso.live.outbox.maintenance-policy/admit])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(def operations #{:slot/reserve :slot/release})
(def required-writers (conj operations :initializer/bootstrap))
(def required-ingress
  {:model-plan :mediate :adapter :mediate :manifest :mediate
   :mapped-initializer :mediate :reservation-bootstrap :mediate-or-exclude
   :reservation-operation :mediate :lease :mediate :acknowledgment :mediate
   :owner-lifecycle :qualify-continuous-mediation
   :history-callbacks :exclude-unmediated-callback-writes
   :raw-provider :exclude-unmediated-access :alternate-jdbc :exclude-unmediated-access
   :biff-provider :exclude-unmediated-access :mediated-diagnostic :mediate
   :diagnostic-provider :exclude-unmediated-access :external-storage :exclude-external-writers})

(def required-inventory
  {:table :gesso_v1494_reservation_slots :operations operations :bootstrap :initializer/bootstrap
   :publication {:source "gesso/proving-reservation" :topic :gesso-proving-reservation :subject-key :id}
   :transitions {:slot/reserve {:guard {:readers #{:slot/status} :expression [:= [:read :slot/status] [:literal :available]]}
                                :reads #{:slot/status} :writes #{:slot/status :slot/active-claims}
                                :replacements {:slot/status [:literal :reserved] :slot/active-claims [:literal 1]}
                                :frame #{:slot/audit-tag}}
                 :slot/release {:guard {:readers #{:slot/status} :expression [:= [:read :slot/status] [:literal :reserved]]}
                                :reads #{:slot/status} :writes #{:slot/status :slot/active-claims}
                                :replacements {:slot/status [:literal :available] :slot/active-claims [:literal 0]}
                                :frame #{:slot/audit-tag}}}
   :physical {:slot/reserve {:after ["reserved" 1 8] :frame true :guard true :single-command true}
              :slot/release {:after ["available" 0 8] :frame true :guard true :single-command true}}
   :ingress required-ingress})

(defn- physical-cut [op status claims]
  (let [before {:xt/id "review-slot" :revision 7 :created-at "original" :updated-at "previous"
                :status status :claims claims :audit-tag "reviewed"}
        plan (#'physical/transition-plan before op)
        command (first (:commands plan)) after (:model/after command)]
    {:after ((juxt :status :claims :revision) after)
     :frame (and (= (dissoc before :status :claims :revision :updated-at)
                    (dissoc after :status :claims :revision :updated-at))
                 (= "v1494-revision-8" (:updated-at after)))
     :guard (= [(tx/assert-one :gesso_v1494_reservation_slots
                               [:and [:= :xt/id "review-slot"] [:= :status status]
                                [:= :claims claims] [:= :audit-tag "reviewed"]])] (:assertions plan))
     :single-command (and (= 1 (count (:commands plan))) (= :gesso_v1494_reservation_slots (:model/entity-type command))
                          (= op (:model/operation command)) (= "review-slot" (:model/id command))
                          (= before (:model/before command)) (false? (:emit plan)))}))

(defn observe-inventory! []
  ;; Revalidate the existing pinned writer resources and consumer identities.
  ;; This observes source bytes, not loaded-bytecode integrity.
  (#'boundary/reviewed-sources!)
  (let [{:keys [catalog surface]} (reservation/describe!)]
    {:table physical/table :operations physical/operation-ids :bootstrap retained/bootstrap
     :publication {:source physical/outbox-source-id :topic (:publication-topic surface)
                   :subject-key (get-in (reservation/publication-selection) [:subject-keys (:publication-topic surface)])}
     :transitions (into {} (map (fn [{:keys [id construction]}]
                                  [id (select-keys construction [:guard :reads :writes :replacements :frame])])) (:operations catalog))
     :physical {:slot/reserve (physical-cut :slot/reserve "available" 0)
                :slot/release (physical-cut :slot/release "reserved" 1)}
     :ingress (into {} (map (fn [[id entry]] [id (:duty entry)])) (ingress/reviewed-entry-points))}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!)) (= required-inventory observed))
      (throw (ex-info "Original selected Reservation writer inventory changed." {:observed observed})))
    {:scope :reviewed-reservation-writers-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(def required-tests
  {"gesso.assurance.example.reservation-submission-policy-test"
   #{"selected-reservation-footprint-refuses-altered-submission"
     "selected-reservation-refuses-equal-but-differently-typed-footprint"
     "selected-manifest-refuses-inexact-establishment"}
   "gesso.assurance.operational-reservation-writer-boundary-test"
   #{"selected-writer-source-inventory-requires-current-reviewed-bytes"}
   "gesso.live.outbox.maintenance-policy-test"
   #{"exact-maintenance-policy-preserves-physical-payload"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-reservation-writers-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn retained-matches? [report]
  (let [writer (get-in report [:lifecycle :writer])]
    (and (= :selected-reservation-retained-writer-inventory-v2 (:scope writer))
         (= required-writers (:required-writers writer) (:observed-writers writer))
         (= #{} (:missing-writers writer) (:unmatched-sample-indices writer))
         (= :observed (:retained-snapshot writer))
         (= 0 (:unmatched-version-times writer) (:unmatched-version-rows writer) (:missing-version-rows writer))
         (= :not-established (:complete-writer-coverage writer)) (= :none (:authority writer))
         (= {:same-transaction-unmatched-rows 1 :outside-unmatched-rows 2}
            (get-in report [:lifecycle :unmediated-controls])))))
