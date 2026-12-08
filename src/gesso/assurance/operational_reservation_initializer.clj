(ns gesso.assurance.operational-reservation-initializer
  "Independent selected Reservation initialization and retained-root floor."
  (:require [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-reservation-writer-boundary :as boundary]
            [gesso.assurance.operational-reservation-writers :as writers]
            [gesso.assurance.operational-reservation-writer-inventory :as retained]
            [gesso.assurance.operational-rule-readers :as readers]))

(def duty :reservation-initializer)
(def requirement {:source "gesso.assurance.example.physical-single-node-proving/initialize-slot!"
                  :missing :complete-initializer-inventory-and-physical-adoption})
(def consumers ['gesso.assurance.example.physical-single-node-proving/initialize-slot!
                'gesso.assurance.example.physical-single-node-proving/require-retained-bootstrap!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(defn required-seed [slot]
  {:xt/id slot :revision 0 :created-at "v1494-created" :updated-at "v1494-created"
   :status "available" :claims 0 :audit-tag "preserved"})

(defn required-bootstrap [slot]
  [["ASSERT ? = (SELECT COUNT(*) FROM gesso_v1494_reservation_slots WHERE _id = ?)" 0 slot]
   [:put-docs :gesso_v1494_reservation_slots (required-seed slot)]])

(def required-inventory
  {:initial-condition {:readers #{:slot/status :slot/active-claims}
                       :expression [:and [:in [:read :slot/status] [:literal #{:available :reserved}]]
                                    [:>= [:read :slot/active-claims] [:literal 0]]
                                    [:<= [:read :slot/active-claims] [:literal 1]]]}
   :version-keys {:revision-key :revision :created-at-key :created-at :updated-at-key :updated-at}
   :source-id "gesso/proving-reservation" :writer :initializer/bootstrap
   :seeds (into {} (map (juxt identity required-seed)) ["review-slot" "other-slot"])
   :bootstrap (into {} (map (juxt identity required-bootstrap)) ["review-slot" "other-slot"])
   :abstract {:slot/status :available :slot/active-claims 0 :slot/audit-tag :preserved}})

(defn observe-inventory! []
  (#'boundary/reviewed-sources!)
  (let [slots ["review-slot" "other-slot"]]
    {:initial-condition (get-in (reservation/describe!) [:catalog :initial-condition])
     :version-keys physical/version-keys :source-id physical/outbox-source-id
     :writer retained/bootstrap
     :seeds (into {} (map (juxt identity physical/initial-document)) slots)
     :bootstrap (into {} (map (juxt identity #'physical/bootstrap-operations)) slots)
     :abstract (physical/physical->abstract (physical/initial-document (first slots)))}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!)) (= required-inventory observed))
      (throw (ex-info "Original selected Reservation initializer inventory changed." {:observed observed})))
    {:scope :reviewed-reservation-initializer-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(def required-tests
  {"gesso.assurance.example.reservation-submission-policy-test"
   #{"retained-seed-must-have-original-guarded-envelope"
     "retained-bootstrap-must-have-valid-current-slot"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-reservation-initializer-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn retained-matches? [report]
  (and (writers/retained-matches? report)
       (every? (fn [role]
                 (let [{:keys [cut successor]} (get-in report [:lifecycle role])]
                   (and (= {:status :observed :domain-matched-count 3 :worker-matched-count 4
                            :schema-matched? true :manifest-matched? true :matched-count 9 :unexplained-count 0
                            :complete-writer-coverage :not-established :authority :none} cut)
                        (= {:distinct-generation? true :http-status 200 :resolution :confirmed
                            :retained-intents-preserved? true :intent-count 3
                            :predecessor-captures-excluded? true} successor))))
               [:restart :provisioned])))
