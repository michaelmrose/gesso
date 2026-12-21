(ns gesso.assurance.operational-claim-deployment
  "Independent selected Claim deployment and initializer floor, not authentication proof."
  (:require [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as claim]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-rule-readers :as readers]))

(def duty :claim-deployment)
(def requirement {:source "gesso.assurance.example.claim-boot/start!"
                  :missing :original-deployment-owned-principal-policy-and-initializer})
(def consumers ['gesso.assurance.example.claim-boot/start-owned!
                'gesso.assurance.example.claim-boot/require-initialization-root!
                'gesso.assurance.operational-installation-inventory/require-effect-bindings!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(def required-inventory
  {:access {:helpers #{"helper-1" "helper-2"} :reader :fixture/reader}
   :roles {:browser-role :browser :authority-role :authority}
   :operation :request/claim
   :protected-rows #{[:requests "r1"] [:memberships "helper-1"] [:memberships "helper-2"]
                     [:request_assignments "primary-r1"]}
   :journal-slots #{[:journal-slot "helper-1" :request/claim] [:journal-slot "helper-2" :request/claim]}
   :initial-condition {:readers #{:request/status :request/revision :assignment/helper :journal/one :journal/two}
                       :expression [:and [:and [:= [:read :request/status] [:literal :open]]
                                                [:= [:read :request/revision] [:literal 0]]
                                                [:= [:read :assignment/helper] [:literal nil]]
                                                [:= [:read :journal/one] [:literal nil]]
                                                [:= [:read :journal/two] [:literal nil]]]
                                    [:>= [:read :request/revision] [:literal 0]]]}})

(defn observe-inventory! []
  (let [m (model/model-source) r (:requirements (claim/describe! m))]
    {:access (:claim/access r) :roles (:claim/roles r) :operation (:claim/operation r)
     :protected-rows (:claim/protected-rows r) :journal-slots (:claim/journal-slots r)
     :initial-condition (get-in m [:catalog :initial-condition])}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!))
                   (= required-inventory observed))
      (throw (ex-info "Original selected Claim deployment inventory changed." {:observed observed})))
    {:scope :reviewed-claim-deployment-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

;; The reference initializer is a selected physical witness, not a required
;; literal for every deployment. Retained establishment must bind its exact bytes.
(def reference-initializer
  [[:put-docs :requests {:xt/id "r1" :status :open :revision 0 :created-at "t0" :updated-at "t0" :request/location-id "l1"}]
   [:put-docs :memberships {:xt/id "helper-1" :active true :revision 0 :created-at "t0" :updated-at "t0"}
    {:xt/id "helper-2" :active true :revision 0 :created-at "t0" :updated-at "t0"}]])

(def ^:private required-callbacks
  #{[:pre-traffic-check!] [:mapped-writer-policy :observe!]
    [:assembled-operations :authorize-request?] [:assembled-fragments :resolve-id]
    [:assembled-sse :session-authorized?]})

(defn- installed-config-matches? [{:keys [deployment-config provider-config config-callbacks]}]
  ;; A startup comparison precedes acquisition. Require the installed owner
  ;; and the complete original callback comparison, including any extra paths.
  (let [installed {:phase :installed-config :status :matched :authority :none :certificate :not-issued}
        paths (:required config-callbacks)]
    (and (= (assoc installed :scope :selected-claim-deployment-config :different-fields #{}
                   :generated-publication-rules :excluded :effective-config-correspondence :not-established)
            deployment-config)
         (= (assoc installed :scope :selected-claim-provider-config :physical-provider-correspondence :not-established)
            provider-config)
         (set? paths) (every? paths required-callbacks)
         (= {:scope :selected-claim-deployment-callbacks :status :matched :owner :current
             :required paths :observed paths :excluded-paths #{} :missing #{} :unexpected #{} :mismatched #{}
             :publication-selection :matched :callback-body-exclusion :not-established
             :authority :none :certificate :not-issued}
            config-callbacks))))

(defn reference-installation-matches? [initializer source-id checked installation]
  (let [root (:initialization-root installation) effects (:effect-bindings installation)
        fields [:catalog-fingerprint :case-fingerprint :initialization-fingerprint]]
    (and (= reference-initializer initializer)
         (string? source-id) (= source-id (:source-id root) (:source-id installation))
         (= :selected-initialization-root (:scope root))
         (= :matched (:manifest-envelope root) (:initialization-envelope root))
         (= :checked-supplied-projection (:physical-correspondence root))
         (every? #(and (string? %) (seq %)) (map checked fields))
         (= (select-keys checked fields) (select-keys root fields))
         (integer? (:manifest-tx-id root)) (integer? (:initialization-tx-id root))
         (< (:manifest-tx-id root) (:initialization-tx-id root))
         (instance? java.time.Instant (:system-time root))
         (= :none (:authority root) (:authority effects) (:authority installation))
         (= :not-issued (:certificate root) (:certificate effects) (:certificate installation))
         (= :matched (:status effects))
         (= {:executor :matched :principal :matched :reader :matched :dispatch :matched :initializer :matched}
            (:bindings effects))
         (= :selected-mapped-policy (:initializer-scope effects))
         (installed-config-matches? effects))))

(def required-tests
  {"gesso.assurance.example.claim-retained-root-test"
   #{"claim-owned-startup-binds-initializer-to-retained-root"}
   "gesso.assurance.example.claim-deployment-binding-test"
   #{"selected-claim-retains-source-data-consumed-by-owner"}
   "gesso.assurance.operational-installation-inventory-test"
   #{"selected-claim-refuses-extra-startup-config-callback"
     "selected-claim-refuses-history-callbacks-before-acquisition"
     "selected-claim-binds-original-pre-traffic-verifier"
     "selected-claim-refuses-substituted-provider-config-before-acquisition"
     "selected-claim-refuses-remaining-startup-config-substitutions"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-claim-deployment-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))
