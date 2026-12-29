(ns gesso.assurance.operational-constructor-source
  "Reviewed selected Operational constructor and rule-use-site source duty.
   This is a bounded public semantic surface, not a census of all Gesso APIs."
  (:require [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.single-node-proving :as reservation]
            [gesso.assurance.example.original-rule-requirements :as original]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.assurance.rule-use-sites :as use-sites]
            [gesso.assurance.subject :as subject]))

;; The public semantic boundary families reviewed in the v3173 crosswalk.
;; Freeze all arglist-bearing exports in these namespaces, including helper APIs;
;; adding or removing one requires review, not automatic qualification.
(def reviewed-namespaces
  '[gesso.assurance.subject gesso.assurance.dependency
    gesso.assurance.rule gesso.assurance.rule-type gesso.assurance.rule-normalize
    gesso.assurance.rule-eval gesso.assurance.transition gesso.assurance.opaque
    gesso.assurance.rule-use-sites gesso.assurance.proof.operation-set
    gesso.assurance.proof.jvm-cljs-semantics
    gesso.live.application-authoring gesso.live.browser.entrypoint
    gesso.live.optimistic.preflight gesso.live.optimistic.route-preflight
    gesso.live.optimistic.execution-preflight gesso.live.model
    gesso.live.acquisition-preflight gesso.live.operation-acquisition-preflight
    gesso.live.application-preflight gesso.model.certified-plan gesso.model.inductive-plan])

(defn constructor-inventory! []
  (into {} (for [n reviewed-namespaces]
             (do (require n)
                 [(str n) (into #{} (for [[name v] (ns-publics n)
                                          :when (contains? (meta v) :arglists)]
                                      (str name)))]))))

(defn rule-inventory! []
  (into {} (for [[app catalog] [[:example/two-helper-claim (claim/catalog)]
                                 [:example/reservation (reservation/reservation-catalog)]]]
             (let [checked (original/require-original-rules! app catalog)
                   report (use-sites/describe-operation-set! catalog)]
               (when-not (= checked (:catalog-report report))
                 (throw (ex-info "Original catalog observation differs." {:application app})))
               [app (select-keys report [:sites :frames])]))))

(defn identity-of [id value]
  (:fingerprint (subject/describe-subject {:kind :application :id id :interface value})))

(def constructor-id :operational-profile/reviewed-public-constructors-v1)
(def rule-id :operational-profile/reviewed-rule-use-sites-v1)
;; v3744 reviews exactly the v3634 owned-schema export added to this
;; inventory: gesso.model.inductive-plan/mapped-table-columns!.
;; The original 180 exports and the rule-use-site floor are unchanged.
(def constructor-fingerprint
  "sha256:31de5679fea263643e05dd4dd8b4ac441d711870a60b76e628b276d892f2c5de")
(def rule-fingerprint
  "sha256:cef2483d015810671fa0cf6771242245d6bae152006cdc3437bdd129b5fb931f")

;; Independent original duty/consumer locators (not supplied by the observer).
(def duty :supported-public-constructors)
(def requirement
  {:source "gesso.live.application-authoring/prepare-backbone!"
   :missing :independent-supported-constructor-and-rule-use-site-inventory})
(def consumers
  ['gesso.live.application-authoring/require-source-application!
   'gesso.assurance.example.original-rule-requirements/require-original-rules!
   'gesso.assurance.example.physical-single-node-proving/checked-guard-plan!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(defn observe! [binding]
  ;; Public export metadata survives a lost Var root. Check the three
  ;; reviewed functions before using the rule reader. Availability alone
  ;; does not establish implementation identity or actual invocation.
  (doseq [consumer consumers]
    (let [v (requiring-resolve consumer)]
      (when-not (and (var? v) (fn? (var-get v)))
        (throw (ex-info "Reviewed constructor consumer is unavailable."
                        {:error/type ::unavailable-consumer :consumer consumer})))))
  (let [constructors (constructor-inventory!) rules (rule-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (= constructor-fingerprint (identity-of constructor-id constructors))
                   (= rule-fingerprint (identity-of rule-id rules)))
      (throw (ex-info "Reviewed constructor or rule-use-site inventory changed." {})))
    {:scope :reviewed-constructor-source-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint
     :constructor-fingerprint constructor-fingerprint :rule-fingerprint rule-fingerprint}))

(def required-tests
  {"gesso.assurance.example.physical-single-node-guard-correspondence-test"
   #{"substituted-catalog-constructor-fails-closed"
     "substituted-transaction-lowerer-fails-closed"
     "substituted-typed-guard-evaluator-fails-closed"
     "substituted-plan-builder-cannot-submit-a-weakened-plan"}})
(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :constructor-fingerprint :rule-fingerprint :tests}
          (set (keys report)))
       (= :reviewed-constructor-source-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= constructor-fingerprint (:constructor-fingerprint report))
       (= rule-fingerprint (:rule-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
