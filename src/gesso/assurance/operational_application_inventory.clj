(ns gesso.assurance.operational-application-inventory
  "Reviewed bounded Claim/Reservation denominator and protected ingress (30)."
  (:require [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.assurance.subject :as subject]))

;; Independently reviewed v3547 declarations: 56 entries including ten
;; abstract alternatives and seven routes; all source owners and open duties.
;; Review changes to this floor rather than deriving it from offered evidence.
(def source-fingerprint
  "sha256:aef5105c9edaa6eead0acbad549483b4787d15a18940d359caea7c5b99130dae")
(def ingress-fingerprint
  "sha256:fac98f45bf942ba3edbcda83b8fd6a39521b2f865a623081c35786ccfa26dddc")

(defn- identity-of [id interface]
  (:fingerprint (subject/describe-subject {:kind :application :id id :interface interface})))

(defn original-source? [description]
  (and (= 56 (count (:entries description)))
       (= source-fingerprint (:fingerprint description)
          (identity-of :operational-profile/selected-source-inventory-v3
                       (select-keys description [:entries :source-owners :unresolved-source-duties])))))

(defn original-ingress? [entries]
  (and (map? entries) (= 16 (count entries))
       (every? #(and (vector? (:sources %)) (every? symbol? (:sources %))) (vals entries))
       (= ingress-fingerprint
          (identity-of :operational-profile/selected-ingress-v1
                       (into {} (map (fn [[k v]] [k (update v :sources #(mapv str %))])) entries)))))

(defn observe! [binding]
  (when-not (and (= source-fingerprint (:operational-source-fingerprint binding))
                 (string? (:run-fingerprint binding))
                 (original-source? (source/describe!))
                 (original-ingress? (ingress/reviewed-entry-points)))
    (throw (ex-info "Original application or ingress inventory changed." {})))
  {:scope :reviewed-application-inventory-v1
   :run-fingerprint (:run-fingerprint binding)
   :source-fingerprint source-fingerprint :ingress-fingerprint ingress-fingerprint})

(def required-tests
  {"gesso.assurance.operational-installation-inventory-test"
   #{"reviewed-ingress-retains-lifecycle-and-bypass-duties"}
   "gesso.assurance.reference-writer-classification-test"
   #{"declared-partition-and-reviewed-policy" "reject-incomplete-or-inconsistent-classification"}
   "gesso.assurance.operational-reservation-writer-boundary-test"
   #{"selected-writer-source-inventory-requires-current-reviewed-bytes"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (= #{:scope :run-fingerprint :source-fingerprint :ingress-fingerprint :tests} (set (keys report)))
       (= :reviewed-application-inventory-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= ingress-fingerprint (:ingress-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
