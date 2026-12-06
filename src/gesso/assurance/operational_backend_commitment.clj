(ns gesso.assurance.operational-backend-commitment
  "Bounded mapped transaction and readback regression floor for packet 17."
  (:require [gesso.assurance.operational-rule-readers :as readers]))

;; Real framed executor, XTDB abort, commit-basis and historical readback,
;; failed correspondence and lost receipt. Select the relevant original var.
(def required-tests
  {"gesso.model.mapped-projection-test"
   #{"selected-publication-executor-submits-the-framed-canonical-plan"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :tests} (set (keys report)))
       (= :reviewed-mapped-backend-commitment-v1 (:scope report))
       (string? (:run-fingerprint binding))
       (= (:run-fingerprint binding) (:run-fingerprint report))
       (readers/complete-tests? required-test-ids (:tests report))))
