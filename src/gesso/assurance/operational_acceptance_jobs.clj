(ns gesso.assurance.operational-acceptance-jobs
  "Selected O observation job requirements. Neither an execution receipt nor
   a complete O job inventory; matching caller reports grants no authority."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as claim]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-inventory :as operational]
            [gesso.assurance.subject :as subject]))

(def required-job-ids
  #{:operational-job/claim-orders :operational-job/claim-acquisition
    :operational-job/reservation-installed})

(defn describe! []
  (let [{:keys [application-id source-fingerprint requirements]}
        (claim/describe! (model/model-source))
        original (operational/describe!)
        alternatives (:claim/alternatives requirements)
        reader (:claim/reader requirements)
        command #{[application-id :command-route (:claim/operation requirements)]}
        acquisition #{[application-id :fragment-route (:fragment reader)]
                      [application-id :stream-route (:fragment reader)]}
        common {:source-fingerprint source-fingerprint :authority :none
                :certificate :not-issued :generation-correspondence :not-established
                :physical-refinement :not-established}
        order (fn [winner loser]
                (let [accept (model/alternative-id winner :accept)
                      refuse (model/alternative-id loser :refuse)
                      aborted (model/alternative-id loser :accept)]
                  {:writer (merge common
                                  {:scope :selected-claim-retained-writer-inventory
                                   :installed-alternatives alternatives
                                   :missing-installed-alternatives #{}
                                   :retained-cut :observed :unmatched-transactions #{}
                                   :committed-alternatives #{accept refuse}
                                   :aborted-alternatives #{aborted}})
                   :replay (merge common
                                  {:scope :selected-claim-replay-observation-comparison
                                   :observed-read-only #{(model/alternative-id winner :replay-accepted)
                                                         (model/alternative-id loser :replay-rejected)}
                                   :unmatched-sample-indices #{} :observed-dispatch command
                                   :observer-premise :trusted-same-host-sample})}))
        reservation-source (reservation/describe!)
        reservation-ops (:operation-ids reservation-source)
        reservation-writers (conj reservation-ops :initializer/bootstrap)
        reservation-app (:application-id reservation-source)
        reservation-fragment (get-in reservation-source [:surface :fragment])
        reservation-routes #{[reservation-app :fragment-route reservation-fragment]
                             [reservation-app :stream-route reservation-fragment]}
        reservation-common (assoc common :source-fingerprint (:source-fingerprint reservation-source)
                                  :observer-premise :trusted-same-host-sample)
        jobs {:operational-job/claim-orders
              {:namespace "gesso.assurance.operational-replay-inventory-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:helper-1 (order "helper-1" "helper-2")
                         :helper-2 (order "helper-2" "helper-1")}}
              :operational-job/claim-acquisition
              {:namespace "gesso.assurance.operational-acquisition-inventory-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:reader {:acquisition (merge common
                                                     {:scope :selected-claim-acquisition-observation-comparison
                                                      :required-dispatch acquisition
                                                      :observed-dispatch acquisition
                                                      :observed-denials acquisition
                                                      :unobserved-dispatch #{} :unobserved-denials #{}
                                                      :observer-premise :trusted-same-host-sample
                                                      :browser-adoption :not-observed})}}}
              :operational-job/reservation-installed
              {:namespace "gesso.assurance.example.reservation-installed-test"
               :lane :jvm :artifact :recorded-fixture
               :reports {:lifecycle
                         {:writer (merge reservation-common
                                         {:scope :selected-reservation-retained-writer-inventory
                                          :required-writers reservation-writers :observed-writers reservation-writers
                                          :missing-writers #{} :unmatched-sample-indices #{}
                                          :retained-snapshot :observed :unmatched-version-times 0
                                          :complete-writer-coverage :not-established})
                          :acquisition (merge reservation-common
                                              {:scope :selected-reservation-acquisition-observation-comparison
                                               :required-operations reservation-ops
                                               :observed-publications reservation-ops
                                               :observed-fragment-operations reservation-ops
                                               :missing-publications #{} :missing-fragment-operations #{}
                                               :required-dispatch reservation-routes :observed-dispatch reservation-routes
                                               :observed-denials reservation-routes
                                               :unobserved-dispatch #{} :unobserved-denials #{}
                                               :browser-adoption :not-observed})}}}}
        description {:scope :selected-operational-observation-jobs
                     :profile-id (:profile-id original)
                     :operational-fingerprint (:fingerprint original)
                     :source-fingerprint source-fingerprint
                     :reservation-source-fingerprint (:source-fingerprint reservation-source)
                     :required-capabilities (set (keys (:capabilities original)))
                     :jobs jobs}]
    (when-not (and (= required-job-ids (set (keys jobs)))
                   (= alternatives
                      (into #{} (mapcat (fn [r] (concat (get-in r [:writer :committed-alternatives])
                                                       (get-in r [:replay :observed-read-only]))))
                            (vals (get-in jobs [:operational-job/claim-orders :reports])))))
      (throw (ex-info "Selected Operational job inventory drift." {:error/type ::inventory-drift})))
    (assoc description :fingerprint
           (:fingerprint (subject/describe-subject {:kind :application
                                                    :id :operational-profile/selected-jobs-v1
                                                    :interface description})))))

(defn- matches? [required offered]
  (if (map? required)
    (and (map? offered)
         (every? (fn [[k v]] (and (contains? offered k) (matches? v (get offered k)))) required))
    (= required offered)))

(defn review!
  "Compare caller-supplied diagnostic reports by job and execution role.
   A job exit code, copied fingerprint or successful subset is insufficient.
   Reports are not authenticated here. Even agreement with every selected
   report leaves full Operational qualification explicitly unperformed."
  [offered]
  (when-not (map? offered)
    (throw (ex-info "Expected job-indexed observation reports." {:error/type ::invalid-reports})))
  (let [{:keys [jobs required-capabilities] :as original} (describe!)
        present (set (keys offered))
        missing (set/difference required-job-ids present)
        unexpected (set/difference present required-job-ids)
        mismatched (into #{} (remove #(matches? (get-in jobs [% :reports]) (get offered %)))
                         (set/intersection present required-job-ids))
        matched (set/difference required-job-ids missing mismatched)]
    (assoc original :required-job-ids required-job-ids :matched-jobs matched
           :missing-jobs missing :unexpected-jobs unexpected :mismatched-jobs mismatched
           :selected-status (if (every? empty? [missing unexpected mismatched])
                              :descriptions-matched :incomplete-or-mismatched)
           :unqualified-capabilities required-capabilities
           :qualification :not-performed :authority :none :certificate :not-issued)))
