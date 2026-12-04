(ns gesso.assurance.example.claim-profile
  "Versioned original qualification denominator for the selected Claim example.
   Independent of job discovery, execution results and release permission."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as original]
            [gesso.assurance.subject :as subject]))

(def profile-id :claim-profile/selected-qualification-v1)
(def version 1)

;; The source owner names required observations, not test namespaces. Negative
;; controls remain mandatory even when a job covers both kinds. This is a
;; selected example qualification, not full R5.1 or universal CLM-R2.
(def ^:private requirements
  {:claim-check/construction
   {:source-keys #{:claim/operation :claim/roles :claim/route :claim/alternatives}
    :controls {:claim-control/original-assembly [:positive :structural nil]
               :claim-control/missing-operation [:negative :structural :boundary/application-preflight]}}
   :claim-check/admission
   {:source-keys #{:claim/access :claim/route}
    :controls {:claim-control/current-subject [:positive :structural nil]
               :claim-control/crossed-handle [:negative :structural :boundary/subject-admission]
               :claim-control/authorized-command [:positive :runtime nil]
               :claim-control/reader-write [:negative :runtime :boundary/http-admission]}}
   :claim-check/physical-transition
   {:source-keys #{:claim/protected-rows :claim/journal-slots :claim/outcomes :claim/alternatives}
    :controls {:claim-control/winning-claim [:positive :physical nil]
               :claim-control/losing-claim [:negative :physical :boundary/transaction]}}
   :claim-check/recovery
   {:source-keys #{:claim/journal-slots :claim/outcomes :claim/access}
    :controls {:claim-control/response-loss-recovery [:positive :physical nil]
               :claim-control/conflicting-replay [:negative :runtime :boundary/command-admission]}}
   :claim-check/publication
   {:source-keys #{:claim/publication-topics :claim/reader}
    :controls {:claim-control/aleph-delivery [:positive :runtime nil]
               :claim-control/wrong-scope [:negative :runtime :boundary/live-acquisition]}}
   :claim-check/browser
   {:source-keys #{:claim/browser-control :claim/reader :claim/route}
    :controls {:claim-control/strict-browser-settlement [:positive :browser nil]
               :claim-control/explicit-refresh [:positive :browser nil]
               :claim-control/wrong-target [:negative :browser :boundary/browser-adoption]}}
   :claim-check/static
   {:source-keys #{:claim/operation :claim/roles :claim/alternatives}
    :controls {:claim-control/typed-source [:positive :structural nil]
               :claim-control/typed-invalid-source [:negative :structural :boundary/static-checker]}}
   :claim-check/bounded-model
   {:source-keys #{:claim/alternatives :claim/protected-rows :claim/outcomes}
    :controls {:claim-control/bounded-original [:positive :semantic nil]
               :claim-control/mutated-guard [:negative :semantic :boundary/model-checker]}}
   :claim-check/startup
   {:source-keys #{:claim/operation :claim/reader :claim/browser-control}
    :controls {:claim-control/current-installation [:positive :physical nil]
               :claim-control/wrong-initializer [:negative :physical :boundary/pre-traffic-check]}}})

(defn describe!
  "Recompute the profile against the original Claim model and surface.
   No jobs, receipts or caller-defined reduced requirements are accepted."
  []
  (let [source (try
                 (original/describe! (model/model-source))
                 (catch clojure.lang.ExceptionInfo error
                   (throw (ex-info (ex-message error)
                                   (assoc (ex-data error)
                                          :source-requirement :candidate/original-source
                                          :source-application original/application-id
                                          :source-owner 'gesso.assurance.example.claim-model/model-source)
                                   error))))
        covered (into #{} (mapcat :source-keys) (vals requirements))
        controls (for [[requirement {:keys [controls]}] requirements
                       [id [kind class boundary]] controls]
                   [id {:requirement requirement :kind kind :class class
                        :expected-boundary boundary}])
        by-id (into {} controls)]
    (when-not (and (= covered (set (keys (:requirements source))))
                   (= (count controls) (count by-id)))
      (throw (ex-info "Claim profile source inventory diverged."
                      {:error/type ::invalid-profile-source
                       :uncovered-source-keys (set/difference (set (keys (:requirements source))) covered)
                       :unexpected-source-keys (set/difference covered (set (keys (:requirements source))))})))
    (let [profile {:profile-id profile-id :version version
                   :application-id (:application-id source)
                   :source-fingerprint (:source-fingerprint source)
                   :scope :selected-claim-qualification
                   :requirements (into {} (map (fn [[id row]] [id (update row :controls (comp set keys))])) requirements)
                   :controls by-id}
          identity (subject/describe-subject {:kind :application :id profile-id :interface profile})]
      (assoc profile :profile-fingerprint (:fingerprint identity)
             :authority :none :certificate :not-issued))))

(defn job-coverage!
  "Compare proposed job-to-control mappings with the original profile.
   Jobs are evidence routes, never observations. Missing one control leaves
   its requirement uncovered even if another control is assigned."
  [jobs]
  (let [profile (describe!)
        known (set (keys (:controls profile)))]
    (when-not (and (vector? jobs)
                   (every? #(and (map? %) (= #{:id :controls} (set (keys %)))
                                 (qualified-keyword? (:id %))
                                 (set? (:controls %)) (seq (:controls %))
                                 (every? qualified-keyword? (:controls %))) jobs)
                   (= (count jobs) (count (set (map :id jobs)))))
      (throw (ex-info "Invalid proposed Claim job inventory."
                      {:error/type ::invalid-job-inventory})))
    (let [assigned (into #{} (mapcat :controls) jobs)
          unexpected (set/difference assigned known)
          missing (set/difference known assigned)
          missing-by-requirement
          (into {} (keep (fn [[id {:keys [controls]}]]
                           (let [absent (set/intersection controls missing)]
                             (when (seq absent) [id absent])))) (:requirements profile))]
      (assoc profile
             :status (if (and (empty? unexpected) (empty? missing))
                       :mapped-only :incomplete-job-coverage)
             :missing-controls missing :unexpected-controls unexpected
             :uncovered-requirements missing-by-requirement
             :selected-job-ids (set (map :id jobs))
             :qualification :not-performed))))
