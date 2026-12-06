(ns gesso.assurance.example.claim-candidate-evidence
  "Relate a current Claim candidate to one collected selected-profile run.
   Diagnostic only. Neither candidate preparation nor stored execution
   evidence constitutes a release credential or activation permission."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-release-build :as release-build]
            [gesso.assurance.operational-release-applicability :as applicability]))

(defn- require! [ok reason]
  (when-not ok
    (throw (ex-info "Claim candidate evidence does not correspond."
                    {:error/type ::invalid-candidate-evidence :reason reason}))))

(defn- require-original-source! [bound]
  (let [offered (get-in bound [:plan :selection :source-inventory])
        binding (:binding bound)
        app (:application-id binding)
        report (source/compare-source! (or (:entries offered) {}))
        current (dissoc report :status :missing :unexpected :mismatched)]
    (when-not (and (= :description-matched (:status report))
                   (= current offered)
                   (= (:operational-source-fingerprint binding) (:fingerprint current))
                   (= (:source-fingerprint binding)
                      (get-in current [:entries [app :application-source app]])))
      (throw (ex-info "Selected original source inventory does not correspond."
                      {:error/type ::invalid-candidate-evidence
                       :reason :original-source-inventory-mismatch
                       :source-inventory-report report})))
    ;; The full original inventory is bound by the plan and run fingerprints.
    ;; Report the comparison, not a new credential or installed coverage.
    (select-keys report [:scope :fingerprint :status :missing :unexpected
                         :mismatched :physical-coverage :authority :certificate])))

(defn- profile-blocker [summary]
  ;; Combined selection intentionally never inherits the strict Claim-only
  ;; verdict. Distinguish missing selected evidence from the independent
  ;; Operational qualification still required even on a matched basket.
  (if-let [combined (:combined-selected summary)]
    (if (= :selected-checks-passed-only (:status combined))
      :operational-release-qualification-required
      :operational-execution-blocked)
    (when-not (= :passed (:strict-status summary))
      :strict-execution-blocked)))

(defn- reconstruct-attempt! [root bound attempt]
  (let [{:keys [manifest managed-source] :as input} (:attempt-input attempt)
        reconstructed
        (if (= 2 (:version manifest))
          (do
            ;; Validate the offered locator before opening any basket. The
            ;; collector itself rechecks the actual source, report, receipts,
            ;; markers and origin, and evaluates those observations afresh.
            (managed/verify-source! (:binding bound) root manifest managed-source)
            (let [collected (run/collect! bound root (managed/basket-path root managed-source))]
              (require! (= input (:attempt-input collected)) :managed-basket-changed)
              collected))
          (run/evaluate-collected-attempt! bound root input))]
    (require! (= reconstructed attempt) :altered-collected-attempt)
    reconstructed))

(defn assess!
  "Reconstruct one trusted collected attempt and freshly prepare the
   candidate against its bound origin. Do not combine retry histories or
   accept a detached gate report. No host is started. Current observations
   are discrete; stored collection and loaded code remain trusted premises.
   Managed attempts are re-collected from the original stopped basket."
  [root bound attempt options]
  (let [{:keys [binding plan]} bound
        {:keys [path receipt]} (:artifact-binding binding)
        root (.getCanonicalPath (io/file root))
        source-evidence (require-original-source! bound)
        verify-current! #(require! (= bound (run/bind-checkout! plan (:run-id binding) root))
                                   :stale-candidate-run)]
    (require! (and path receipt) :artifact-binding-required)
    (verify-current!)
    (let [artifact-file (io/file root path)
          _ (require! (and (string? (:artifact-path options))
                          (= (.getCanonicalFile artifact-file)
                             (.getCanonicalFile (io/file (:artifact-path options)))))
                      :candidate-artifact-path-mismatch)
          issuer-before (when (get-in plan [:selection :operational-supplement])
                          (applicability/candidate-observation root binding))
          reconstructed (reconstruct-attempt! root bound attempt)
          managed-source (:managed-source reconstructed)
          retained-workspaces (when managed-source
                                (run/observe-managed-workspaces! binding managed-source))
          worker-records (when managed-source
                           (let [{:keys [manifest receipts]} (:attempt-input reconstructed)]
                             (managed/observe-worker-records! managed-source manifest receipts
                                                              (managed/basket-path root managed-source))))
          candidate (boot/prepare-candidate! (assoc options :artifact-path (str artifact-file)))
          report (:report candidate)
          gate-report (:gate-report reconstructed)
          summary (:execution-summary reconstructed)
          boundary (:collection-boundary reconstructed)
          _ (require! (and (= (:application-id binding) (:application-id report))
                           (= (:source-fingerprint binding) (:source-fingerprint report))
                           (= receipt (:receipt candidate))
                           (= (:artifact receipt) (:artifact report))
                           (= (:stamp receipt) (:browser-stamp report)))
                      :candidate-subject-mismatch)
          release-inputs (when (get-in bound [:plan :selection :operational-supplement])
                           (release-build/read-current! root binding))
          profile-blocker (profile-blocker summary)
          blockers (cond-> {}
                     (not= :selected-checks-passed-only (:status report))
                     (assoc :candidate (:status report))
                     profile-blocker
                     (assoc :profile profile-blocker)
                     (not= :rechecked (:workspace boundary))
                     (assoc :workspace :not-observed))]
      (verify-current!)
      (require! (= source-evidence (require-original-source! bound)) :original-source-inventory-mismatch)
      (cond-> {:format :gesso.assurance/claim-candidate-evidence :version 1
       :binding binding :candidate report :collection-boundary boundary
       ;; Keep the exact re-evaluated attempt for independent qualification.
       ;; Receipt and observer details are still trusted collected inputs.
       :collected-attempt reconstructed
       :retained-workspaces retained-workspaces
       :worker-records worker-records
       :source-inventory-evidence source-evidence
       :supervisor {:overall (:shard-overall reconstructed)
                    :unpublished (:shard-unpublished reconstructed)
                    :managed-source managed-source}
       :profile gate-report :execution-summary summary :blockers blockers
       :status (if (empty? blockers) :selected-checks-passed-only :blocked)
       :qualification :not-performed :release-evaluation :not-performed
       :release-authority :none :runtime-effect-permission :none
       :candidate-admission :not-issued :certificate :not-issued}
        release-inputs (assoc :release-build release-inputs)
        (and issuer-before (= issuer-before (applicability/candidate-observation root binding)))
        (assoc :issuer-source issuer-before)))))
