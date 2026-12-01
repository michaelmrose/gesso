(ns gesso.assurance.example.claim-candidate-evidence
  "Relate a current Claim candidate to one collected selected-profile run.
   Diagnostic only. Neither candidate preparation nor stored execution
   evidence constitutes a release credential or activation permission."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-managed-collection :as managed]
            [gesso.assurance.example.claim-profile-run :as run]))

(defn- require! [ok reason]
  (when-not ok
    (throw (ex-info "Claim candidate evidence does not correspond."
                    {:error/type ::invalid-candidate-evidence :reason reason}))))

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
        verify-current! #(require! (= bound (run/bind-checkout! plan (:run-id binding) root))
                                   :stale-candidate-run)]
    (require! (and path receipt) :artifact-binding-required)
    (verify-current!)
    (let [artifact-file (io/file root path)
          _ (require! (and (string? (:artifact-path options))
                          (= (.getCanonicalFile artifact-file)
                             (.getCanonicalFile (io/file (:artifact-path options)))))
                      :candidate-artifact-path-mismatch)
          reconstructed (run/evaluate-collected-attempt! bound root (:attempt-input attempt))
          _ (require! (= reconstructed attempt) :altered-collected-attempt)
          managed-source (:managed-source reconstructed)
          _ (when managed-source
              (require! (= reconstructed
                           (run/collect! bound root (managed/basket-path root managed-source)))
                        :managed-basket-changed))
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
          blockers (cond-> {}
                     (not= :selected-checks-passed-only (:status report))
                     (assoc :candidate (:status report))
                     (not= :passed (:strict-status summary))
                     (assoc :profile :strict-execution-blocked)
                     (not= :rechecked (:workspace boundary))
                     (assoc :workspace :not-observed))]
      (verify-current!)
      {:format :gesso.assurance/claim-candidate-evidence :version 1
       :binding binding :candidate report :collection-boundary boundary
       :supervisor {:overall (:shard-overall reconstructed)
                    :unpublished (:shard-unpublished reconstructed)
                    :managed-source managed-source}
       :profile gate-report :execution-summary summary :blockers blockers
       :status (if (empty? blockers) :selected-checks-passed-only :blocked)
       :qualification :not-performed :release-evaluation :not-performed
       :release-authority :none :runtime-effect-permission :none
       :candidate-admission :not-issued :certificate :not-issued})))
