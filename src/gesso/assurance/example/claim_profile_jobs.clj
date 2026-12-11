(ns gesso.assurance.example.claim-profile-jobs
  "Selected job routes, not execution receipts or qualification. Supporting
   framework fixtures cannot fill missing original Claim observations."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.subject :as subject]))

(defn- job [id lane namespace controls & [options]]
  (let [{:keys [entry artifact-required? mode task] :as row}
        (merge {:id id :lane lane :namespace namespace :entry :test-namespace
                :controls controls :supporting-controls #{}}
               options)
        command (case entry
                  :test-namespace (into (if (= :formal lane)
                                          ;; Recife 0.22.0 splits the absolute temporary file
                                          ;; path at its first dot. Shard's .ygg worker path
                                          ;; otherwise truncates to the read-only origin.
                                          ;; The managed sandbox already mounts private /tmp.
                                          ["clojure" "-J-Djava.io.tmpdir=/tmp" "-M:test:formal"]
                                          ["clojure" "-M:test"])
                                        ["-n" (str namespace)])
                  :main (cond-> ["clojure" (case lane :typed "-M:typed" :aleph "-M:aleph-integration"
                                                "-M:outbox-browser") "-m" (str namespace)]
                          artifact-required? (conj :claim-artifact-path)
                          mode (conj mode))
                  :task ["bb" task])]
    (assoc row :command command)))

(defn jobs []
  [(job :claim-job/requirements :jvm 'gesso.assurance.example.claim-requirements-test
        #{:claim-control/original-assembly :claim-control/missing-operation})
   (job :claim-job/subject-admission :jvm 'gesso.assurance.example.shared-admission-boundary-test
        #{:claim-control/current-subject :claim-control/crossed-handle})
   (job :claim-job/physical :jvm 'gesso.live.outbox.claim-physical-test
        #{:claim-control/authorized-command :claim-control/reader-write :claim-control/wrong-scope}
        {:scope :claim-physical-fixture})
   (job :claim-job/commands :jvm 'gesso.assurance.reference-mapped-host-claim-command-test
        #{:claim-control/winning-claim :claim-control/losing-claim :claim-control/response-loss-recovery})
   (job :claim-job/conflicting-replay :jvm 'gesso.assurance.reference-mapped-host-command-transport-test
        #{:claim-control/conflicting-replay})
   (job :claim-job/static :typed 'gesso.assurance.example.claim-static-check
        #{:claim-control/typed-source :claim-control/typed-invalid-source}
        {:entry :main :scope :claim-and-shared-source-boundary})
   (job :claim-job/bounded :formal 'gesso.assurance.example.claim-bounded-recife-test
        #{:claim-control/bounded-original :claim-control/mutated-guard})
   (job :claim-job/aleph :aleph 'gesso.assurance.example.claim-aleph-check
        #{:claim-control/aleph-delivery}
        {:entry :main :scope :claim-and-framework-http1})
   (job :claim-job/browser-matrix :chromium 'gesso.assurance.example.claim-browser-observation
        #{:claim-control/strict-browser-settlement :claim-control/explicit-refresh :claim-control/wrong-target}
        {:entry :main :artifact-required? true :mode "matrix"})
   (job :claim-job/browser-framework :chromium 'gesso.live.browser.chromium-integration #{}
        {:entry :task :task "test:browser:integration" :scope :framework-only
         :supporting-controls #{:claim-control/wrong-target}})
   (job :claim-job/startup :jvm 'gesso.assurance.example.claim-qualification
        #{:claim-control/current-installation :claim-control/wrong-initializer}
        {:entry :main :artifact-required? true})])

;; Independent strict job inventory, including the support-only job.
(def required-job-ids
  #{:claim-job/requirements :claim-job/subject-admission :claim-job/physical
    :claim-job/commands :claim-job/conflicting-replay :claim-job/static
    :claim-job/bounded :claim-job/aleph :claim-job/browser-matrix
    :claim-job/browser-framework :claim-job/startup})

(defn inventory-fingerprint
  "Bind the independent job disposition inventory, not its execution results."
  [rows]
  (:fingerprint
   (subject/describe-subject
    {:kind :application :id profile/profile-id
     :interface (into {} (map (fn [row] [(:id row) (select-keys row [:lane :controls :supporting-controls])])) rows)})))

(def required-lanes #{:jvm :typed :formal :aleph :chromium})

(defn selection!
  "Describe selected job routes and caller-reported observer availability.
   No probe, execution or authority is implied by :available. An omitted
   observer is unobserved, not available; unsupported controls stay missing."
  [selected-ids observers]
  (let [inventory (jobs) known (set (map :id inventory))]
    (when-not (and (= required-job-ids known) (= (count inventory) (count known)))
      (throw (ex-info "Claim strict job inventory drift."
                      {:error/type ::invalid-inventory
                       :missing (set/difference required-job-ids known)
                       :unexpected (set/difference known required-job-ids)})))
    (when-not (and (set? selected-ids) (set/subset? selected-ids known)
                   (map? observers) (set/subset? (set (keys observers)) required-lanes)
                   (every? (fn [[_ {:keys [status reason] :as row}]]
                             (and (map? row) (set/subset? (set (keys row)) #{:status :reason})
                                  (contains? #{:available :unavailable :unobserved} status)
                                  (or (not= :unavailable status) (and (string? reason) (seq reason)))))
                           observers))
      (throw (ex-info "Invalid Claim job selection or observer report."
                      {:error/type ::invalid-selection})))
    (let [selected (filterv #(contains? selected-ids (:id %)) inventory)
          mapped (filterv (comp seq :controls) selected)
          report (profile/job-coverage! (mapv #(select-keys % [:id :controls]) mapped))
          lanes (into #{} (map :lane) selected)
          lane-report (into {} (map (fn [lane] [lane (get observers lane {:status :unobserved})])) required-lanes)
          blocked (into {} (remove (fn [[_ row]] (= :available (:status row)))) lane-report)]
      (assoc report :jobs selected :selected-job-ids selected-ids
             :required-job-ids required-job-ids
             :missing-job-ids (set/difference required-job-ids selected-ids)
             :missing-lanes (set/difference required-lanes lanes)
             :observers lane-report :blocked-observers blocked
             :supporting-controls (into #{} (mapcat :supporting-controls) selected)
             :selection-status (if (and (empty? (:missing-controls report))
                                        (= required-job-ids selected-ids)
                                        (= required-lanes lanes) (empty? blocked))
                                 :ready-to-dispatch :incomplete-selection)))))
