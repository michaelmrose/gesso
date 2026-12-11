(ns gesso.assurance.operational-review
  "Independent reviewed floor for Profile O, not an exhaustive census or a
   release credential. Never derive this floor from the routes being reviewed."
  (:require [clojure.set :as set]
            [gesso.assurance.subject :as subject]))

;; Original O intent and the v2319 O+Q crosswalk (see single-node-projected-work.md).
(def capabilities
  {:operational/rules [#{1 3 5} :rule-admission 'gesso.assurance.rule/check-rule!]
   :operational/construction [#{11 19 30} :application-preflight 'gesso.live.application-preflight/check-application-assembly]
   :operational/authority [#{10 14 15} :command-and-writer-admission 'gesso.live.outbox.writer-policy/build-policy!]
   :operational/commit-recovery [#{12 17 27} :transaction-and-recovery 'gesso.live.outbox.http-recovery/prepare!]
   :operational/browser [#{21 22 23 24} :browser-effect-adoption 'gesso.live.browser.choreo/start-plan!]
   :operational/live [#{26 28 29} :publication-and-acquisition 'gesso.live.outbox.acquisition/acquire-pending!]
   :operational/host [#{8 9 31} :installed-host-activation 'gesso.live.outbox.host/start!]
   :operational/acceptance [#{34} :installed-application-acceptance 'gesso.assurance.example.reservation-assembly/prepare!]
   :operational/release [#{35 36 37 38 39} :release-decision 'gesso.assurance.release.decision/assess!]
   :operational/execution [#{59 61} :assurance-cli-and-supervisor 'gesso.assurance.example.claim-profile-run/managed-inventory!]
   :operational/envelope [#{60} :operational-envelope 'gesso.live.outbox.delivery/dispatch-acquired!]
   :operational/build [#{62} :build-and-release-applicability 'gesso.live.browser.build/build-application-artifact!]})

;; Reviewed original v3528 framework inventory, including source locations,
;; positive/negative histories and limits, not merely the packet partition.
(def ^:private reviewed-inventory-fingerprint
  "sha256:500bbc458e00d2b71c823a34f8e4005ea4294fb81312a353b51019022f1bd355")

(defn- original-inventory? [inventory]
  (try
    (= reviewed-inventory-fingerprint (:fingerprint inventory)
       (:fingerprint (subject/describe-subject
                      {:kind :application :id :operational-profile/single-node-v1
                       :interface (select-keys inventory [:profile-id :version :capabilities :scope])})))
    (catch Exception _ false)))

;; Actual selected entry routes and control ownership, reviewed separately
;; from the scheduler. Artifact placeholder stays symbolic at this boundary.
(def strict-routes
  {:claim-job/requirements [:jvm 'gesso.assurance.example.claim-requirements-test :test-namespace #{:claim-control/original-assembly :claim-control/missing-operation}]
   :claim-job/subject-admission [:jvm 'gesso.assurance.example.shared-admission-boundary-test :test-namespace #{:claim-control/current-subject :claim-control/crossed-handle}]
   :claim-job/physical [:jvm 'gesso.live.outbox.claim-physical-test :test-namespace #{:claim-control/authorized-command :claim-control/reader-write :claim-control/wrong-scope}]
   :claim-job/commands [:jvm 'gesso.assurance.reference-mapped-host-claim-command-test :test-namespace #{:claim-control/winning-claim :claim-control/losing-claim :claim-control/response-loss-recovery}]
   :claim-job/conflicting-replay [:jvm 'gesso.assurance.reference-mapped-host-command-transport-test :test-namespace #{:claim-control/conflicting-replay}]
   :claim-job/static [:typed 'gesso.assurance.example.claim-static-check :main #{:claim-control/typed-source :claim-control/typed-invalid-source}]
   :claim-job/bounded [:formal 'gesso.assurance.example.claim-bounded-recife-test :test-namespace #{:claim-control/bounded-original :claim-control/mutated-guard}]
   :claim-job/aleph [:aleph 'gesso.assurance.example.claim-aleph-check :main #{:claim-control/aleph-delivery}]
   :claim-job/browser-matrix [:chromium 'gesso.assurance.example.claim-browser-observation :main #{:claim-control/strict-browser-settlement :claim-control/explicit-refresh :claim-control/wrong-target}]
   :claim-job/browser-framework [:chromium 'gesso.live.browser.chromium-integration :task #{}]
   :claim-job/startup [:jvm 'gesso.assurance.example.claim-qualification :main #{:claim-control/current-installation :claim-control/wrong-initializer}]})

(def negative-boundaries
  {:claim-control/missing-operation :boundary/application-preflight
   :claim-control/crossed-handle :boundary/subject-admission
   :claim-control/reader-write :boundary/http-admission
   :claim-control/losing-claim :boundary/transaction
   :claim-control/conflicting-replay :boundary/command-admission
   :claim-control/wrong-scope :boundary/live-acquisition
   :claim-control/wrong-target :boundary/browser-adoption
   :claim-control/typed-invalid-source :boundary/static-checker
   :claim-control/mutated-guard :boundary/model-checker
   :claim-control/wrong-initializer :boundary/pre-traffic-check})

(def supplement-routes
  {:operational-job/claim-orders [:jvm "gesso.assurance.operational-replay-inventory-test" :test-namespace #{:helper-1 :helper-2}]
   :operational-job/claim-acquisition [:jvm "gesso.assurance.operational-acquisition-inventory-test" :test-namespace #{:reader :reconnect :interrupted-publication}]
   :operational-job/reservation-installed [:jvm "gesso.assurance.example.reservation-installed-test" :test-namespace #{:lifecycle}]
   :operational-job/writer-isolation-lifecycle [:jvm "gesso.assurance.reference-mapped-host-lifecycle-test" :test-namespace #{:lifecycle}]
   :operational-job/claim-recovery [:jvm "gesso.assurance.operational-recovery-inventory-test" :test-namespace #{:recovery :concurrent-recovery}]
   :operational-job/portable-rules [:node "gesso.assurance.operational-portable-rule-job" :main #{:portable :build-inputs}]
   :operational-job/claim-browser [:chromium "gesso.assurance.operational-claim-browser-job" :main #{:browser :pending-reload :unresolved-reload :reservation-browser :build-inputs}]})

;; Evidence relevance is itself part of the independent floor. Do not derive
;; these edges from the offered capability inventory, or a coordinated change
;; could classify an unrelated observation as current evidence for a packet.
(def ^:private capability-jobs
  {:operational/rules #{:operational-job/portable-rules}
   :operational/construction #{:operational-job/claim-orders :operational-job/reservation-installed}
   :operational/authority #{:operational-job/claim-orders :operational-job/claim-acquisition
                            :operational-job/reservation-installed :operational-job/writer-isolation-lifecycle}
   :operational/commit-recovery #{:operational-job/claim-orders :operational-job/claim-recovery}
   :operational/browser #{:operational-job/claim-browser}
   :operational/live #{:operational-job/claim-acquisition :operational-job/reservation-installed}
   :operational/host #{:operational-job/claim-orders :operational-job/reservation-installed
                       :operational-job/writer-isolation-lifecycle}
   :operational/acceptance #{:operational-job/claim-orders :operational-job/claim-acquisition
                             :operational-job/reservation-installed :operational-job/writer-isolation-lifecycle
                             :operational-job/claim-recovery :operational-job/claim-browser}
   :operational/release #{}
   :operational/execution #{}
   :operational/envelope #{}
   :operational/build #{:operational-job/claim-browser :operational-job/portable-rules}})

;; Independently reviewed nested floor for v3271's required Reservation job.
;; The outer :lifecycle role alone cannot distinguish a reduced declaration.
;; Preserve the original negative controls and the diagnostic-only limits.
(def ^:private reservation-job :operational-job/reservation-installed)

(def ^:private reservation-lifecycle-floor
  (let [ops #{:slot/reserve :slot/release}
        writers (conj ops :initializer/bootstrap)
        routes #{[:example/reservation :fragment-route :reservation-slot]
                 [:example/reservation :stream-route :reservation-slot]}
        common {:authority :none :certificate :not-issued
                :generation-correspondence :not-established
                :physical-refinement :not-established
                :observer-premise :trusted-same-host-sample}
        restart {:cut {:status :observed :domain-matched-count 3 :worker-matched-count 4
                       :schema-matched? true :manifest-matched? true :matched-count 9 :unexplained-count 0
                       :complete-writer-coverage :not-established :authority :none}
                 :raw-bypass {:unexplained-count 1 :original-matches-preserved? true}
                 :activation {:reason :raw-provider-exclusion-not-established
                              :premises :current-release-premises-matched :open-count 5
                              :http-status 503 :worker-cycles 0 :history-preserved? true
                              :authority :none}
                 :successor {:distinct-generation? true :http-status 200 :resolution :confirmed
                             :retained-intents-preserved? true :intent-count 3
                             :predecessor-captures-excluded? true}}]
    {:writer (merge common {:scope :selected-reservation-retained-writer-inventory-v2
                            :required-writers writers :observed-writers writers
                            :missing-writers #{} :unmatched-sample-indices #{}
                            :retained-snapshot :observed :unmatched-version-times 0
                            :unmatched-version-rows 0 :missing-version-rows 0
                            :complete-writer-coverage :not-established})
     :acquisition (merge common {:scope :selected-reservation-acquisition-observation-comparison
                                 :required-operations ops :observed-publications ops
                                 :observed-fragment-operations ops :missing-publications #{}
                                 :missing-fragment-operations #{} :required-dispatch routes
                                 :observed-dispatch routes :observed-denials routes
                                 :unobserved-dispatch #{} :unobserved-denials #{}
                                 :browser-adoption :not-observed})
     :unmediated-controls {:same-transaction-unmatched-rows 1 :outside-unmatched-rows 2}
     :owned {:generation :matched-selected-current :adapter-refusal :submission-policy-refused
             :provider-api-calls 0 :frontier-unchanged? true :acknowledged 2
             :retired :owned-submission-retired}
     :restart restart
     :provisioned (assoc restart :custody {:status :matched-local-store-owner
                                           :initialization :not-established
                                           :continuous-isolation :not-established :authority :none
                                           :native-observations :substituted}
                                        :lifetime {:provisioning-and-manifest-preserved? true
                                                   :generation-transition-matched? true
                                                   :current-owner-observations? true
                                                   :retained-substitution
                                                   (zipmap [:log :storage]
                                                           (repeat {:distinct-directory? true
                                                                    :reason :local-custody-directory-identity-mismatch
                                                                    :provider-starts 0 :rollback :drained}))})}))

(defn- contains-floor? [required offered]
  (if (map? required)
    (and (map? offered)
         (every? (fn [[k v]] (and (contains? offered k) (contains-floor? v (get offered k)))) required))
    (= required offered)))

(defn- reservation-floor-matches? [supplemental row]
  (let [lifecycle (get-in row [:reports :lifecycle])
        fingerprint (:reservation-source-fingerprint supplemental)]
    (and (string? fingerprint) (seq fingerprint)
         (contains-floor? reservation-lifecycle-floor lifecycle)
         (= fingerprint (get-in lifecycle [:writer :source-fingerprint])
                        (get-in lifecycle [:acquisition :source-fingerprint])))))

(defn- strict-command [id [lane ns entry]]
  (case entry
    ;; Independently require the reviewed Recife scratch workaround. Do not
    ;; derive this command from the offered scheduler row.
    :test-namespace (if (= :formal lane)
                      ["clojure" "-J-Djava.io.tmpdir=/tmp" "-M:test:formal" "-n" (str ns)]
                      ["clojure" "-M:test" "-n" (str ns)])
    :task ["bb" "test:browser:integration"]
    :main (case id
            :claim-job/static ["clojure" "-M:typed" "-m" (str ns)]
            :claim-job/aleph ["clojure" "-M:aleph-integration" "-m" (str ns)]
            :claim-job/browser-matrix ["clojure" "-M:outbox-browser" "-m" (str ns) :claim-artifact-path "matrix"]
            :claim-job/startup ["clojure" "-M:outbox-browser" "-m" (str ns) :claim-artifact-path])))

(defn- supplement-command [id [_ ns entry]]
  (case entry
    :test-namespace ["clojure" "-M:test" "-n" ns]
    :main ["clojure" (case id :operational-job/portable-rules "-M:dev:portable-rule-job"
                          :operational-job/claim-browser "-M:dev:outbox-browser") "-m" ns]))

(defn- difference [required offered matches?]
  (let [r (set (keys required)) o (set (keys offered))]
    {:missing (set/difference r o) :unexpected (set/difference o r)
     :mismatched (into #{} (remove #(matches? % (required %) (offered %))) (set/intersection r o))}))

(defn review!
  "Compare full original descriptions, never a requested subset. A matching
   floor retains open capability duties; it is not execution evidence."
  [profile strict operational supplemental]
  (let [controls (into #{} (mapcat #(nth % 3)) (vals strict-routes))
        strict-by-id (into {} (map (juxt :id identity)) strict)
        diffs {:capabilities (difference capabilities (:capabilities operational)
                               (fn [_ [packets boundary _] row]
                                 (and (= packets (:packets row)) (= boundary (:boundary row))
                                      (every? #(and (string? %) (seq %)) ((juxt :positive :negative :limit) row)))))
               :capability-jobs (difference capability-jobs (:capability-inventory supplemental)
                                   (fn [_ expected row] (= expected (:jobs row))))
               :controls (difference (zipmap controls (repeat true)) (:controls profile)
                           (fn [id _ row]
                             (if-let [boundary (negative-boundaries id)]
                               (and (= :negative (:kind row)) (= boundary (:expected-boundary row)))
                               (and (= :positive (:kind row)) (nil? (:expected-boundary row))))))
               :strict (difference strict-routes strict-by-id
                         (fn [id expected row]
                           (and (= expected ((juxt :lane :namespace :entry :controls) row))
                                (= (strict-command id expected) (:command row))
                                (= (contains? #{:claim-job/browser-matrix :claim-job/startup} id)
                                   (true? (:artifact-required? row)))
                                (= (if (= :claim-job/browser-framework id) #{:claim-control/wrong-target} #{})
                                   (:supporting-controls row)))))
               :supplement (difference supplement-routes (:jobs supplemental)
                             (fn [id expected row]
                               (and (= expected [(:lane row) (:namespace row) (get row :entry :test-namespace)
                                                 (set (keys (:reports row)))])
                                    (or (not= reservation-job id)
                                        (reservation-floor-matches? supplemental row))
                                    (= (supplement-command id expected)
                                       (if (= :main (nth expected 2)) (:command row)
                                         (get row :command (supplement-command id expected)))))))}
        crosswalk-current? (and (every? empty? (vals (:capability-jobs diffs)))
                                (= (set (keys capabilities)) (set (keys (:capability-inventory supplemental))))
                                (every? (fn [[id row]]
                                          (and (= (get-in operational [:capabilities id]) (:original row))
                                               (set? (:remaining row)) (seq (:remaining row))))
                                        (:capability-inventory supplemental)))
        inventory-current? (and (original-inventory? operational)
                                (= (:fingerprint operational) (:operational-fingerprint supplemental)))
        matched? (and inventory-current? crosswalk-current? (= (count strict) (count strict-by-id))
                      (= (set (keys capabilities)) (:required-capabilities supplemental))
                      (every? empty? (mapcat vals (vals diffs))))]
    {:status (if matched? :reviewed-floor-matched :blocked)
     :differences diffs :inventory-current? (boolean inventory-current?) :crosswalk-current? (boolean crosswalk-current?)
     :duplicate-strict-jobs? (not= (count strict) (count strict-by-id))
     :required-capabilities (set (keys capabilities)) :required-controls controls
     :required-capability-jobs capability-jobs
     :required-strict-jobs (set (keys strict-routes)) :required-supplement-jobs (set (keys supplement-routes))
     :unqualified-capabilities (set (keys capabilities)) :authority :none :qualification :not-performed}))

(defn require-original! [profile strict operational supplemental]
  (let [report (review! profile strict operational supplemental)]
    (when-not (= :reviewed-floor-matched (:status report))
      (throw (ex-info "Operational reviewed requirement floor does not match."
                      {:error/type ::inventory-drift :report report})))
    report))

;; The selected release probe is not the full Operational release contract.
;; Its five original gates still must not disappear through intent rebuilding.
(def release-gates
  {:candidate [[:release-check/current-profile-candidate :release-requirement/candidate :positive :qualification nil]]
   :installation [[:release-check/installed-correspondence :release-requirement/installation :positive :physical nil]]
   :activation [[:release-check/activated-boundary :release-requirement/activation :positive :runtime nil]]
   :completion [[:release-check/required-behavior :release-requirement/completion :positive :product nil]
                [:release-check/forbidden-effect-refusal :release-requirement/completion :negative :physical :boundary/http-admission]]})

(defn require-release! [specifications]
  (when-not (= release-gates specifications)
    (throw (ex-info "Selected release gate floor does not match."
                    {:error/type ::inventory-drift
                     :required release-gates :offered specifications})))
  specifications)
