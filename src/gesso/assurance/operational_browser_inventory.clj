(ns gesso.assurance.operational-browser-inventory
  "Selected browser matrix observations, not proof of browser refinement."
  (:require [gesso.assurance.example.claim-browser-matrix-observation :as matrix]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.browser.build :as build]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]
            [gesso.live.optimistic.protocol :as protocol]))

(def job-id :operational-job/claim-browser)

(defn required-report []
  {:scope :selected-claim-browser-matrix
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :host :chromium :compilation :fresh-advanced
   :boundaries matrix/boundaries
   :competing-settlements :observed :explicit-refresh :observed
   :wrong-target :refused :stable-reader-shell :observed
   :selected-reader-continuity :observed :successive-refresh :observed
   :second-scoped-notice :observed
   :obsolete-target-effect :refused :retained-obsolete-response :observed
   :current-acquisition :observed :reader-progression :observed
   :pending-command :unobserved :reload-recovery :unobserved
   :full-continuity :not-established
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare!
  "Recheck the paired matrix against the freshly built and reverified receipt.
   Freshness is relative to the trusted build invocation, not receipt shape.
   Stable reader shell identity is not general focus/scroll/reload continuity."
  [built verified {:keys [passed? matched? report facts]}]
  (let [original (requirements/describe! (model/model-source))
        counts (get-in facts [:startup :counts])]
    (when-not (and (true? passed?) (true? matched?)
                   (build/receipt? built) (= built verified (get-in facts [:startup :receipt]))
                   (= :passed (:status report)) (= matrix/boundaries (:completed report))
                   (nil? (:first-missing-observation report)) (= counts (:counts report))
                   (matrix/matches? (assoc original :artifact-binding {:receipt built}) facts))
      (throw (ex-info "Selected fresh browser observation incomplete or mismatched."
                      {:error/type ::invalid-observation :report report})))
    (assoc (required-report) :artifact (:artifact built) :counts counts)))

(defn pending-required-report []
  {:scope :selected-claim-browser-pending-reload
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :host :chromium :compilation :fresh-advanced
   :held-command :observed :unchanged-server-cut :observed
   :settled-command :observed :stable-helper-shell :observed
   :settled-reload :observed :duplicate-command :not-observed
   :unresolved-command-reload :unobserved :full-continuity :not-established
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare-pending!
  "Require the separate held-command history and settled reload. The host
   assertions and captured retained transaction must agree with the browser
   command. This is not recovery of a command unresolved at reload."
  [built verified {:keys [passed? facts]}]
  (let [original (requirements/describe! (model/model-source))
        binding (assoc original :artifact-binding {:receipt built})
        {:keys [startup command pending-reload]} facts
        {:keys [before held settled stable-shell? reload http-status]} pending-reload
        target (get-in original [:requirements :claim/reader :target-id])
        initial {:target target :status "open" :helper "unassigned" :active 0 :controls 1}
        final {:target target :status "claimed" :helper "helper-1" :active 0 :controls 0}]
    (when-not (and (true? passed?) (= #{:startup :command :pending-reload} (set (keys facts)))
                   (build/receipt? built) (= built verified (:receipt startup))
                   (startup/matches? binding startup)
                   (command/browser-single-matches? binding command)
                   (= #{:before :held :settled :stable-shell? :reload :command :http-status}
                      (set (keys pending-reload)))
                   (= (:commands command) [(:command pending-reload)]) (= 200 http-status)
                   (= initial before)
                   (= #{:snapshot :posts :responses :server :stable-shell?} (set (keys held)))
                   (= (assoc initial :status "pending" :active 1)
                      (assoc (:snapshot held) :controls 1))
                   (contains? #{0 1} (get-in held [:snapshot :controls]))
                   (= 1 (:posts held)) (= 0 (:responses held))
                   (= {:unreleased? true :invocation-count 1 :history-unchanged? true
                       :requests (:before command) :assignments [] :commands []} (:server held))
                   (true? (:stable-shell? held)) (true? stable-shell?)
                   (= final settled)
                   (= {:status 200 :snapshot final :posts 1 :responses 1
                       :fresh-document? true :asset-statuses [200] :asset-matches? true} reload))
      (throw (ex-info "Selected fresh pending/reload browser observation incomplete or mismatched."
                      {:error/type ::invalid-pending-observation})))
    (assoc (pending-required-report) :artifact (:artifact built) :counts (:counts startup))))

(defn unresolved-required-report []
  {:scope :selected-claim-browser-unresolved-recovery
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :host :chromium :compilation :fresh-advanced
   :committed-response-loss :recovered :pre-delivery-loss :still-unresolved
   :original-command :preserved :fresh-execution :observed
   :duplicate-mutation :not-observed :unresolved-notice :retained-on-refusal
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn recovery-write-inventory
  "Count selected Claim domain and root document writes in the retained
   replay suffix, including transactions without a journal. Outbox worker
   maintenance is accounted separately. Unsupported payloads must fail the
   upstream selected replay acquisition."
  [inputs]
  (let [tables #{:requests :request_assignments :memberships :gesso_commands
                 :gesso_transition_evidence :gesso_initializations :gesso_publication_manifests}]
    (into []
          (keep (fn [{:keys [tx-id ops]}]
                  (let [counts (reduce (fn [counts [op target & docs]]
                                         (let [table (if (map? target) (:into target) target)]
                                           (if (and (= :put-docs op) (tables table))
                                             (update counts table (fnil + 0) (count docs))
                                             counts))) {} ops)]
                    (when (seq counts) {:tx-id tx-id :writes counts}))))
          inputs)))

(defn- recovery-cut-matches? [missing? command cut]
  (let [before {:xt/id "r1" :status :open :revision 0 :created-at "t0"
                :updated-at "t0" :request/location-id "l1"}
        after (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                    :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        binding (assoc (select-keys command [:command-id :operation :arguments])
                       :principal (identity/principal "helper-1"))
        journal (resolution/command-record binding {:outcome :request/claimed :helper "helper-1"} "t1")]
    (if missing?
      (= {:invocations [] :requests [before] :assignments [] :journals []
          :history-statuses [:observed :observed] :history-unchanged? true :rows-unchanged? true} cut)
      (let [tx (first (:transactions cut))]
        (and (integer? (:tx-id tx))
             (= {:invocations [(assoc binding :execution-id (:execution-id command)
                                      :observed-basis (:observed-basis command))]
                 :requests [after] :assignments [assignment] :journals [journal]
                 :history-statuses [:observed :observed] :history-prefix? true
                 :write-inventory [{:tx-id (:tx-id tx)
                                    :writes {:requests 1 :request_assignments 1
                                             :gesso_commands 1 :gesso_transition_evidence 1}}]
                 :transactions [{:tx-id (:tx-id tx) :committed true :journals [journal]
                                 :requests [after] :assignments [assignment]}]} cut))))))

(defn- unresolved-matches? [binding built missing? {:keys [passed? facts]}]
  (let [{:keys [startup recovery]} facts
        {:keys [command recovery-command settlement held reload final recovery-response server-before server-after]} recovery
        wire (when command (protocol/command->wire command))
        target (get-in binding [:requirements :claim/reader :target-id])
        initial {:target target :status "open" :helper "unassigned" :active 0 :controls 1}
        canonical (if missing? initial (assoc initial :status "claimed" :helper "helper-1" :controls 0))]
    (and (true? passed?) (= #{:startup :recovery} (set (keys facts)))
         (= built (:receipt startup)) (startup/matches? binding startup)
         (= #{:command :recovery-command :settlement :held :reload :final :recovery-response :server-before :server-after}
            (set (keys recovery)))
         (= :request/claim (:operation command)) (= {:request-id "r1"} (:arguments command))
         (some? (:observed-basis command))
         (identity/command-id? (:command-id command))
         (identity/execution-id? (:execution-id command))
         (identity/execution-id? (:execution-id recovery-command))
         (= (dissoc command :execution-id) (dissoc recovery-command :execution-id))
         (not= (:execution-id command) (:execution-id recovery-command))
         (= (assoc initial :status "pending" :active 1 :checkpoint wire :notice? true :posts 1 :responses 0)
            (assoc held :controls 1))
         (contains? #{0 1} (:controls held))
         (= (assoc canonical :checkpoint wire :notice? true :posts 1 :responses 0
                             :http-status 200 :fresh-document? true :asset-statuses [200] :asset-matches? true) reload)
         (= (assoc canonical :checkpoint (when missing? wire) :notice? missing? :posts 2 :responses 1) final)
         (= (if missing? {:status 403 :recovery-only "true" :body "Command request not admitted." :cache-control "no-store"}
                         {:status 200 :recovery-only "true" :body nil :cache-control nil}) recovery-response)
         (if missing? (nil? settlement)
             (and (= (:command-id recovery-command) (:command-id settlement))
                  (= (:execution-id recovery-command) (:execution-id settlement))
                  (= :already-incorporated (:resolution settlement)) (= :request/claimed (:outcome settlement))
                  (= {:status :claimed :helper "helper-1"} (get-in settlement [:authoritative :projection]))))
         (= server-before server-after)
         (recovery-cut-matches? missing? command server-before))))

(defn compare-unresolved!
  "Require independent incorporated and missing-record browser histories."
  [built verified committed missing]
  (let [binding (assoc (requirements/describe! (model/model-source)) :artifact-binding {:receipt built})]
    (when-not (and (build/receipt? built) (= built verified)
                   (unresolved-matches? binding built false committed)
                   (unresolved-matches? binding built true missing)
                   (not= (get-in committed [:facts :recovery :command :command-id])
                         (get-in missing [:facts :recovery :command :command-id])))
      (throw (ex-info "Selected unresolved browser recovery histories incomplete or mismatched."
                      {:error/type ::invalid-unresolved-observation})))
    (assoc (unresolved-required-report) :artifact (:artifact built)
           :counts (mapv #(get-in % [:facts :startup :counts]) [committed missing]))))

(defn compare-compatible!
  "Validate the same retained recovery history for a verified distinct successor.
   The caller observes exact successor asset bytes, not a historical decoder."
  [from to observed]
  (let [binding (assoc (requirements/describe! (model/model-source)) :artifact-binding {:receipt from})]
    (when-not (and (build/receipt? from) (build/receipt? to)
                   (= (:stamp from) (:stamp to)) (not= (:artifact from) (:artifact to))
                   (unresolved-matches? binding from false observed))
      (throw (ex-info "Selected compatible generation recovery did not match." {})))
    {:from (:artifact from) :to (:artifact to)
     :counts (get-in observed [:facts :startup :counts])
     :resolution :already-incorporated :retained-cut :matched}))
