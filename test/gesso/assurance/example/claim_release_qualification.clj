(ns gesso.assurance.example.claim-release-qualification
  "Selected historical four-phase diagnostic of the real Claim fixture.
   Completed-attempt observations, never live owner capabilities."
  (:require [clojure.test :as t]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-startup-observation :as startup]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.release.decision :as decision]
            [gesso.choreo.identity :as identity]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.model.command-resolution :as resolution]))

;; Fixed selected release inventory, independent of returned observations.
;; This does not replace the complete original Claim requirement inventory.
(def ^:private specs
  {:candidate [[:release-check/candidate :positive :structural :release-requirement/candidate nil]]
   :installation [[:release-check/installation :positive :physical :release-requirement/installation nil]]
   :activation [[:release-check/activation :positive :runtime :release-requirement/activation nil]]
   :completion [[:release-check/claim :positive :physical :release-requirement/completion nil]
                [:release-check/refusal :negative :physical :release-requirement/completion :boundary/http-admission]]})
(def ^:private cases [:valid :miswired :broken-artifact])
(def ^:private premise :premise/trusted-local-claim-fixture)
(defn- gates []
  (into {} (for [[phase rows] specs]
             [phase (mapv (fn [[id kind class requirement boundary]]
                            {:id id :requirement requirement :kind kind :class class
                             :mechanism :mechanism/claim-physical-observer :mechanism-version "fixture-v1"
                             :scope :scope/selected-historical-claim :allowed-premises #{premise}
                             :expected-boundary boundary}) rows)])))
(defn- inventory []
  {:capabilities #{:capability/selected-claim-release}
   :requirements (into #{} (map #(nth % 3)) (mapcat val specs))
   :gates (into #{} (map first) (mapcat val specs))})
(defn- original [] (requirements/describe! (model/model-source)))
(defn- receipt! [path]
  (build/verify-generated-artifact!
   (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path))
(defn freeze! [path]
  (let [source (original) receipt (receipt! path)
        run-id (str (java.util.UUID/randomUUID))
        intents (into {} (for [case cases]
                           [case {:claim-id (keyword "selected-claim-release" (name case))
                                  :application-id (:application-id source)
                                  :milestone :milestone/single-node :profile-id :profile/selected-historical-claim
                                  :capabilities (:capabilities (inventory))
                                  :requirements (zipmap (:requirements (inventory)) (repeat :capability/selected-claim-release))
                                  :subjects (into {} (for [phase decision/phases]
                                                       [phase (str run-id "/" (name case) "/" (name phase))]))
                                  :gates (gates)}]))]
    {:source source :receipt receipt :run-id run-id :intents intents
     :evaluators (into {} (map (fn [[case intent]] [case (decision/freeze-intent! intent)])) intents)}))

(defn observe! [frozen path]
  (when-not (= (:receipt frozen) (receipt! path))
    (throw (ex-info "Candidate changed before observation" {})))
  (let [counts (ref t/*initial-report-counters*) startup (atom []) release (atom [])]
    (binding [t/*report-counters* counts
              recovery/*source-owned-claim-artifact* path
              recovery/*source-owned-claim-qualification-events* startup
              recovery/*source-owned-claim-release-events* release]
      (t/test-vars [#'recovery/source-owned-claim-startup-with-recorded-artifact]))
    {:run-id (:run-id frozen) :counts @counts :events (into @startup @release)}))

(defn- unique-event [events case boundary]
  (let [matches (filter #(= [case boundary] ((juxt :case :boundary) %)) events)]
    (when (= 1 (count matches)) (first matches))))

(defn- candidate-status [source artifact event]
  (let [r (:report event)]
    (cond
      (not= (:source-fingerprint source) (:source-fingerprint r)) :missing
      (not= (:requirements source) (:original-requirements r)) :failed
      (and (= :blocked (:status r)) (= :stale (get-in r [:requirements :candidate/browser-artifact]))
           (= :generated-artifact-content-mismatch (:reason event)) (zero? (:provider-starts event -1))) :stale
      (and (= :selected-checks-passed-only (:status r)) (= artifact (:artifact r))
           (= #{:candidate/original-source :candidate/current-induction
                :candidate/browser-artifact :candidate/application-assembly} (set (keys (:requirements r))))
           (every? #{:checked} (vals (:requirements r)))
           (seq (get-in r [:conditional-induction :original-open-obligations]))) :passed
      :else :failed)))

(defn- installation-status [source artifact pre install refused]
  (let [r (:report install) root (:initialization-root r)]
    (cond
      (and (= :after-pre-acquisition-check (:fault-injection pre) (:fault-injection refused))
           (= false (get-in pre [:probe :expected-marker]))
           (= :initializer-not-observed (:reason refused)) (= 503 (:ring-status refused))
           (true? (:listener-drained? refused)) (true? (:live-closed? refused))
           (= :stopped (:worker-status refused))) :failed
      (and (= :none (:fault-injection pre))
           (= (:source-fingerprint source) (:source-fingerprint pre) (:source-fingerprint r))
           (= artifact (:candidate-artifact pre) (:artifact r))
           (= (:expected-source-id pre) (:actual-source-id pre) (:source-id r) (:source-id root))
           (true? (get-in pre [:probe :expected-marker]))
           (= :matched-installed-delegate-and-listener (:handler r))
           (= :matched-current-owned-generation (:writer r))
           (= :matched-durable-manifest (:publication r))
           (= :matched (:manifest-envelope root) (:initialization-envelope root))) :passed
      :else :incomplete)))

(defn- activation-status [source artifact pre served]
  (if (and (= (:source-fingerprint source) (:source-fingerprint served))
           (= {:ring-get 503 :ring-post 503 :http-get 503 :http-runtime 503
               :actual-marker true :expected-marker true} (:probe pre))
           (= :checked-before-request-admission (:activation served))
           (= [200 200 200] (:http-statuses served))
           (pos-int? (:worker-cycles served))
           (startup/served-assets-match? artifact (:assets served))) :passed :incomplete))

(defn- commit-status [source {:keys [command settlement request-before requests assignments commands invocations http-status]}]
  (if (and (= 200 http-status) (= (get-in source [:requirements :claim/operation]) (:operation command))
           (= (get-in source [:requirements :claim/browser-control :arguments]) (:arguments command))
           (= :confirmed (:resolution settlement)) (= :request/claimed (:outcome settlement))
           (= (:command-id command) (:command-id settlement)) (= (:execution-id command) (:execution-id settlement))
           (= {:status :claimed :helper "helper-1"} (get-in settlement [:authoritative :projection]))
           (= :open (:status request-before))
           (= [(assoc request-before :status :claimed :revision 1 :updated-at "t1")] requests)
           (= [{:xt/id "primary-r1" :request-id "r1" :helper "helper-1" :revision 0
                :created-at "t1" :updated-at "t1" :request/location-id "l1"}] assignments)
           (= [(resolution/command-record
                (resolution/require-binding (assoc (select-keys command [:command-id :operation :arguments])
                                                   :principal (identity/principal "helper-1")))
                {:outcome :request/claimed :helper "helper-1"} "t1")] commands)
           (= 1 (count invocations))
           (= (:command-id command) (:command-id (first invocations)))) :passed :incomplete))

(defn- refusal-status [{:keys [http-status before after calls-before calls-after]}]
  (if (and (= 403 http-status) (= before after)
           (= #{:requests :request_assignments :gesso_commands :gesso_transition_evidence} (set (keys before)))
           (= [] calls-before calls-after)
           (seq (:requests before)) (every? empty? (map before [:request_assignments :gesso_commands :gesso_transition_evidence])))
    :passed :incomplete))

(defn evaluate!
  "Evaluate trusted historical observations, not the now-retired host.
   Phase IDs name the attempt, not live resources. No authentication."
  [{:keys [source receipt run-id intents evaluators]} {:keys [counts events] :as observation}]
  (when-not (= run-id (:run-id observation))
    (throw (ex-info "Crossed observation run" {})))
  (let [artifact (:artifact receipt)
        counts-ok? (and (pos? (:test counts 0)) (pos? (:pass counts 0))
                        (zero? (+ (:fail counts 0) (:error counts 0))))
        reports (into {}
                      (for [case cases
                            :let [event #(unique-event events case %)
                                  intent (get intents case)
                                  pre (event :pre-traffic-check)
                                  status {:release-check/candidate (candidate-status source artifact (event :candidate))
                                          :release-check/installation (installation-status source artifact pre (event :installation) (event :startup-refusal))
                                          :release-check/activation (activation-status source artifact pre (event :served-assets))
                                          :release-check/claim (commit-status source (event :operation-commit))
                                          :release-check/refusal (refusal-status (event :operation-refusal))}]]
                        [case ((get evaluators case)
                               {:intent intent
                                :discover! #(when (= source (original)) (inventory))
                                :subject! (fn [phase] {:phase phase :claim-id (:claim-id intent)
                                                       :subject-id (get-in intent [:subjects phase])})
                                :run-gate! (fn [{:keys [claim-id phase gate subject]}]
                                             (let [s (if counts-ok? (get status (:id gate) :missing) :failed)]
                                               (if (= :passed s)
                                                 {:status :passed :claim-id claim-id :phase phase :gate-id (:id gate)
                                                  :requirement-id (:requirement gate) :subject-id (:subject-id subject)
                                                  :mechanism (:mechanism gate) :mechanism-version (:mechanism-version gate)
                                                  :scope (:scope gate) :evidence-id (str run-id "/" (name case) "/" (name (:id gate)))
                                                  :premises #{premise} :observed-boundary (:expected-boundary gate)
                                                  :forbidden-effects (when (= :negative (:kind gate)) :absent)}
                                                 {:status s})))})]))]
    {:scope :selected-historical-claim :run-id run-id :source source :receipt receipt
     :observation observation :cases reports
     :application-qualification :incomplete :authority :none :certificate :not-issued}))

(defn qualify! [path]
  (let [frozen (freeze! path)] (evaluate! frozen (observe! frozen path))))
