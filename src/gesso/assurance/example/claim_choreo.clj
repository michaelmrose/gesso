(ns gesso.assurance.example.claim-choreo
  "Derive the selected application's command and recovery construction.
   Commit uncertainty is not a protocol settlement. The recovery policy is
   an application requirement; installing its trusted executor is separate."
  (:require [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.project :as project]
            [gesso.live.optimistic.choreo :as optimistic]))

(defn- operation-name [operation suffix]
  (keyword (namespace operation) (str (name operation) suffix)))

(defn- original [{:keys [source-fingerprint] r :requirements}]
  (let [op (:claim/operation r)
        roles (:claim/roles r)
        reader (:claim/reader r)
        outcomes (group-by (comp :outcome :outcome val) (:claim/outcomes r))
        direct (merge roles {:name (operation-name op "-optimistic") :operation op})
        reread {:name (operation-name op "-supersession")
                :browser-role (:browser-role roles)
                :authority (keyword (namespace op))
                :observation (:fragment reader)}]
    {:operation op :source-fingerprint source-fingerprint
     :route (:claim/route r) :arguments (get-in r [:claim/browser-control :arguments])
     :direct-options direct :reread-options reread
     :outcomes (into {} (map (fn [[outcome entries]]
                              [outcome {:alternatives (into #{} (map key) entries)
                                        :settlements (case outcome
                                                       :request/claimed #{:confirmed :reconciled :already-incorporated}
                                                       :request/not-claimable #{:rejected})}])) outcomes)
     ;; No client mode flag and no semantic failure on uncertain commitment.
     ;; The same operation plan is used by a new correlated execution; the
     ;; trusted adapter selects :reconcile and may leave the result unresolved.
     :recovery {:commit-unknown {:operation op :route (:claim/route r)
                                 :command-identity :preserve-binding
                                 :execution-identity :fresh
                                 :mode-owner :trusted-server
                                 :required-mode :reconcile
                                 :without-record :unresolved
                                 :plan :command}
                :authoritative-reread {:operation op :fragment (:fragment reader)
                                       :target-id (:target-id reader)
                                       :plan :supersession
                                       :effect :presentation-only}}}))

(defn describe-and-derive!
  "Describe the original model once and construct its canonical role plans.
   Both products come from the same checked source, never a supplied report
   or prepared registry. Reuse is confined to this derivation."
  [model]
  (let [description (requirements/describe! model)
        {:keys [direct-options reread-options] :as source} (original description)
        command (optimistic/verified-command direct-options)
        reread (optimistic/verified-supersession reread-options)]
    {:original description
     :construction {:source source
                    :command (:choreography command)
                    :command-plans (project/project-all command)
                    :supersession (:choreography reread)
                    :supersession-plan (project/project reread (:browser-role reread-options))}}))

(defn derive!
  "Construct canonical role plans from the original model and surface.
   No prepared operation registry, test helper or installed handler is read."
  [model]
  (:construction (describe-and-derive! model)))

(defn- disposition [expected actual]
  (cond (nil? actual) :missing (= expected actual) :matched-construction :else :mismatch))

(defn- direct-cases [graph]
  (get-in graph [:states :gesso.live.optimistic/branch-resolution :cases]))

(defn- terminal-outcome [graph resolution]
  (let [state (get-in graph [:states (get (direct-cases graph) resolution)])]
    (when (= :return (:op state)) (:outcome state))))

(defn- presentation-only-reread? [graph browser]
  ;; Follow the selected path independently of the builder that also
  ;; produces the expected projection. A reread cannot settle a command.
  (let [states (:states graph)
        await-state (get states (:initial graph))
        events (:events await-state)
        resolve-state (get states (:gesso.live.optimistic/authoritative-observed events))
        branch (get states (:next resolve-state))
        terminal (get states (get-in branch [:cases :superseded]))]
    (and (= :await (:op await-state))
         (= browser (:role await-state) (:role resolve-state) (:role branch))
         (= #{:gesso.live.optimistic/authoritative-observed} (set (keys events)))
         (= :local (:op resolve-state))
         (= :gesso.live.optimistic/resolve-supersession (:action resolve-state))
         (= :branch (:op branch))
         (= :gesso.live.optimistic/resolution (:on branch))
         (= #{:superseded} (set (keys (:cases branch))))
         (= :return (:op terminal))
         (= :superseded (:outcome terminal)))))

(defn compare!
  "Recompute the expected construction from the original source. Report
   missing branches even if a smaller candidate is independently verified.
   The result carries no execution, installation, or proof authority."
  [model candidate]
  (let [expected (derive! model)
        {:keys [operation source-fingerprint outcomes recovery]} (:source expected)
        graph (:command candidate)
        branch-dispositions
        (into {} (map (fn [[outcome {:keys [settlements alternatives]}]]
                        [outcome {:alternatives alternatives
                                  :settlements (into {} (map (fn [resolution]
                                                               [resolution (disposition resolution (terminal-outcome graph resolution))])) settlements)}])) outcomes)
        products (into {} (map (fn [id] [id (disposition (get expected id) (get candidate id))]))
                       [:source :command :command-plans :supersession :supersession-plan])
        recovery-dispositions
        (into {} (map (fn [[id required]]
                        (let [policy (disposition required (get-in candidate [:source :recovery id]))
                              plan-products (case (:plan required)
                                              :command [:command :command-plans]
                                              :supersession [:supersession :supersession-plan])
                              statuses (map products plan-products)]
                          [id (cond (not= :matched-construction policy) policy
                                    (some #{:missing} statuses) :missing
                                    (not-every? #{:matched-construction} statuses) :mismatch
                                    (and (= :supersession (:plan required))
                                         (not (presentation-only-reread?
                                               (:supersession candidate)
                                               (get-in expected [:source :reread-options :browser-role]))))
                                    :mismatch
                                    :else :matched-construction)]))) recovery)
        problems (concat
                  (for [[outcome {:keys [alternatives settlements]}] branch-dispositions
                        [resolution status] settlements :when (not= :matched-construction status)]
                    {:requirement :claim/outcomes :outcome outcome :alternatives alternatives
                     :branch resolution :status status})
                  (for [[branch status] recovery-dispositions :when (not= :matched-construction status)]
                    {:requirement :claim/recovery :branch branch :status status})
                  (for [[product status] products :when (not= :matched-construction status)]
                    {:requirement :claim/choreography :product product :status status}))]
    {:operation operation :source-fingerprint source-fingerprint
     :outcomes branch-dispositions :recovery recovery-dispositions :products products
     :blockers (mapv #(assoc % :operation operation) problems)
     :status :diagnostic-only :authority :none :certificate :not-issued}))

(defn require-construction!
  "Fail on a missing or changed selected construction, not on unobserved
   host evidence. This is not application startup or profile admission."
  [model candidate]
  (let [report (compare! model candidate)]
    (when (seq (:blockers report))
      (throw (ex-info "Claim choreography does not cover the original operation."
                      {:error/type ::incomplete-construction :report report})))
    report))
