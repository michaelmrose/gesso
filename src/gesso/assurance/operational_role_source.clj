(ns gesso.assurance.operational-role-source
  "Independent selected command, acquisition and recovery role-knowledge floor."
  (:require [gesso.assurance.example.claim-choreo :as claim]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source-inventory]
            [gesso.choreo.verify :as verify]
            [gesso.choreo.project :as project]))

(def duty :role-knowledge)
(def requirement {:source "gesso.choreo.verify/verify!"
                  :missing :independent-required-role-knowledge-and-recovery-inventory})
(def consumers ['gesso.assurance.example.claim-choreo/require-construction!
                'gesso.assurance.example.reservation-assembly/require-command!
                'gesso.choreo.machine/resume
                'gesso.live.browser.adapter/step])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

;; Original v3330 entry obligations, not the constructor's advertised inputs.
(def command-inputs #{:command-id :execution-id :operation :arguments :observed-basis})
(def correlation #{:command-id :execution-id})
(def provisional :gesso.live.optimistic/provisional)
(def settlement :gesso.live.optimistic/settlement)
(def resolution :gesso.live.optimistic/resolution)
(def reread #{:gesso.live.optimistic/authoritative :gesso.live.optimistic/authoritative-basis})
(def operations #{:request/claim :slot/reserve :slot/release})
(defn- state-id [n] (keyword "gesso.live.optimistic" n))

(defn- required-command [op]
  {:entry {:browser command-inputs :authority #{}}
   :derive {:op :local :role :browser :requires command-inputs :outputs #{provisional}}
   :send {:op :communicate :from :browser :to :authority :event :optimistic/command
          :via :http :required command-inputs :optional #{:scope :fact-versions} :correlation correlation}
   :execute {:op :authoritative :role :authority :operation op
             :requires command-inputs :outputs #{settlement}}
   :reply {:op :communicate :from :authority :to :browser :event :optimistic/settlement
           :via :http :required (conj correlation settlement) :correlation correlation}
   :resolve {:op :local :role :browser :requires #{provisional settlement} :outputs #{resolution}}
   :known-at-authority command-inputs
   :known-at-resolution (conj command-inputs provisional settlement)
   :roles #{:browser :authority}})

(def required-recovery
  {:entry {:browser #{provisional}}
   :await {:op :await :role :browser
           :events {(state-id "authoritative-observed") (state-id "resolve-supersession")}
           :event-contracts {(state-id "authoritative-observed")
                             {:required reread :authoritative-observation
                              {:authority :request :observation :request-list
                               :basis-key (state-id "authoritative-basis")}}}}
   :resolve {:op :local :role :browser :requires (conj reread provisional) :outputs #{resolution}}
   :authoritatively-known reread
   :policy {:commit-unknown {:operation :request/claim
                             :route {:method :post :path "/operations/request/claim" :transport :htmx}
                             :command-identity :preserve-binding :execution-identity :fresh
                             :mode-owner :trusted-server :required-mode :reconcile
                             :without-record :unresolved :plan :command}
            :authoritative-reread {:operation :request/claim :fragment :request-list
                                   :target-id "request-list-l1" :plan :supersession :effect :presentation-only}}})

(def required-acquisition
  {:claim {:fragment :request-list :topic :example/request-list :scope "l1" :target-id "request-list-l1"
           :page "/claim-observer" :fragment-route "/fragments/request-list" :stream-route "/streams/request-list"
           :acquisition-policies {:claim-capable :automatic :read-only :explicit-refresh}}
   :reservation {:roles {:browser-role :browser :authority-role :authority}
                 :publication-topic :gesso-proving-reservation :fragment :reservation-slot
                 :target-prefix "reservation-slot-" :argument-key :slot-id
                 :fragment-route "/__gesso_proving/live/fragment" :stream-route "/__gesso_proving/live/events"}})

(def required-inventory
  {:commands (into {} (map (juxt identity required-command)) operations)
   :recovery required-recovery :acquisition required-acquisition})

(defn- require! [ok reason]
  (when-not ok (throw (ex-info "Original selected role knowledge changed." {:reason reason}))))

(defn- command-cut [op graph plans]
  (let [verified (verify/verify! graph {:entry-knowledge {:browser command-inputs}})
        analysis (get-in verified [:verification :analysis])
        state #(get-in graph [:states (state-id %)])
        action #(select-keys (state %) [:op :role :operation :requires :outputs])
        message #(select-keys (state %) [:op :from :to :event :via :required :optional :correlation])]
    (require! (= plans (project/project-all verified)) [:projection op])
    {:entry (:entry-knowledge analysis)
     :derive (action "derive-provisional") :send (message "send-command")
     :execute (action "execute-authoritative") :reply (message "send-settlement")
     :resolve (action "resolve-settlement")
     :known-at-authority (get-in analysis [:definitely-known-before-state (state-id "execute-authoritative") :authority])
     :known-at-resolution (get-in analysis [:definitely-known-before-state (state-id "resolve-settlement") :browser])
     :roles (set (keys plans))}))

(defn observe-inventory! []
  (let [source (model/model-source)
        {:keys [original construction]} (claim/describe-and-derive! source)
        _ (claim/require-construction! source construction)
        reserved (reservation/describe!)
        _ (require! (= #{:slot/reserve :slot/release} (:operation-ids reserved)) :reservation-operations)
        commands (into {:request/claim (command-cut :request/claim (:command construction) (:command-plans construction))}
                       (for [op (:operation-ids reserved)
                             :let [candidate (reservation/require-command! op (reservation/derive-command! op))]]
                         [op (command-cut op (:command candidate) (:plans candidate))]))
        graph (:supersession construction)
        verified (verify/verify! graph {:entry-knowledge {:browser #{provisional}}})
        analysis (get-in verified [:verification :analysis])
        _ (require! (= (:supersession-plan construction) (project/project verified :browser)) :recovery-projection)]
    {:commands commands
     :recovery {:entry (:entry-knowledge analysis)
                :await (get-in graph [:states (state-id "await-authoritative-reread")])
                :resolve (select-keys (get-in graph [:states (state-id "resolve-supersession")]) [:op :role :requires :outputs])
                :authoritatively-known (get-in analysis [:definitely-authoritatively-known-before-state (state-id "resolve-supersession") :browser])
                :policy (get-in construction [:source :recovery])}
     :acquisition {:claim (select-keys (get-in original [:requirements :claim/reader]) (keys (:claim required-acquisition)))
                   :reservation (:surface reserved)}}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (require! (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source-inventory/describe!))
                   (= required-inventory observed)) :inventory)
    {:scope :reviewed-role-knowledge-source-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory} (set (keys report)))
       (= :reviewed-role-knowledge-source-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))))
