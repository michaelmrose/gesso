(ns gesso.assurance.operational-inventory
  "Initial framework-owned O review inventory, independent of example jobs.
   Not an exhaustive installed census, admission or release authority."
  (:require [clojure.set :as set]
            [gesso.assurance.subject :as subject]))

(def profile-id :operational-profile/single-node-v1)

;; Historical packet references are navigation, not a gate count. Source
;; anchors identify boundaries to inspect, not qualified implementations.
(def ^:private capabilities
  {:operational/rules
   {:packets #{1 3 5} :boundary :rule-admission
    :source "gesso/assurance/rule.clj"
    :positive "Typed declared rules, presence and comparisons agree on JVM and CLJS."
    :negative "Reject unsupported readers, operators, values and ill-typed comparisons."
    :limit "Closed rule vocabulary; opaque Clojure needs explicit contracts."}
   :operational/construction
   {:packets #{11 19 30} :boundary :application-preflight
    :source "gesso/live/application_preflight.clj"
    :positive "Original operations, routes, roles and alternatives agree with assembly; transfer to Reservation."
    :negative "Reject missing operations, routes, writers or knowledge dependencies."
    :limit "Claim and Reservation are not the complete framework inventory."}
   :operational/authority
   {:packets #{10 14 15} :boundary :command-and-writer-admission
    :source "gesso/live/outbox/writer_policy.clj"
    :positive "Authorized original command reaches only its selected installed write frame."
    :negative "Refuse unauthorized principal, wrong operation and extra protected writes before effect."
    :limit "Raw provider access needs isolation or a qualified trusted deployment envelope."}
   :operational/commit-recovery
   {:packets #{12 17 27} :boundary :transaction-and-recovery
    :source "gesso/live/outbox/http_recovery.clj"
    :positive "Commit, abort, response loss, exact replay and restart preserve command and outcome identity."
    :negative "Refuse conflicting replay, duplicate mutation and disclosure after revocation."
    :limit "Selected pinned provider; no universal provider refinement."}
   :operational/browser
   {:packets #{21 22 23 24} :boundary :browser-effect-adoption
    :source "gesso/live/browser/choreo.cljs"
    :positive "Actual browser settles pending and competing commands, preserves continuity and recovers on reload."
    :negative "Reject obsolete generation, wrong target and stale effect."
    :limit "Supported HTMX/runtime; HTTP is not browser observation."}
   :operational/live
   {:packets #{26 28 29} :boundary :publication-and-acquisition
    :source "gesso/live/outbox/acquisition.clj"
    :positive "Committed mutations invalidate matching authorized interests; clients acquire current fragments."
    :negative "Reject wrong scope and stale adoption; retire interests on disconnect or revocation."
    :limit "Supported single-node SSE delivery and recovery only."}
   :operational/host
   {:packets #{8 9 31} :boundary :installed-host-activation
    :source "gesso/live/outbox/host.clj"
    :positive "Exact Biff/XTDB host starts fenced, installs matching handlers and stops cleanly."
    :negative "Refuse mismatched installation, partial startup or failed activation before public traffic."
    :limit "Pinned supported configurations; explicit deployment premises."}
   :operational/acceptance
   {:packets #{34} :boundary :installed-application-acceptance
    :source "gesso/assurance/example/reservation_assembly.clj"
    :positive "Installed representative application and shared Reservation construction exercise supported authoring."
    :negative "Missing actual behavior, adverse case or browser observation blocks acceptance."
    :limit "Not the complete HumanHelp Part VIII operational milestone."}
   :operational/release
   {:packets #{35 36 37 38 39} :boundary :release-decision
    :source "gesso/assurance/release/decision.clj"
    :positive "Current candidate, activation, compatible generations, rollback and retirement are correlated."
    :negative "Refuse incomplete gates, stale artifacts and incompatible retained command or client identities."
    :limit "Selected release envelope; diagnostics do not issue release authority."}
   :operational/execution
   {:packets #{59 61} :boundary :assurance-cli-and-supervisor
    :source "gesso/assurance/example/claim_profile_run.clj"
    :positive "Managed Ygg executes original jobs and reports scope, missing lanes and premises."
    :negative "Reject missing job, failed supervisor, mismatched checkout or unavailable mandatory observer."
    :limit "Standalone enumeration and collection are not managed execution."}
   :operational/envelope
   {:packets #{60} :boundary :operational-envelope
    :source "gesso/live/outbox/delivery.clj"
    :positive "Reproducible supported load, fault and security limits with recovery and cleanup."
    :negative "Refuse or safely recover outside declared resource and fault limits."
    :limit "Measured bounded envelope, not arbitrary load or failure schedules."}
   :operational/build
   {:packets #{62} :boundary :build-and-release-applicability
    :source "gesso/live/browser/build.clj"
    :positive "Fresh build, exact dependencies and toolchain, reproducible candidate and release inputs."
    :negative "Reject stale assets, wrong dependency basis and incomplete mandatory execution."
    :limit "Exact selected aliases and artifacts; broader classpath is not equivalent."}})

(defn describe! []
  (let [description {:profile-id profile-id :version 1 :capabilities capabilities
                     :scope :initial-supported-operational-inventory}
        identity (subject/describe-subject {:kind :application :id profile-id
                                            :interface description})]
    (assoc description :fingerprint (:fingerprint identity)
           :authority :none :certificate :not-issued :qualification :not-performed)))

(defn compare-inventory!
  "Compare proposed descriptions against the original; agreement is descriptive only."
  [proposed]
  (when-not (and (map? proposed) (every? qualified-keyword? (keys proposed)))
    (throw (ex-info "Invalid proposed Operational inventory."
                    {:error/type ::invalid-inventory})))
  (let [required (set (keys capabilities)) offered (set (keys proposed))
        missing (set/difference required offered)
        unexpected (set/difference offered required)
        mismatched (into #{} (remove #(= (get capabilities %) (get proposed %)))
                         (set/intersection required offered))]
    (assoc (describe!) :missing missing :unexpected unexpected :mismatched mismatched
           :status (if (every? empty? [missing unexpected mismatched])
                     :description-matched :incomplete-or-mismatched))))
