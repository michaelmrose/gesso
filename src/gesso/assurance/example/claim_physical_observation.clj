(ns gesso.assurance.example.claim-physical-observation
  "Selected HTTP authorization evidence from the two-helper physical fixture.
   A trusted observer reports job-time facts, not production authentication."
  (:require [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]))

(def control-ids [:claim-control/authorized-command :claim-control/reader-write
                  :claim-control/wrong-scope])

(defn matches? [binding facts]
  (let [original (requirements/describe! (model/model-source))
        required (:requirements original)
        route (:claim/route required)
        reader (:claim/reader required)
        reader-id (get-in required [:claim/access :reader])
        helpers (get-in required [:claim/access :helpers])
        authenticated (fn [principal] {:status :authenticated :principal-id principal})
        {:keys [construction command reader-write wrong-scope]} facts
        helper (:helper command)
        id (:command-id command)
        expected-id ({"helper-1" "claim-a" "helper-2" "claim-b"} helper)
        zero-effects {:constructors 0 :submissions 0 :projections 0 :journals 0 :outbox 0}
        dispositions (merge (zipmap (keys required) (repeat :unobserved))
                            (zipmap requirements/construction-keys (repeat :matched-prepared)))]
    (and (= #{:construction :command :reader-write :wrong-scope} (set (keys facts)))
         (= (:application-id original) (:application-id binding))
         (= (:source-fingerprint original) (:source-fingerprint binding))
         (= (assoc original :prepared-assembly :current :status :diagnostic-only
                   :dispositions dispositions :missing #{}) construction)
         (contains? helpers helper) (= expected-id id)
         (= {:helper helper :command-id id
             :auth (authenticated (keyword "fixture" helper))
             :route (select-keys route [:method :path])
             :status 200 :resolution :confirmed :outcome :request/claimed
             :settlement-command-id id :projection {:status :claimed :helper helper}
             :journal-principal helper :journal-operation (:claim/operation required)
             :journal-arguments (get-in required [:claim/browser-control :arguments])
             :journal-outcome {:outcome :request/claimed :helper helper}
             :requests [{:status :claimed :revision 1}]
             :assignments [{:xt/id "primary-r1" :request-id "r1" :helper helper}]}
            command)
         (= {:auth (authenticated reader-id) :route (select-keys route [:method :path])
             :command-id "denied-reader" :status 403 :same-state? true
             :before zero-effects :after zero-effects}
            reader-write)
         (= {:auth (authenticated reader-id) :path (:stream-route reader)
             :scope "l2" :status 403 :subscriptions-before 0 :subscriptions-after 0
             :read-count-unchanged? true :allowed-scope (:scope reader)
             :allowed-status 200 :allowed-subscriptions 1}
            wrong-scope))))
