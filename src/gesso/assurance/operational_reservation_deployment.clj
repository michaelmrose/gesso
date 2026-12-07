(ns gesso.assurance.operational-reservation-deployment
  "Independent selected Reservation deployment and private reader floor."
  (:require [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-rule-readers :as readers]
            [gesso.http :as http]))

(def duty :reservation-deployment)
(def requirement {:source "gesso.assurance.example.reservation-assembly/prepare-backbone!"
                  :missing :original-deployment-owned-principal-policy-read-and-render})
(def consumers ['gesso.assurance.example.reservation-assembly/require-deployment-callbacks!
                'gesso.assurance.example.reservation-assembly/require-reader-requirements!
                'gesso.assurance.example.reservation-view/page-response
                'gesso.assurance.operational-installation-inventory/require-reservation-deployment!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(def operations #{:slot/reserve :slot/release})
(def required-inventory
  {:application :example/reservation :operations operations
   :routes {:slot/reserve {:method :post :path "/__gesso_proving/slot/reserve" :transport :htmx}
            :slot/release {:method :post :path "/__gesso_proving/slot/release" :transport :htmx}}
   :roles {:browser-role :browser :authority-role :authority}
   :callbacks {:principal true :executors operations :authorization true :query true :render true
               :serializer true :target true}
   :reader {:scopes #{:reservation-slot} :fragments #{:reservation-slot} :realizations #{:reservation-slot}
            :scope :reservation-slot :topic :gesso-proving-reservation :id-key :id
            :label "reservation slot" :public? false :swap :outerHTML
            :graph {:gesso-proving-reservation [{:scope :reservation-slot :id-key :id}]}
            :fragment-route {:method :get :path "/__gesso_proving/live/fragment" :fragment :reservation-slot}
            :stream-route {:method :get :path "/__gesso_proving/live/events" :fragment :reservation-slot}
            :page "/reservation-observer"}
   :settlement-restrictions #{} :response-restrictions #{}})

(defn observe-inventory! []
  ;; Distinct callbacks detect swaps and accidental wrapper substitution.
  ;; They must never execute during preparation.
  (let [unused (fn [] (fn [& _] (throw (ex-info "Unexpected deployment callback execution." {}))))
        inputs {:executors {:slot/reserve (unused) :slot/release (unused)}
                :principal-fn (unused) :authorized? (unused) :query (unused) :render (unused)}
        {:keys [backbone compiled original]} (reservation/prepare-backbone! inputs)
        server (get-in backbone [:execution-assembly :server])
        reads (:acquisition-assembly backbone)
        scope (get-in compiled [:scopes :reservation-slot])
        reader (get-in compiled [:fragments :reservation-slot])
        realization (get-in reads [:realizations :reservation-slot])
        ops (:operations server)]
    (reservation/require-reader-requirements! reads)
    {:application (:application-id original) :operations (set (keys ops)) :routes (:routes original)
     :roles (get-in original [:surface :roles])
     :callbacks {:principal (identical? (:principal-fn inputs) (:principal-fn server))
                 :executors (into #{} (keep (fn [[op f]] (when (identical? f (get-in ops [op :execute!])) op))) (:executors inputs))
                 :authorization (identical? (:authorized? inputs) (:authorized? scope))
                 :query (identical? (:query inputs) (:query reader))
                 :render (identical? (:render inputs) (:render reader))
                 :serializer (identical? http/html-response (:response compiled))
                 :target (identical? reservation/target-id (:id-fn reader))}
     :reader {:scopes (set (keys (:scopes compiled))) :fragments (set (keys (:fragments compiled)))
              :realizations (set (keys (:realizations reads))) :scope (:scope reader)
              :topic (:topic scope) :id-key (:id-key scope) :label (:label scope)
              :public? (true? (:public? scope)) :swap (:swap reader) :graph (:graph compiled)
              :fragment-route (select-keys (:fragment-route realization) [:method :path :fragment])
              :stream-route (select-keys (:stream-route realization) [:method :path :fragment])
              :page view/page-uri}
     :settlement-restrictions (into #{} (keep (fn [[op entry]] (when (some? (:settlement-contract entry)) op))) ops)
     :response-restrictions (into #{} (keep (fn [[op entry]] (when (contains? entry :response-status-contract) op))) ops)}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!))
                   (= required-inventory observed))
      (throw (ex-info "Original selected Reservation deployment inventory changed." {:observed observed})))
    {:scope :reviewed-reservation-deployment-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(def required-tests
  {"gesso.assurance.example.reservation-assembly-test"
   #{"original-reservation-through-public-application-assembly"
     "original-deployment-callbacks-must-survive-preparation"
     "original-reader-publication-and-routes-must-survive-preparation"
     "final-preparation-retains-original-deployment-callbacks"
     "selected-reader-requires-original-response-serializer"}
   "gesso.assurance.example.reservation-view-test"
   #{"page-reader-requires-affirmative-authorization-and-rechecks-handoff"
     "page-applies-selected-fragment-content-admission"}
   "gesso.assurance.example.reservation-installation-requirements-test"
   #{"owner-requires-original-reservation-reader"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-reservation-deployment-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))
