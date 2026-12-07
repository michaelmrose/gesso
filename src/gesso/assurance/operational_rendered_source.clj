(ns gesso.assurance.operational-rendered-source
  "Independent selected page, static, recovery and affordance floor."
  (:require [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as claim]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-view :as view]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-rule-readers :as readers]))

(def duty :rendered-surfaces)
(def requirement {:source "gesso.live.application-authoring/require-authored-application!"
                  :missing :complete-page-static-recovery-and-affordance-inventory})
(def consumers ['gesso.assurance.example.claim-boot/require-page-surface!
                'gesso.assurance.example.claim-boot/require-fragment-surface!
                'gesso.assurance.example.reservation-view/page-response
                'gesso.live.outbox.managed-html/admit-content!
                'gesso.live.application-preflight/checked-rendered-response!])

(defn original-duty? [requirements]
  (and (= requirement (get-in requirements [:source-duties duty]))
       (= consumers (get-in requirements [:source-duty-consumers duty]))))

(def required-inventory
  {:claim {:reader {:fragment :request-list :topic :example/request-list :scope "l1"
                    :target-id "request-list-l1" :page "/claim-observer"
                    :fragment-route "/fragments/request-list" :stream-route "/streams/request-list"
                    :static-assets {"/claim-assets/htmx.js" "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"
                                    "/claim-assets/sse.js" "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"
                                    "/claim-assets/runtime.js" :generated-runtime}
                    :page-surface {:recovery-notice {:id "claim-recovery-status" :tag :p :role "status" :hidden true}
                                   :recovery-control {:id "claim-recover" :tag :button :type "button"}
                                   :scripts [{:src "/claim-assets/htmx.js"} {:src "/claim-assets/sse.js"}
                                             {:src "/claim-assets/runtime.js" :defer true}]}
                    :acquisition-policies {:claim-capable :automatic :read-only :explicit-refresh}}
           :route {:method :post :path "/operations/request/claim" :transport :htmx}
           :control {:id "claim-request" :operation :request/claim :arguments {:request-id "r1"}
                     :target-id "request-list-l1"}
           :samples #{[:board :request/claim]}}
   :reservation {:page "/reservation-observer"
                 :surface {:roles {:browser-role :browser :authority-role :authority}
                           :publication-topic :gesso-proving-reservation :fragment :reservation-slot
                           :target-prefix "reservation-slot-" :argument-key :slot-id
                           :fragment-route "/__gesso_proving/live/fragment" :stream-route "/__gesso_proving/live/events"}
                 :routes {:slot/reserve {:method :post :path "/__gesso_proving/slot/reserve" :transport :htmx}
                          :slot/release {:method :post :path "/__gesso_proving/slot/release" :transport :htmx}}
                 :samples #{[:available :slot/reserve] [:reserved :slot/release]}}})

(defn observe-inventory! []
  (let [c (claim/describe! (model/model-source)) r (reservation/describe!)]
    {:claim {:reader (get-in c [:requirements :claim/reader])
             :route (get-in c [:requirements :claim/route])
             :control (get-in c [:requirements :claim/browser-control])
             :samples (:required-sampled-affordances c)}
     :reservation {:page view/page-uri :surface (:surface r) :routes (:routes r)
                   :samples (:required-sampled-affordances r)}}))

(defn observe! [binding]
  (let [observed (observe-inventory!)]
    (when-not (and (string? (:run-fingerprint binding))
                   (= inventory/source-fingerprint (:operational-source-fingerprint binding))
                   (inventory/original-source? (source/describe!))
                   (= required-inventory observed))
      (throw (ex-info "Original selected rendered surface inventory changed." {})))
    {:scope :reviewed-rendered-surfaces-v1 :run-fingerprint (:run-fingerprint binding)
     :source-fingerprint inventory/source-fingerprint :inventory observed}))

(def required-tests
  {"gesso.assurance.example.claim-page-surface-test"
   #{"original-page-surface-is-enforced-before-rendering"
     "page-uses-one-role-and-credential-observation"
     "original-fragment-and-page-bindings-are-enforced"
     "physical-page-rechecks-current-authority-without-changing-render-basis"}
   "gesso.assurance.example.claim-static-assets-test"
   #{"original-static-assets-must-match-the-selected-delegate"}
   "gesso.assurance.example.reservation-view-test"
   #{"release-projection-and-rendered-affordance"
     "page-reader-requires-affirmative-authorization-and-rechecks-handoff"
     "page-applies-selected-fragment-content-admission"}
   "gesso.live.outbox.managed-html-test"
   #{"selected-content-rejects-executable-markup-before-serialization-test"
     "checked-response-preserves-data-and-existing-preflight-test"
     "selected-content-rejects-undeclared-secondary-effects-test"
     "selected-content-refuses-new-sse-affordances-test"}
   "gesso.live.application-preflight.rendered-surface-test"
   #{"canonical-affordances-on-different-surfaces-retain-provenance"
     "canonical-mark-does-not-exempt-an-additional-request"
     "managed-owner-identity-corresponds-to-one-surface-local-target-and-listener"
     "managed-request-connection-and-control-correspondence-test"}
   "gesso.live.application-preflight.semantic-route-test"
   #{"dynamic-pre-browser-boundary-rejects-silent-semantic-route-downgrade-before-rendering"
     "native-post-and-anonymous-htmx-collisions-block-renderer"}
   "gesso.assurance.operational-source-inventory-test"
   #{"original-sample-floor-is-bound-to-source-inventory"}})
(def required-test-ids (readers/test-ids required-tests))

(defn matches? [binding report]
  (and (= #{:scope :run-fingerprint :source-fingerprint :inventory :tests} (set (keys report)))
       (= :reviewed-rendered-surfaces-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= inventory/source-fingerprint (:operational-source-fingerprint binding) (:source-fingerprint report))
       (= required-inventory (:inventory report))
       (readers/complete-tests? required-test-ids (:tests report))))
