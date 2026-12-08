(ns gesso.assurance.example.claim-browser
  "Physical realization of the selected Claim browser plan."
  (:require [gesso.assurance.example.claim-settlement :as settlement-contract]
            [gesso.choreo.identity :as identity]
            [gesso.live.browser.recovery-checkpoint :as checkpoint]
            [gesso.live.browser.core :as core]
            [gesso.live.browser.optimistic-htmx :as bridge]
            [gesso.live.browser.runtime :as runtime]))

(def recovery-slot "gesso.example.claim.unresolved.v1")
(def minimum-slot "gesso.example.claim.minimum-read.v1")
(def ^:private fragment-id "request-list-l1")

(defn- notice!
  ([visible?]
   (when (exists? js/document) (notice! js/document visible?)))
  ([document visible?]
   (when-let [notice (.getElementById document "claim-recovery-status")]
     (set! (.-hidden notice) (not visible?)))))

(defn- restore-notice! [document]
  ;; A denied or corrupt storage read is not proof of resolution. Do not
  ;; project the stored command into the authoritative request fragment.
  (notice! document (try (some? (checkpoint/read-command js/sessionStorage recovery-slot))
                         (catch :default _ true))))

(defn- qualifying-recovery? [settlement]
  (case (:resolution settlement)
    (:reconciled :already-incorporated) (= :request/claimed (:outcome settlement))
    :rejected (= :request/not-claimable (:outcome settlement))
    false))

(defn request-settlement-refresh!
  "Submit the minimum read before forgetting an unresolved checkpoint.
   A missing runtime or noncorrelating settlement cannot discharge it."
  [active storage command settlement]
  (when-let [requirement (settlement-contract/refresh-requirement command settlement)]
    (when active
      (let [minimum (checkpoint/retain-minimum! storage minimum-slot requirement)]
        (runtime/notify-fragment! active fragment-id minimum))
      true)))

(defn complete-settlement!
  [active storage command settlement]
  (when (and (= command (checkpoint/read-command storage recovery-slot))
             (request-settlement-refresh! active storage command settlement)
             (checkpoint/record-settlement! storage recovery-slot command settlement))
    (notice! false)
    true))

(defn complete-recovery!
  [active storage original attempt settlement]
  (when (and (qualifying-recovery? settlement)
             (= original (checkpoint/read-command storage recovery-slot))
             (= (dissoc original :execution-id) (dissoc attempt :execution-id))
             (not= (:execution-id original) (:execution-id attempt))
             (request-settlement-refresh! active storage attempt settlement)
             (checkpoint/record-recovery-settlement! storage recovery-slot original attempt settlement))
    (notice! false)
    true))

(defn- decode-recovery-response! [body]
  (let [doc (.parseFromString (js/DOMParser.) body "text/html")
        markers (.querySelectorAll doc (str "[" bridge/settlement-attribute "]"))]
    (when (= 1 (.-length markers))
      (bridge/decode-settlement-edn
       (.getAttribute (.item markers 0) bridge/settlement-attribute)))))

(defn- attach-recovery! [document]
  (when-let [button (.getElementById document "claim-recover")]
    (.addEventListener
     button "click"
     (fn [_]
       (when-not (.-disabled button)
         (try
           (when-let [original (checkpoint/read-command js/sessionStorage recovery-slot)]
             (when (= :request/claim (:operation original))
               (let [attempt (checkpoint/recovery-command original)
                     body (js/URLSearchParams.)]
                 (.set body bridge/command-parameter (bridge/encode-command-edn attempt))
                 (set! (.-disabled button) true)
                 (-> (js/fetch "/operations/request/claim"
                               #js {:method "POST" :credentials "same-origin" :redirect "error"
                                    :headers #js {"x-gesso-proving-csrf" (.getAttribute button "data-csrf")
                                                  "x-gesso-recovery-only" "true"}
                                    :body body})
                     (.then (fn [response]
                              (when (= 200 (.-status response)) (.text response))))
                     (.then (fn [text]
                              (when-let [settlement (when (string? text) (decode-recovery-response! text))]
                                (complete-recovery! (runtime/default-runtime) js/sessionStorage
                                                    original attempt settlement))))
                     (.catch (fn [_] nil))
                     (.finally (fn [] (set! (.-disabled button) false)))))))
           (catch :default _ (set! (.-disabled button) false))))))))

(def interaction-options
  ;; Loading the callbacks must not inspect a document or attach listeners.
  ;; The physical entrypoint supplies the validated initial document floor.
  {:core-options {:response-progression? true
                  :read-retained-minimum (fn [id]
                                          (when (= fragment-id id)
                                            (checkpoint/read-minimum js/sessionStorage minimum-slot)))
                  :record-adopted-minimum! (fn [id minimum basis]
                                            (when (= fragment-id id)
                                              (checkpoint/retain-adopted-basis! js/sessionStorage minimum-slot minimum basis)))}
   :optimistic-htmx-options
   {;; This selected mapped transaction profile admits string command row
    ;; identities. Allocate fresh UUID text before the handoff, rather than
    ;; coercing a submitted or retained identity at the server boundary.
    :command-id-fn (fn [] (identity/command-id (str (random-uuid))))
    :accept-settlement? settlement-contract/accepts?
    :record-handoff! (fn [command]
                       (checkpoint/record-handoff! js/sessionStorage recovery-slot command)
                       (notice! true)
                       nil)
    :record-settlement! (fn [command settlement]
                          ;; Generic protocol failures and authorization
                          ;; refusals are not evidence of a durable outcome.
                          (complete-settlement! (runtime/default-runtime) js/sessionStorage command settlement))}
   :optimistic-options
   {:project-provisional (fn [_] {:status :pending})
    :render-provisional (fn [{:keys [target]}]
                          (when-let [status (.querySelector target "[data-field='status']")]
                            (set! (.-textContent status) "pending"))
                          nil)
    ;; The correlated HTMX settlement callback above owns the minimum-read
    ;; notification for durable outcomes, including a successful rollback
    ;; of a rejected action. Do not also issue an unconstrained wakeup.
    :refresh-authority (fn [{:keys [target-id effect]}]
                         (when-not (settlement-contract/observation? (get-in effect [:settlement :authoritative]))
                           (when-let [active (runtime/default-runtime)]
                             (runtime/notify-fragment! active target-id)))
                         nil)}})

(defn realization-options!
  "Realize the selected Claim page, refusing a missing or ambiguous managed
   owner before touching the recovery notice or registering its listener."
  [document]
  (let [minimum (core/initial-document-minimum! document fragment-id)]
    (restore-notice! document)
    (attach-recovery! document)
    (assoc-in interaction-options [:core-options :initial-document-minima]
              {fragment-id minimum})))
