(ns gesso.assurance.example.claim-browser
  "Physical realization of the selected Claim browser plan."
  (:require [gesso.live.browser.recovery-checkpoint :as checkpoint]
            [gesso.live.browser.optimistic-htmx :as bridge]
            [gesso.live.browser.runtime :as runtime]))

(def recovery-slot "gesso.example.claim.unresolved.v1")

(defn- notice! [visible?]
  (when-let [notice (.getElementById js/document "claim-recovery-status")]
    (set! (.-hidden notice) (not visible?))))

(defn- restore-notice! []
  ;; A denied or corrupt storage read is not proof of resolution. Do not
  ;; project the stored command into the authoritative request fragment.
  (when (exists? js/document)
    (notice! (try (some? (checkpoint/read-command js/sessionStorage recovery-slot))
                  (catch :default _ true)))))

(defn- qualifying-recovery? [settlement]
  (case (:resolution settlement)
    (:reconciled :already-incorporated) (= :request/claimed (:outcome settlement))
    :rejected (= :request/not-claimable (:outcome settlement))
    false))

(defn- decode-recovery-response! [body]
  (let [doc (.parseFromString (js/DOMParser.) body "text/html")
        markers (.querySelectorAll doc (str "[" bridge/settlement-attribute "]"))]
    (when (= 1 (.-length markers))
      (bridge/decode-settlement-edn
       (.getAttribute (.item markers 0) bridge/settlement-attribute)))))

(defn- attach-recovery! []
  (when-let [button (.getElementById js/document "claim-recover")]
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
                                (when (and (qualifying-recovery? settlement)
                                           (checkpoint/record-recovery-settlement! js/sessionStorage recovery-slot
                                                                                   original attempt settlement))
                                  (notice! false)
                                  (when-let [active (runtime/default-runtime)]
                                    (runtime/notify-fragment! active "request-list-l1"))))))
                     (.catch (fn [_] nil))
                     (.finally (fn [] (set! (.-disabled button) false)))))))
           (catch :default _ (set! (.-disabled button) false))))))))

(def realization-options
  ;; The selected application loads this realization through a deferred script
  ;; after its document (including the separate recovery notice) exists.
  (do
    (restore-notice!)
    (when (exists? js/document) (attach-recovery!))
    {:optimistic-htmx-options
     {:record-handoff! (fn [command]
                         (checkpoint/record-handoff! js/sessionStorage recovery-slot command)
                         (notice! true)
                         nil)
      :record-settlement! (fn [command settlement]
                            ;; Generic protocol failures and authorization
                            ;; refusals are not evidence of a durable outcome.
                            (when (and (case (:resolution settlement)
                                         (:confirmed :reconciled :already-incorporated)
                                         (= :request/claimed (:outcome settlement))
                                         :rejected (= :request/not-claimable (:outcome settlement))
                                         false)
                                       (checkpoint/record-settlement! js/sessionStorage recovery-slot command settlement))
                              (notice! false)))}
     :optimistic-options
     {:project-provisional (fn [_] {:status :pending})
      :render-provisional (fn [{:keys [target]}]
                            (when-let [status (.querySelector target "[data-field='status']")]
                              (set! (.-textContent status) "pending"))
                            nil)
      :refresh-authority (fn [{:keys [target-id]}]
                           (when-let [active (runtime/default-runtime)]
                             (runtime/notify-fragment! active target-id))
                           nil)}}))
