(ns gesso.live.browser.core-test
  "Boundary tests for the thin HTMX/browser normalization layer.

   These tests deliberately treat browser.core as a trusted physical boundary,
   not as a second semantic state machine. They therefore focus on:

   - identifying managed fragment roots without appropriating unrelated HTMX
   - converting documented HTMX lifecycle callbacks to adapter events
   - exact physical request/XHR correlation across reused logical roots
   - synchronous re-entry when HTMX trigger immediately begins a request
   - fail-closed request/swap behavior at the FFI boundary
   - authoritative metadata remaining plain carrier data until adapter judgment
   - adapter-approved progression requirements returning through HTMX request headers
   - explicit invalidation and fragment retirement
   - listener ownership and teardown
   - diagnostics excluding raw DOM/XHR/HTMX objects

   The pure adapter has its own example/property corpus. These tests assert only
   the additional guarantees introduced by the physical HTMX normalization
   boundary."
  (:require
   [cljs.test :refer-macros [async deftest is testing]]
   [gesso.live.browser.adapter :as adapter]
   [gesso.live.browser.continuity :as continuity]
   [gesso.live.browser.core :as core]
   [gesso.live.browser.recovery-checkpoint :as checkpoint]
   [gesso.live.browser.shell :as shell]
   [gesso.live.progression :as progression]
   [gesso.live.progression.http :as progression.http]))

;; =============================================================================
;; Generic helpers
;; =============================================================================

(defn- thrown
  [f]
  (try
    (f)
    nil
    (catch :default error
      error)))

(defn- error-kind
  [f]
  (some-> (thrown f)
          ex-data
          :error/kind))

(defn- deep-identical?
  [root needle]
  (cond
    (identical? root needle)
    true

    (map? root)
    (boolean
     (some true?
           (concat
            (map #(deep-identical? % needle) (keys root))
            (map #(deep-identical? % needle) (vals root)))))

    (or (vector? root)
        (list? root)
        (seq? root)
        (set? root))
    (boolean
     (some #(deep-identical? % needle) root))

    :else
    false))

(defn- id-generator
  [& ids]
  (let [remaining (atom (vec ids))]
    (fn []
      (let [id (first @remaining)]
        (swap! remaining #(if (seq %) (subvec % 1) %))
        id))))

;; =============================================================================
;; Fake DOM / HTMX host objects
;; =============================================================================

(defn- make-element
  [{:keys [fragment-id closest-root nested attrs]}]
  (let [element (js-obj)
        nested (vec (or nested []))
        attrs (cond-> (or attrs {})
                fragment-id
                (assoc core/fragment-attribute fragment-id))]
    (aset element "nodeType" 1)
    ;; browser.dom/continuity legitimately inspect children on a real Element.
    ;; This fake host supplies the corresponding empty collection.
    (aset element "children" #js [])
    (aset element
          "getAttribute"
          (fn [name]
            (get attrs name)))
    (aset element
          "closest"
          (fn [selector]
            (when (= selector core/fragment-selector)
              (or (when fragment-id element)
                  closest-root))))
    (aset element
          "querySelectorAll"
          (fn [selector]
            (if (= selector core/fragment-selector)
              (to-array nested)
              #js [])))
    (when fragment-id
      (let [target (js-obj)]
        (aset target "nodeType" 1)
        (aset target "localName" "div")
        (aset target "parentElement" element)
        (aset target "children" #js [])
        (aset target "getAttribute" #(when (= % "id") fragment-id))
        (aset target "closest" #(when (= % core/fragment-selector) element))
        (aset element "testPrimaryTarget" target)
        (aset element "children" #js [target])))
    element))

(defn- make-root
  ([fragment-id]
   (make-root fragment-id []))
  ([fragment-id nested]
   (make-element {:fragment-id fragment-id
                  :nested nested
                  :attrs {"hx-swap" "outerHTML"}})))

(defn- make-managed-root
  ([fragment-id]
   (make-managed-root fragment-id []))
  ([fragment-id nested]
   (make-element {:fragment-id fragment-id
                  :nested nested
                  :attrs {"hx-trigger" core/refresh-event-name
                          "hx-swap" "outerHTML"}})))

(defn- make-legacy-sse-root
  [fragment-id event-name]
  (make-element {:fragment-id fragment-id
                 :attrs {"hx-trigger" (str "sse:" event-name)}}))

(defn- make-invalidation-listener
  [root fragment-id]
  (let [listener (make-element {:closest-root root
                                :attrs {core/invalidation-listener-attribute fragment-id}})]
    (aset listener "parentElement" root)
    listener))

(defn- make-child
  [root]
  (make-element {:closest-root root}))

(defn- make-document
  [roots]
  (let [roots* (atom (vec roots))
        added (atom [])
        removed (atom [])
        document (js-obj)
        parsed-responses (atom {})]
    ;; Supply controlled parsed DOM shapes, not a substitute HTML parser.
    (aset document "createElement"
          (fn [tag]
            (assert (= "template" tag))
            (let [template (js-obj)]
              (js/Object.defineProperty
               template "innerHTML"
               #js {:set (fn [html]
                           (let [nodes (or (get @parsed-responses html)
                                           (if (= "" html)
                                             []
                                             (let [[_ id] (re-matches #"<div id=\"([^\"]+)\"></div>" html)]
                                               (assert id "Unexpected mock response")
                                               [(.-testPrimaryTarget (make-root id))])))
                                 elements (filter #(= 1 (.-nodeType %))
                                                  (rest (tree-seq #(= 1 (.-nodeType %))
                                                                  #(array-seq (.-children %))
                                                                  #js {:nodeType 1 :children (to-array nodes)})))]
                             (aset template "content"
                                   #js {:childNodes (to-array nodes)
                                        :querySelectorAll
                                        (fn [selector]
                                          (to-array
                                           (filter (case selector
                                                     "[id]" #(some? (.getAttribute % "id"))
                                                     "[hx-ext], [data-hx-ext]"
                                                     #(or (some? (.getAttribute % "hx-ext"))
                                                          (some? (.getAttribute % "data-hx-ext")))
                                                     "[hx-swap-oob], [data-hx-swap-oob]"
                                                     #(or (some? (.getAttribute % "hx-swap-oob"))
                                                          (some? (.getAttribute % "data-hx-swap-oob")))
                                                     "[hx-preserve], [data-hx-preserve], [id='--htmx-preserve-pantry--']"
                                                     #(or (some? (.getAttribute % "hx-preserve"))
                                                          (some? (.getAttribute % "data-hx-preserve"))
                                                          (= "--htmx-preserve-pantry--" (.getAttribute % "id"))))
                                                   elements)))})))})
              template)))
    (aset document "getElementById" (constantly nil))
    (aset document
          "querySelectorAll"
          (fn [selector]
            (if (= selector core/fragment-selector)
              (to-array @roots*)
              #js [])))
    (aset document
          "addEventListener"
          (fn [name handler capture?]
            (swap! added conj [name handler capture?])))
    (aset document
          "removeEventListener"
          (fn [name handler capture?]
            (swap! removed conj [name handler capture?])))
    {:document document
     :roots roots*
     :parsed-responses parsed-responses
     :added added
     :removed removed}))

(defn- make-htmx
  ([]
   (make-htmx nil))
  ([on-trigger]
   (let [calls (atom [])
         htmx (js-obj)]
     (aset htmx
           "trigger"
           (fn [root name detail]
             (swap! calls conj {:root root
                                :name name
                                :detail detail})
             (when on-trigger
               (on-trigger root name detail))
             true))
     {:htmx htmx
      :calls calls})))

(defn- make-xhr
  ([status]
   (make-xhr status nil))
  ([status on-abort]
   (let [aborted? (atom false)
         xhr (js-obj)]
     (aset xhr "status" status)
     (aset xhr
           "abort"
           (fn []
             (reset! aborted? true)
             (when on-abort
               (on-abort))
             true))
     {:xhr xhr
      :aborted? aborted?})))

(defn- make-event
  ([type]
   (make-event type nil))
  ([type {:keys [elt target xhr successful should-swap extra-detail]}]
   (let [;; Most lifecycle fixtures describe the issuing root as shorthand.
         ;; HTMX actually carries the distinct replaceable inner target.
         target (if (and (#{"htmx:configRequest" "htmx:beforeRequest"
                            "htmx:beforeSwap" "htmx:afterSwap"} type)
                         (or (nil? target) (identical? target elt)))
                  (or (some-> elt .-testPrimaryTarget) target)
                  target)
         prevented? (atom false)
         detail (js-obj)
         event (js-obj)]
     (when elt
       (aset detail "elt" elt))
     (when target
       (aset detail "target" target))
     (when xhr
       (aset detail "xhr" xhr))
     (when (some? successful)
       (aset detail "successful" successful))
     (when (some? should-swap)
       (aset detail "shouldSwap" should-swap))
     (when (= "htmx:beforeSwap" type)
       (let [spec (or (:swapOverride extra-detail) (when elt (.getAttribute elt "hx-swap")))
             id (when elt (core/fragment-id-from-root elt))]
         (aset detail "serverResponse"
               (if (and id (not (and (string? spec) (= "innerHTML" (first (re-seq #"\S+" spec))))))
                 (str "<div id=\"" id "\"></div>") ""))))
     (doseq [[k v] extra-detail]
       (aset detail (name k) v))
     (aset event "type" type)
     (aset event "detail" detail)
     (when target
       (aset event "target" target))
     (aset event
           "preventDefault"
           (fn []
             (reset! prevented? true)))
     {:event event
      :detail detail
      :prevented? prevented?})))

(defn- runtime-fixture
  ([fragment-id]
   (runtime-fixture fragment-id nil))
  ([fragment-id options]
   (let [root (make-root fragment-id)
         document-fixture (make-document [root])
         htmx-fixture (make-htmx)
         runtime
         (core/create
          (merge
           {:document (:document document-fixture)
            :htmx (:htmx htmx-fixture)
            :request-id-fn (id-generator "request-1" "request-2" "request-3")}
           options))]
     {:root root
      :document-fixture document-fixture
      :htmx-fixture htmx-fixture
      :runtime runtime})))

(defn- request-generation
  [runtime root]
  (:request-generation
   (core/pending-refresh runtime root)))

(defn- begin-refresh!
  ([runtime fragment-id]
   (core/notify-fragment! runtime fragment-id))
  ([runtime fragment-id requirement]
   (core/notify-fragment! runtime fragment-id requirement)))

(defn- bind-request!
  ([runtime root xhr]
   (let [config (when (:response-progression? runtime)
                  (let [fixture (make-event "htmx:configRequest" {:elt root :extra-detail {:headers #js {}}})]
                    (core/on-config-request! runtime (:event fixture))
                    (:detail fixture)))]
     (bind-request! runtime root xhr config)))
  ([runtime root xhr config]
   (let [fixture (make-event "htmx:beforeRequest"
                             {:elt root :target root :xhr xhr
                              :extra-detail (when config {:requestConfig config})})]
     (core/on-before-request! runtime (:event fixture)))))

(defn- before-swap!
  [runtime root xhr]
  (let [fixture
        (make-event
         "htmx:beforeSwap"
         {:elt root
          :target root
          :xhr xhr
          :should-swap true})]
    (core/on-before-swap! runtime (:event fixture))
    fixture))

(defn- after-swap!
  [runtime root xhr]
  (core/on-after-swap!
   runtime
   (:event
    (make-event
     "htmx:afterSwap"
     {:elt root
      :target root
      :xhr xhr}))))

(defn- after-request!
  [runtime root xhr successful]
  (core/on-after-request!
   runtime
   (:event
    (make-event
     "htmx:afterRequest"
     {:elt root
      :target root
      :xhr xhr
      :successful successful}))))

;; =============================================================================
;; Construction / option ownership
;; =============================================================================

(deftest create-builds-isolated-core-and-shell-test
  (let [{runtime-a :runtime} (runtime-fixture "a")
        {runtime-b :runtime} (runtime-fixture "b")]
    (is (core/core? runtime-a))
    (is (core/core? runtime-b))
    (is (shell/shell? (core/shell-runtime runtime-a)))
    (is (continuity/runtime? (core/continuity-runtime runtime-a)))
    (is (adapter/state? (core/state runtime-a)))
    (is (not (identical? (core/shell-runtime runtime-a)
                         (core/shell-runtime runtime-b))))
    (is (not (identical? (core/continuity-runtime runtime-a)
                         (core/continuity-runtime runtime-b))))
    (is (false? (:started? (core/diagnostics runtime-a))))))

(deftest framework-owned-physical-handlers-cannot-be-overridden-test
  (let [root (make-root "f")
        document (:document (make-document [root]))
        htmx (:htmx (make-htmx))]
    (doseq [kind core/protected-handler-kinds]
      (is (= :protected-handler-override
             (error-kind
              #(core/create
                {:document document
                 :htmx htmx
                 :handlers {kind (fn [_] nil)}})))))))

(deftest generic-handlers-cannot-replace-continuity-ownership-test
  (let [root (make-root "f")
        document (:document (make-document [root]))
        htmx (:htmx (make-htmx))
        continuity-kinds
        #{:continuity/capture
          :continuity/restore
          :continuity/release}
        error
        (thrown
         #(core/create
           {:document document
            :htmx htmx
            :handlers
            (into {}
                  (map (fn [kind]
                         [kind (fn [_] :application-handler)]))
                  continuity-kinds)}))]
    (is (= :protected-handler-override
           (some-> error ex-data :error/kind)))
    (is (= continuity-kinds
           (some-> error ex-data :effect-kinds)))
    (is (every? core/protected-handler-kinds continuity-kinds))))

(deftest dedicated-continuity-handler-seams-remain-extensible-test
  (let [capture-resource (js-obj)
        captures (atom [])
        restores (atom [])
        releases (atom [])
        {:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:continuity-capture!
          (fn [context]
            (swap! captures conj context)
            capture-resource)
          :continuity-restore!
          (fn [context]
            (swap! restores conj context)
            true)
          :continuity-release!
          (fn [context]
            (swap! releases conj context)
            true)})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (let [fixture (before-swap! runtime root xhr)]
      (is (false? @(:prevented? fixture)))
      (is (= 1 (count @captures)))
      (is (= 1 (:continuity
                (shell/resource-counts (core/shell-runtime runtime))))))
    (after-swap! runtime root xhr)
    (is (= 1 (count @restores)))
    (is (identical? capture-resource
                    (:resource (first @restores))))
    (is (empty? @releases))
    (is (= 0 (:continuity
              (shell/resource-counts (core/shell-runtime runtime)))))

    ;; The dedicated release seam is also application-extensible, but release
    ;; remains adapter-authorized. Retiring a captured fragment requests exactly
    ;; one physical release of the opaque application resource.
    (let [release-resource (js-obj)
          release-captures (atom [])
          release-restores (atom [])
          release-calls (atom [])
          {release-runtime :runtime release-root :root}
          (runtime-fixture
           "fragment-2"
           {:continuity-capture!
            (fn [context]
              (swap! release-captures conj context)
              release-resource)
            :continuity-restore!
            (fn [context]
              (swap! release-restores conj context)
              true)
            :continuity-release!
            (fn [context]
              (swap! release-calls conj context)
              true)})
          {release-xhr :xhr} (make-xhr 200)]
      (begin-refresh! release-runtime "fragment-2")
      (bind-request! release-runtime release-root release-xhr)
      (let [fixture (before-swap! release-runtime release-root release-xhr)]
        (is (false? @(:prevented? fixture))))
      (core/on-before-cleanup!
       release-runtime
       (:event
        (make-event
         "htmx:beforeCleanupElement"
         {:elt release-root
          :target release-root})))
      (is (= 1 (count @release-captures)))
      (is (empty? @release-restores))
      (is (= 1 (count @release-calls)))
      (is (identical? release-resource
                      (:resource (first @release-calls))))
      (is (= 0 (:continuity
                (shell/resource-counts
                 (core/shell-runtime release-runtime))))))))

(deftest nested-shell-handler-map-is-rejected-test
  (let [{:keys [document]} (make-document [])
        {:keys [htmx]} (make-htmx)]
    (is (= :nested-shell-handlers
           (error-kind
            #(core/create
              {:document document
               :htmx htmx
               :shell-options
               {:handlers {:diagnostic/ignored (fn [_] nil)}}}))))))

(deftest continuity-runtime-is-per-core-and-continuity-options-are-forwarded-test
  (let [capture-a (fn [_runtime _root _target _box] :captured-a)
        restore-a (fn [_runtime _root _target _box _state] :restored-a)
        {runtime-a :runtime}
        (runtime-fixture
         "a"
         {:continuity-options
          {:boxes
           {:custom-a
            {:capture capture-a
             :restore restore-a}}}})
        {runtime-b :runtime}
        (runtime-fixture "b")
        continuity-a (core/continuity-runtime runtime-a)
        continuity-b (core/continuity-runtime runtime-b)]
    (is (continuity/runtime? continuity-a))
    (is (continuity/runtime? continuity-b))
    (is (not (identical? continuity-a continuity-b)))
    (is (contains? (set (continuity/registered-box-types continuity-a))
                   "custom-a"))
    (is (not (contains? (set (continuity/registered-box-types continuity-b))
                        "custom-a")))

    ;; Registration through the accessor is physical and per-runtime only.
    (continuity/register-box!
     continuity-a
     :late-a
     {:capture capture-a
      :restore restore-a})
    (is (contains? (set (continuity/registered-box-types continuity-a))
                   "late-a"))
    (is (not (contains? (set (continuity/registered-box-types continuity-b))
                        "late-a")))))

(deftest invalid-continuity-options-fail-runtime-construction-test
  (let [{:keys [document]} (make-document [])
        {:keys [htmx]} (make-htmx)]
    (is (= :unknown-options
           (error-kind
            #(core/create
              {:document document
               :htmx htmx
               :continuity-options {:not-a-continuity-option true}}))))))

;; =============================================================================
;; Root / physical event normalization
;; =============================================================================

(deftest fragment-root-resolution-prefers-request-source-over-swap-target-test
  (let [root-a (make-root "a")
        root-b (make-root "b")
        child-a (make-child root-a)
        {:keys [event]}
        (make-event
         "htmx:beforeSwap"
         {:elt child-a
          :target root-b})]
    (is (identical? root-a
                    (core/fragment-root-from-event event)))
    (is (= "a" (core/fragment-id-from-root root-a)))
    (is (nil? (core/fragment-id-from-root child-a)))))

(deftest unrelated-htmx-event-has-no-managed-root-test
  (let [ordinary (make-element {})
        {:keys [event]}
        (make-event "htmx:beforeRequest"
                    {:elt ordinary
                     :target ordinary})]
    (is (nil? (core/fragment-root-from-event event)))))

(deftest request-success-normalization-is-physical-only-test
  (let [{ok :xhr} (make-xhr 204)
        {redirect :xhr} (make-xhr 302)
        {bad :xhr} (make-xhr 500)]
    (is (true?
         (core/request-successful?
          (:event (make-event "htmx:afterRequest" {:xhr ok})))))
    (is (true?
         (core/request-successful?
          (:event (make-event "htmx:afterRequest" {:xhr redirect})))))
    (is (false?
         (core/request-successful?
          (:event (make-event "htmx:afterRequest" {:xhr bad})))))
    (is (false?
         (core/request-successful?
          (:event
           (make-event
            "htmx:afterRequest"
            {:xhr ok
             :successful false})))))))

(deftest failure-reasons-are-transport-classification-only-test
  (is (= :http/response-error
         (core/failure-reason (:event (make-event "htmx:responseError")))))
  (is (= :http/send-error
         (core/failure-reason (:event (make-event "htmx:sendError")))))
  (is (= :http/timeout
         (core/failure-reason (:event (make-event "htmx:timeout")))))
  (is (= :http/aborted
         (core/failure-reason (:event (make-event "htmx:abort"))))))

;; =============================================================================
;; Explicit invalidation -> HTMX-owned refresh
;; =============================================================================

(deftest notify-fragment-triggers-htmx-and-establishes-pending-generation-test
  (let [{:keys [runtime root htmx-fixture]}
        (runtime-fixture "fragment-1")
        requirement
        (progression/requirement
         {:tx-id 7
          :system-time "2026-08-26T07:00:00Z"})]
    (begin-refresh! runtime "fragment-1" requirement)
    (let [pending (core/pending-refresh runtime root)
          call (first @(:calls htmx-fixture))]
      (is (= "fragment-1" (:fragment-id pending)))
      (is (pos-int? (:request-generation pending)))
      (is (= #{requirement}
             (:requirements pending)))
      (is (identical? root (:root call)))
      (is (= core/refresh-event-name (:name call)))
      (is (= "fragment-1"
             (aget (:detail call) "fragmentId")))
      (is (= (:request-generation pending)
             (aget (:detail call) "requestGeneration"))))))

(deftest missing-fragment-root-retires-semantic-fragment-instead-of-stranding-inflight-test
  (let [document-fixture (make-document [])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})]
    (let [result (core/notify-fragment! runtime "missing")]
      (is (= :dispatched (:status result)))
      (is (nil? (get-in (core/state runtime)
                        [:fragments "missing"])))
      (is (empty? @(:calls htmx-fixture))))))

(deftest explicit-acquisition-policy-observes-all-wakeups-without-a-get-test
  (let [root (make-element {:fragment-id "explicit"
                            :attrs {"hx-trigger" core/refresh-event-name
                                    "hx-swap" "outerHTML"
                                    "data-gesso-live-acquisition-policy" "explicit-refresh"}})
        automatic (make-managed-root "automatic")
        listener (make-invalidation-listener root "explicit")
        document-fixture (make-document [root automatic])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})
        wire (progression/requirement->wire requirement)
        event (fn [name detail] (:event (make-event name detail)))
        debt (fn [] (get-in (core/state runtime) [:fragments "explicit"]))]
    (core/on-sse-before-message!
     runtime (event core/sse-before-message-event-name
                    {:elt listener :target listener
                     :extra-detail {:data (pr-str {:progression wire
                                                    :invalidation {:progression wire}})}}))
    (is (= #{requirement} (:queued-requirements (debt))))
    (is (empty? @(:calls htmx-fixture)))
    (core/on-sse-open! runtime (event core/sse-open-event-name {:elt root :target root}))
    (is (true? (:queued-advisory? (debt))))
    (core/on-invalidated! runtime (event core/invalidated-event-name
                                        {:extra-detail {:fragmentId "explicit"}}))
    (core/notify-fragment! runtime "explicit" requirement)
    (is (empty? @(:calls htmx-fixture)))
    (core/on-online! runtime nil)
    (core/on-pageshow! runtime #js {:persisted true})
    (aset (:document document-fixture) "visibilityState" "visible")
    (core/on-visibility-change! runtime nil)
    (is (= [automatic] (mapv :root @(:calls htmx-fixture))))
    (is (nil? (core/pending-refresh runtime root)))
    (is (nil? (:inflight (debt))))
    (is (false? (:queued-refresh? (debt))))
    (is (true? (:queued-advisory? (debt))))
    (is (= #{requirement} (:queued-requirements (debt))))))

(deftest explicit-refresh-click-grants-one-owner-bound-physical-request-test
  (let [root (make-element {:fragment-id "explicit"
                            :attrs {"hx-trigger" core/refresh-event-name
                                    "hx-swap" "outerHTML"
                                    core/acquisition-policy-attribute "explicit-refresh"}})
        control (make-element {:closest-root root
                               :attrs {core/refresh-control-attribute "explicit"}})
        closest (.-closest control)
        _ (aset control "closest" (fn [selector]
                                    (if (= selector "button[data-gesso-live-refresh]")
                                      control (closest selector))))
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        click (fn [trusted?]
                (let [event (:event (make-event "click" {:target control}))]
                  (aset event "isTrusted" trusted?)
                  event))
        request (fn [trigger]
                  (let [config #js {:elt root :triggeringEvent trigger :headers #js {}}
                        xhr (:xhr (make-xhr 200))]
                    {:config (make-event "htmx:configRequest"
                                         {:elt root :extra-detail {:triggeringEvent trigger
                                                                    :headers (.-headers config)}})
                     :before (make-event "htmx:beforeRequest"
                                         {:elt root :xhr xhr :extra-detail {:requestConfig config}})
                     :xhr xhr}))
        first-click (click true)
        busy-click (click true)
        requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})]
    (core/notify-fragment! runtime "explicit" requirement)
    (core/on-refresh-click! runtime (click false))
    (is (empty? @(:calls htmx-fixture)))
    (let [direct (request nil)]
      (core/on-config-request! runtime (get-in direct [:config :event]))
      (core/on-before-request! runtime (get-in direct [:before :event]))
      (is @(get-in direct [:config :prevented?]))
      (is @(get-in direct [:before :prevented?])))
    (reset! (:roots document-fixture) [root (make-managed-root "explicit")])
    (core/on-refresh-click! runtime (click true))
    (is (empty? @(:calls htmx-fixture)))
    (reset! (:roots document-fixture) [])
    (core/on-refresh-click! runtime (click true))
    (is (empty? @(:calls htmx-fixture)))
    (reset! (:roots document-fixture) [root])
    (core/on-refresh-click! runtime first-click)
    (is (= 1 (count @(:calls htmx-fixture))))
    (is (= #{requirement} (:requirements (core/pending-refresh runtime root))))
    (let [trigger #js {:type core/refresh-event-name :target root
                       :detail (:detail (first @(:calls htmx-fixture)))}
          forged (request #js {:type core/refresh-event-name :target root
                              :detail #js {:gessoRefreshGrant #js {}}})
          valid (request trigger)
          child (make-child root)
          unrelated (make-event "htmx:beforeRequest" {:elt child :xhr (:xhr (make-xhr 200))})]
      (core/on-before-request! runtime (:event unrelated))
      (is (false? @(:prevented? unrelated)))
      (is (some? (core/pending-refresh runtime root)))
      (core/on-before-request! runtime (get-in forged [:before :event]))
      (is @(get-in forged [:before :prevented?]))
      (is (some? (core/pending-refresh runtime root)))
      (core/on-config-request! runtime (get-in valid [:config :event]))
      (is (not @(get-in valid [:config :prevented?])))
      (is (some? (aget (aget (get-in valid [:config :detail]) "headers")
                       progression.http/request-header-name)))
      (core/on-before-request! runtime (get-in valid [:before :event]))
      (is (not @(get-in valid [:before :prevented?])))
      (is (nil? (core/pending-refresh runtime root)))
      (let [replay (request trigger)]
        (core/on-before-request! runtime (get-in replay [:before :event]))
        (is @(get-in replay [:before :prevented?])))
      (core/on-refresh-click! runtime busy-click)
      (core/notify-fragment! runtime "explicit")
      (before-swap! runtime root (:xhr valid))
      (after-swap! runtime root (:xhr valid))
      (after-request! runtime root (:xhr valid) true)
      (is (= 1 (count @(:calls htmx-fixture))))
      (core/on-refresh-click! runtime first-click)
      (core/on-refresh-click! runtime busy-click)
      (is (= 1 (count @(:calls htmx-fixture))))
      (core/on-refresh-click! runtime (click true))
      (is (= 2 (count @(:calls htmx-fixture)))))))

(deftest unbound-explicit-refresh-expires-with-debt-intact-test
  (async done
    (let [root (make-element {:fragment-id "explicit"
                              :attrs {"hx-trigger" core/refresh-event-name
                                      core/acquisition-policy-attribute "explicit-refresh"}})
          control (make-element {:closest-root root
                                 :attrs {core/refresh-control-attribute "explicit"}})
          closest (.-closest control)
          _ (aset control "closest" (fn [selector]
                                      (if (= selector "button[data-gesso-live-refresh]")
                                        control (closest selector))))
          htmx-fixture (make-htmx)
          runtime (core/create {:document (:document (make-document [root]))
                                :htmx (:htmx htmx-fixture)})
          click (fn [] (let [event (:event (make-event "click" {:target control}))]
                         (aset event "isTrusted" true)
                         (core/on-refresh-click! runtime event)))
          requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})]
      (core/notify-fragment! runtime "explicit" requirement)
      (core/notify-fragment! runtime "explicit")
      (click)
      (let [old-detail (:detail (first @(:calls htmx-fixture)))]
        (.then (js/Promise.resolve nil)
               (fn [_]
                 (try
                   (is (nil? (core/pending-refresh runtime root)))
                   (is (nil? (get-in (core/state runtime) [:fragments "explicit" :inflight])))
                   (is (= #{requirement} (get-in (core/state runtime) [:fragments "explicit" :queued-requirements])))
                   (is (true? (get-in (core/state runtime) [:fragments "explicit" :queued-advisory?])))
                   (is (= 1 (count @(:calls htmx-fixture))))
                   (click)
                   (is (= 2 (count @(:calls htmx-fixture))))
                   (is (= #{requirement} (:requirements (core/pending-refresh runtime root))))
                   (let [trigger #js {:type core/refresh-event-name :target root :detail old-detail}
                         stale (make-event "htmx:beforeRequest"
                                           {:elt root :xhr (:xhr (make-xhr 200))
                                            :extra-detail {:requestConfig #js {:triggeringEvent trigger}}})]
                     (core/on-before-request! runtime (:event stale))
                     (is @(:prevented? stale))
                     (is (some? (core/pending-refresh runtime root))))
                   (catch :default error (is false (str error)))
                   (finally (done)))))))))

(declare installed-listener)

(deftest bound-explicit-refresh-retains-debt-if-send-never-starts-test
  (async done
    (let [scenario
          (fn [sent?]
            (let [root (make-element {:fragment-id "explicit"
                                      :attrs {"hx-trigger" core/refresh-event-name
                                              core/acquisition-policy-attribute "explicit-refresh"}})
                  control (make-element {:closest-root root
                                         :attrs {core/refresh-control-attribute "explicit"}})
                  closest (.-closest control)
                  _ (aset control "closest" (fn [selector]
                                              (if (= selector "button[data-gesso-live-refresh]")
                                                control (closest selector))))
                  htmx-fixture (make-htmx)
                  document-fixture (make-document [root])
                  runtime (core/create {:document (:document document-fixture)
                                        :htmx (:htmx htmx-fixture)})
                  click (fn [] (let [event (:event (make-event "click" {:target control}))]
                                 (aset event "isTrusted" true)
                                 (core/on-refresh-click! runtime event)))
                  requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})
                  xhr (:xhr (make-xhr 200))]
              (core/notify-fragment! runtime "explicit" requirement)
              (core/notify-fragment! runtime "explicit")
              (core/start! runtime)
              (click)
              (let [trigger #js {:type core/refresh-event-name :target root
                                 :detail (:detail (first @(:calls htmx-fixture)))}
                    before (make-event "htmx:beforeRequest"
                                       {:elt root :xhr xhr
                                        :extra-detail {:requestConfig #js {:triggeringEvent trigger}}})
                    send (fn [x] ((:handler (installed-listener document-fixture "htmx:beforeSend"))
                                  (:event (make-event "htmx:beforeSend" {:elt root :xhr x}))))]
                (core/on-before-request! runtime (:event before))
                (is (some? (core/active-request runtime root)))
                (is (nil? (core/pending-refresh runtime root)))
                ;; A different XHR must not keep the bound grant alive.
                (send (:xhr (make-xhr 200)))
                (if sent?
                  (send xhr)
                  ;; A later listener may cancel after the core has bound.
                  (core/prevent-event! (:event before))))
              {:runtime runtime :root root :xhr xhr :click click
               :calls (:calls htmx-fixture) :requirement requirement :sent? sent?}))
          scenarios (mapv scenario [false true])]
      (.then (js/Promise.resolve nil)
             (fn [_]
               (try
                 (doseq [{:keys [runtime root xhr click calls requirement sent?]} scenarios]
                   (let [fragment (get-in (core/state runtime) [:fragments "explicit"])]
                     (is (= sent? (some? (core/active-request runtime root))))
                     (is (= sent? (some? (:inflight fragment))))
                     (is (= (if sent? #{} #{requirement}) (:queued-requirements fragment)))
                     (is (= (not sent?) (:queued-advisory? fragment)))
                     (is (false? (:queued-refresh? fragment)))
                     (is (= 1 (count @calls))))
                   (if sent?
                     (do (click)
                         (is (= 1 (count @calls)))
                         (after-request! runtime root xhr true)
                         (is (nil? (core/active-request runtime root))))
                     (do (click)
                         (is (= 2 (count @calls)))
                         (is (= #{requirement} (:requirements (core/pending-refresh runtime root))))
                         (after-request! runtime root xhr true)
                         (is (some? (core/pending-refresh runtime root)))))
                   (core/stop! runtime))
                 (catch :default error (is false (str error)))
                 (finally (done))))))))

(deftest automatic-cancellation-retires-generation-and-retains-debt-test
  (async done
    (let [requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})
          scenarios
          (mapv (fn [bound?]
                  (let [{:keys [runtime root htmx-fixture] :as fixture}
                        (runtime-fixture "automatic")
                        xhr (:xhr (make-xhr 200))]
                    (begin-refresh! runtime "automatic")
                    (begin-refresh! runtime "automatic" requirement)
                    (when bound? (bind-request! runtime root xhr))
                    (assoc fixture :xhr xhr :bound? bound?
                           :old-detail (:detail (first @(:calls htmx-fixture))))))
                [false true])]
      ;; Allow the independently authorized successor's checkpoint to run too.
      (js/setTimeout
       (fn []
         (try
           (doseq [{:keys [runtime root htmx-fixture xhr bound? old-detail]} scenarios]
             (is (= (if bound? 2 1) (count @(:calls htmx-fixture))))
             (is (nil? (core/active-request runtime root)))
             (let [fragment (get-in (core/state runtime) [:fragments "automatic"])]
               (is (nil? (:inflight fragment)))
               (is (nil? (core/pending-refresh runtime root)))
               (is (= #{requirement} (:queued-requirements fragment)))
               (is (true? (:queued-advisory? fragment)))
               (is (false? (:queued-refresh? fragment))))
             (let [count-before (count @(:calls htmx-fixture))]
               (begin-refresh! runtime "automatic" requirement)
               (is (= (inc count-before) (count @(:calls htmx-fixture))))
               (let [pending (core/pending-refresh runtime root)
                     trigger #js {:type core/refresh-event-name :target root :detail old-detail}
                     stale (make-event "htmx:beforeRequest"
                                       {:elt root :xhr xhr
                                        :extra-detail {:requestConfig #js {:triggeringEvent trigger}}})]
                 (core/on-before-request! runtime (:event stale))
                 (is @(:prevented? stale))
                 (is (= pending (core/pending-refresh runtime root))))))
           (catch :default error (is false (str error)))
           (finally (done))))
       0))))

(deftest acquisition-policy-replacement-requires-owner-retirement-test
  (let [policy (atom "automatic")
        old (make-managed-root "panel")
        new (make-element {:fragment-id "panel"
                           :attrs {"hx-trigger" core/refresh-event-name
                                   core/acquisition-policy-attribute "explicit-refresh"}})
        original-attr (.-getAttribute old)
        _ (aset old "getAttribute" (fn [k] (if (= k core/acquisition-policy-attribute)
                                              @policy (original-attr k))))
        doc (make-document [old])
        htmx (make-htmx)
        runtime (core/create {:document (:document doc) :htmx (:htmx htmx)})
        requirement (progression/requirement {:tx-id 42 :system-time "2026-08-25T20:00:42Z"})
        {xhr :xhr} (make-xhr 200)
        cleanup (fn [root] (core/on-before-cleanup!
                            runtime (:event (make-event "htmx:beforeCleanupElement" {:elt root}))))]
    (core/notify-fragment! runtime "panel" requirement)
    (core/on-before-request!
     runtime (:event (make-event "htmx:beforeRequest"
                                 {:elt old :xhr xhr
                                  :extra-detail {:requestConfig
                                                 #js {:triggeringEvent
                                                      #js {:type core/refresh-event-name :target old
                                                           :detail (:detail (first @(:calls htmx)))}}}})))
    (core/notify-fragment! runtime "panel")
    (reset! policy "explicit-refresh")
    (is (= :acquisition-owner-replacement
           (error-kind #(core/notify-fragment! runtime "panel"))))
    (is @(-> (before-swap! runtime old xhr) :prevented?))
    (after-request! runtime old xhr true)
    (is (= 1 (count @(:calls htmx))))
    (is (= #{requirement} (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))
    (is (nil? (get-in (core/state runtime) [:fragments "panel" :inflight])))
    ;; A different root with the same logical id cannot inherit this debt.
    (reset! (:roots doc) [new])
    (is (= :acquisition-owner-replacement
           (error-kind #(core/notify-fragment! runtime "panel"))))
    (cleanup old)
    (core/notify-fragment! runtime "panel")
    (is (true? (get-in (core/state runtime) [:fragments "panel" :queued-advisory?])))
    (is (= #{} (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))
    (let [before (core/state runtime)]
      (cleanup old)
      (core/on-sse-open! runtime (:event (make-event core/sse-open-event-name {:elt old})))
      (is (= before (core/state runtime))))
    (is (= 1 (count @(:calls htmx))))))

(deftest retired-owner-xhr-cannot-install-into-replacement-test
  (let [{:keys [runtime root document-fixture]} (runtime-fixture "panel")
        {xhr :xhr aborted? :aborted?} (make-xhr 200)
        replacement (make-managed-root "panel")]
    (begin-refresh! runtime "panel")
    (bind-request! runtime root xhr)
    (core/on-before-cleanup! runtime (:event (make-event "htmx:beforeCleanupElement" {:elt root})))
    (is @aborted?)
    (reset! (:roots document-fixture) [replacement])
    (begin-refresh! runtime "panel")
    (is @(-> (before-swap! runtime replacement xhr) :prevented?))
    (is (some? (core/pending-refresh runtime replacement)))))

(deftest unknown-acquisition-policy-fails-before-admission-test
  (let [root (make-element {:fragment-id "bad"
                            :attrs {"hx-trigger" core/refresh-event-name
                                    "data-gesso-live-acquisition-policy" "unknown"}})
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        before (core/state runtime)]
    (is (= :invalid-acquisition-policy
           (error-kind #(core/notify-fragment! runtime "bad"))))
    (is (= before (core/state runtime)))
    (is (empty? @(:calls htmx-fixture)))))

(deftest explicit-dom-invalidation-without-requirement-remains-advisory-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        {:keys [event]}
        (make-event
         core/invalidated-event-name
         {:extra-detail
          {:fragmentId "fragment-1"}})]
    (is (true? (core/on-invalidated! runtime event)))
    (is (= #{}
           (:requirements (core/pending-refresh runtime root))))))

(deftest supplied-refresh-requirement-must-be-canonical-progression-test
  (doseq [invalid-requirement
          [nil
           :basis-a
           {:tx 7}
           {}]]
    (let [{:keys [runtime htmx-fixture]}
          (runtime-fixture "fragment-1")
          before (core/state runtime)
          error (thrown
                 #(core/notify-fragment!
                   runtime
                   "fragment-1"
                   invalid-requirement))
          data (ex-data error)]
      (testing (str "invalid supplied requirement fails before adapter admission: "
                    (pr-str invalid-requirement))
        (is (= :invalid-progression-requirement
               (:error/kind data)))
        (is (= invalid-requirement
               (:requirement data)))
        (is (= before (core/state runtime))
            "Rejected progression data must not mutate AdapterState.")
        (is (empty? @(:calls htmx-fixture))
            "Rejected progression data must not trigger a physical HTMX refresh.")))))

;; =============================================================================
;; Adapter-approved refresh progression -> HTMX request header
;; =============================================================================

(deftest config-request-carries-pending-progression-requirement-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        basis-a {:tx-id 41
                 :system-time "2026-08-25T20:00:41Z"}
        basis-b {:tx-id 42
                 :system-time "2026-08-25T20:00:42Z"}
        requirement
        (progression/compose
         (progression/requirement basis-a)
         (progression/requirement basis-b))
        headers (js-obj)
        fixture
        (make-event
         "htmx:configRequest"
         {:elt root
          :target root
          :extra-detail {:headers headers}})]
    (begin-refresh! runtime "fragment-1" requirement)
    (let [pending-before (core/pending-refresh runtime root)]
      (is (true? (core/on-config-request! runtime (:event fixture))))
      (is (= requirement
             (progression.http/decode-request-progression
              (aget headers progression.http/request-header-name))))
      (is (= pending-before
             (core/pending-refresh runtime root))
          "configRequest must carry but not consume the pending generation."))))

(deftest config-request-without-progression-does-not-invent-header-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        headers (js-obj)
        fixture
        (make-event
         "htmx:configRequest"
         {:elt root
          :target root
          :extra-detail {:headers headers}})]
    (begin-refresh! runtime "fragment-1")
    (is (true? (core/on-config-request! runtime (:event fixture))))
    (is (nil? (aget headers progression.http/request-header-name)))
    (is (some? (core/pending-refresh runtime root)))))

(deftest config-request-progression-fails-closed-when-headers-are-unavailable-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        requirement
        (progression/requirement
         {:tx-id 42
          :system-time "2026-08-25T20:00:42Z"})
        fixture
        (make-event
         "htmx:configRequest"
         {:elt root
          :target root})]
    (begin-refresh! runtime "fragment-1" requirement)
    (is (= :missing-config-request-headers
           (error-kind
            #(core/on-config-request! runtime (:event fixture)))))
    (is (true? @(:prevented? fixture)))
    (is (some? (core/pending-refresh runtime root))
        "A failed physical configuration must not consume semantic ownership.")))

;; =============================================================================
;; Managed SSE wakeup -> adapter invalidation -> HTMX-owned refresh
;; =============================================================================

(deftest managed-fragment-root-recognition-is-explicit-test
  (let [managed (make-managed-root "managed")
        spaced (make-element {:fragment-id "spaced"
                              :attrs {"hx-trigger"
                                      (str "  " core/refresh-event-name "  ")}})
        legacy (make-legacy-sse-root "legacy" "live-update")
        unrelated (make-root "plain")]
    (is (true? (core/managed-fragment-root? managed)))
    (is (true? (core/managed-fragment-root? spaced)))
    (is (false? (core/managed-fragment-root? legacy)))
    (is (false? (core/managed-fragment-root? unrelated)))))

(deftest managed-sse-message-is-cancelled-and-normalized-through-adapter-test
  (let [root (make-managed-root "fragment-1")
        listener (make-invalidation-listener root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)
          :request-id-fn (id-generator "request-1")})
        fixture
        (make-event
         core/sse-before-message-event-name
         {:elt listener
          :target listener})]
    (is (true? (core/on-sse-before-message! runtime (:event fixture))))
    (is (true? @(:prevented? fixture)))
    (let [pending (core/pending-refresh runtime root)
          calls @(:calls htmx-fixture)]
      (is (= "fragment-1" (:fragment-id pending)))
      (is (= #{} (:requirements pending)))
      (is (= 1 (count calls)))
      (is (identical? root (:root (first calls))))
      (is (= core/refresh-event-name (:name (first calls)))))))

(deftest managed-sse-progression-wire-is-decoded-before-adapter-invalidation-test
  (let [basis {:tx-id 42
               :system-time "2026-08-25T20:00:42Z"}
        requirement (progression/requirement basis)
        wire (progression/requirement->wire requirement)
        root (make-managed-root "fragment-1")
        listener (make-invalidation-listener root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})
        fixture
        (make-event
         core/sse-before-message-event-name
         {:elt listener
          :target listener
          :extra-detail
          {:data
           (pr-str
            {:progression wire
             :invalidation {:progression wire}})}})]
    (is (true? (core/on-sse-before-message! runtime (:event fixture))))
    (is (true? @(:prevented? fixture)))
    (is (= #{requirement}
           (:requirements (core/pending-refresh runtime root))))
    (is (= 1 (count @(:calls htmx-fixture))))
    (is (= requirement
           (first (:requirements (core/pending-refresh runtime root)))))
    (is (not= wire
              (first (:requirements (core/pending-refresh runtime root))))
        "Wire representation must not leak past browser Core into AdapterState.")))

(deftest managed-sse-progression-copies-must-both-be-present-and-agree-test
  (let [basis-a {:basis :a}
        basis-b {:basis :b}
        wire-a (progression/requirement->wire
                (progression/requirement basis-a))
        wire-b (progression/requirement->wire
                (progression/requirement basis-b))]
    (doseq [[label payload]
            [["top-level only"
              {:progression wire-a
               :invalidation {}}]
             ["nested only"
              {:invalidation {:progression wire-a}}]
             ["disagreeing copies"
              {:progression wire-a
               :invalidation {:progression wire-b}}]]]
      (testing label
        (let [root (make-managed-root "fragment-1")
              listener (make-invalidation-listener root "fragment-1")
              document-fixture (make-document [root])
              htmx-fixture (make-htmx)
              runtime
              (core/create
               {:document (:document document-fixture)
                :htmx (:htmx htmx-fixture)})
              fixture
              (make-event
               core/sse-before-message-event-name
               {:elt listener
                :target listener
                :extra-detail {:data (pr-str payload)}})]
          (is (= :inconsistent-sse-progression
                 (error-kind
                  #(core/on-sse-before-message! runtime (:event fixture)))))
          (is (true? @(:prevented? fixture)))
          (is (empty? @(:calls htmx-fixture)))
          (is (nil? (core/pending-refresh runtime root))))))))

(deftest malformed-or-unsupported-managed-sse-progression-fails-before-refresh-test
  (let [valid-wire
        (progression/requirement->wire
         (progression/requirement {:basis :valid}))
        unsupported-wire
        (assoc valid-wire
               :gesso.live.progression/version
               (inc progression/progression-version))]
    (doseq [[label payload]
            [["unsupported version"
              {:progression unsupported-wire
               :invalidation {:progression unsupported-wire}}]
             ["wrong wire type"
              {:progression
               (assoc valid-wire
                      :gesso.live.progression/type :forged/type)
               :invalidation
               {:progression
                (assoc valid-wire
                       :gesso.live.progression/type :forged/type)}}]]]
      (testing label
        (let [root (make-managed-root "fragment-1")
              listener (make-invalidation-listener root "fragment-1")
              document-fixture (make-document [root])
              htmx-fixture (make-htmx)
              runtime
              (core/create
               {:document (:document document-fixture)
                :htmx (:htmx htmx-fixture)})
              fixture
              (make-event
               core/sse-before-message-event-name
               {:elt listener
                :target listener
                :extra-detail {:data (pr-str payload)}})]
          (is (= :invalid-sse-progression
                 (error-kind
                  #(core/on-sse-before-message! runtime (:event fixture)))))
          (is (true? @(:prevented? fixture)))
          (is (empty? @(:calls htmx-fixture)))
          (is (nil? (core/pending-refresh runtime root))))))))

(deftest malformed-managed-sse-payload-fails-before-refresh-test
  (doseq [[label data]
          [["unreadable EDN" "{:progression"]
           ["non-map EDN" "[:not :a :live-event]"]
           ["trailing EDN" "{} nil"]
           ["trailing progression" (str (pr-str {:progression (progression/requirement->wire (progression/requirement {:basis :valid}))
                                                  :invalidation {:progression (progression/requirement->wire (progression/requirement {:basis :valid}))}}) " {}")]]]
    (testing label
      (let [root (make-managed-root "fragment-1")
            listener (make-invalidation-listener root "fragment-1")
            document-fixture (make-document [root])
            htmx-fixture (make-htmx)
            runtime
            (core/create
             {:document (:document document-fixture)
              :htmx (:htmx htmx-fixture)})
            fixture
            (make-event
             core/sse-before-message-event-name
             {:elt listener
              :target listener
              :extra-detail {:data data}})]
        (is (= :invalid-sse-payload
               (error-kind
                #(core/on-sse-before-message! runtime (:event fixture)))))
        (is (true? @(:prevented? fixture)))
        (is (empty? @(:calls htmx-fixture)))
        (is (nil? (core/pending-refresh runtime root)))))))

(deftest repeated-managed-sse-wakeups-coalesce-before-request-start-test
  (let [root (make-managed-root "fragment-1")
        listener (make-invalidation-listener root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})]
    (dotimes [_ 3]
      (core/on-sse-before-message!
       runtime
       (:event
        (make-event
         core/sse-before-message-event-name
         {:elt listener
          :target listener}))))
    ;; No physical request has begun yet. Adapter owns the pending generation, so
    ;; duplicate wakeups cannot issue duplicate HTMX triggers around it.
    (is (= 1 (count @(:calls htmx-fixture))))
    (is (some? (core/pending-refresh runtime root)))))

(deftest mismatched-managed-sse-listener-fails-closed-before-refresh-test
  (let [root (make-managed-root "fragment-1")
        listener (make-invalidation-listener root "fragment-2")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})
        fixture
        (make-event
         core/sse-before-message-event-name
         {:elt listener
          :target listener})]
    (is (= :invalid-sse-invalidation-listener
           (error-kind #(core/on-sse-before-message! runtime (:event fixture)))))
    ;; The direct SSE mutation path is cancelled before identity validation. Even
    ;; malformed managed markup therefore cannot fall back to swapping payload.
    (is (true? @(:prevented? fixture)))
    (is (empty? @(:calls htmx-fixture)))
    (is (nil? (core/pending-refresh runtime root)))))

(deftest managed-sse-bypass-events-cannot-grant-acquisition-test
  (doseq [policy ["automatic" "explicit-refresh"]]
    (let [root (make-element {:fragment-id "panel"
                              :attrs {"hx-trigger" core/refresh-event-name
                                      "hx-swap" "outerHTML"
                                      core/acquisition-policy-attribute policy}})
          child (make-child root)
          misplaced (make-invalidation-listener root "panel")
          document-fixture (make-document [root])
          htmx (make-htmx)
          runtime (core/create {:document (:document document-fixture) :htmx (:htmx htmx)})
          state-before (core/state runtime)]
      (doseq [source [root child]]
        (let [swap (make-event core/sse-before-message-event-name {:elt source})
              trigger #js {:type "sse:live-update" :target source}
              config (make-event "htmx:configRequest"
                                 {:elt source :extra-detail {:triggeringEvent trigger}})
              before (make-event "htmx:beforeRequest"
                                 {:elt source :xhr (:xhr (make-xhr 200))
                                  :extra-detail {:requestConfig #js {:triggeringEvent trigger}}})]
          (core/on-sse-before-message! runtime (:event swap))
          (core/on-config-request! runtime (:event config))
          (core/on-before-request! runtime (:event before))
          (is @(:prevented? swap))
          (is @(:prevented? config))
          (is @(:prevented? before))))
      (aset misplaced "parentElement" child)
      (let [event (make-event core/sse-before-message-event-name {:elt misplaced})]
        (is (= :invalid-sse-invalidation-listener
               (error-kind #(core/on-sse-before-message! runtime (:event event)))))
        (is @(:prevented? event)))
      (is (= state-before (core/state runtime)))
      (is (empty? @(:calls htmx))))))

(deftest unmarked-legacy-sse-message-remains-outside-managed-path-test
  (let [root (make-legacy-sse-root "fragment-1" "live-update")
        child (make-child root)
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})
        fixture
        (make-event
         core/sse-before-message-event-name
         {:elt child
          :target child})]
    (is (true? (core/on-sse-before-message! runtime (:event fixture))))
    (is (false? @(:prevented? fixture)))
    (is (empty? @(:calls htmx-fixture)))
    (is (nil? (core/pending-refresh runtime root)))))

(deftest sse-open-refreshes-managed-root-and-ignores-legacy-root-test
  (let [managed-root (make-managed-root "managed")
        legacy-root (make-legacy-sse-root "legacy" "live-update")
        document-fixture (make-document [managed-root legacy-root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})]
    (is (true?
         (core/on-sse-open!
          runtime
          (:event
           (make-event
            core/sse-open-event-name
            {:elt managed-root
             :target managed-root})))))
    (is (= 1 (count @(:calls htmx-fixture))))
    (is (some? (core/pending-refresh runtime managed-root)))

    ;; Reopening before the pending request starts is another advisory wakeup,
    ;; not permission to create a second physical request.
    (core/on-sse-open!
     runtime
     (:event
      (make-event
       core/sse-open-event-name
       {:elt managed-root
        :target managed-root})))
    (is (= 1 (count @(:calls htmx-fixture))))

    (core/on-sse-open!
     runtime
     (:event
      (make-event
       core/sse-open-event-name
       {:elt legacy-root
        :target legacy-root})))
    (is (= 1 (count @(:calls htmx-fixture))))
    (is (nil? (core/pending-refresh runtime legacy-root)))))

;; =============================================================================
;; Managed / unmanaged request binding
;; =============================================================================

(deftest unmanaged-before-request-is-ignored-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)
        fixture
        (make-event
         "htmx:beforeRequest"
         {:elt root
          :target root
          :xhr xhr})]
    (is (true? (core/on-before-request! runtime (:event fixture))))
    (is (nil? (core/active-request runtime root)))
    (is (false? @(:prevented? fixture)))))

(deftest automatic-managed-root-requires-exact-coordinator-grant-test
  (doseq [policy [nil "automatic"]]
    (let [attrs (atom (cond-> {"hx-trigger" core/refresh-event-name "hx-swap" "outerHTML"}
                        policy (assoc core/acquisition-policy-attribute policy)))
          root (make-managed-root "panel")
          original (.-getAttribute root)
          _ (aset root "getAttribute" (fn [k] (if (= k core/fragment-attribute)
                                               (original k) (get @attrs k))))
          doc (make-document [root])
          htmx (make-htmx)
          runtime (core/create {:document (:document doc) :htmx (:htmx htmx)})
          requirement (progression/requirement {:tx-id 811 :system-time "2026-08-26T08:10:11Z"})
          request (fn [source trigger]
                    (let [headers #js {}
                          xhr (:xhr (make-xhr 200))
                          config (make-event "htmx:configRequest"
                                             {:elt source :extra-detail {:headers headers :triggeringEvent trigger}})
                          before (make-event "htmx:beforeRequest"
                                             {:elt source :xhr xhr
                                              :extra-detail {:requestConfig #js {:triggeringEvent trigger}}})]
                      (core/on-config-request! runtime (:event config))
                      (core/on-before-request! runtime (:event before))
                      {:config @(:prevented? config) :before @(:prevented? before)
                       :headers headers :xhr xhr}))
          refused? #(and (:config %) (:before %)
                         (nil? (aget (:headers %) progression.http/request-header-name)))]
      (is (refused? (request root nil)))
      (swap! attrs #(-> % (dissoc "hx-trigger") (assoc "data-hx-trigger" core/refresh-event-name)))
      (is (refused? (request root nil)))
      (swap! attrs #(-> % (dissoc "data-hx-trigger")
                        (assoc "hx-trigger" "click" core/acquisition-policy-attribute "automatic")))
      (is (refused? (request root nil)))
      (swap! attrs #(cond-> (assoc % "hx-trigger" core/refresh-event-name)
                      (nil? policy) (dissoc core/acquisition-policy-attribute)))
      (is (nil? (core/active-request runtime root)))
      (begin-refresh! runtime "panel" requirement)
      (let [pending (core/pending-refresh runtime root)
            detail (:detail (first @(:calls htmx)))
            trigger #js {:type core/refresh-event-name :target root :detail detail}
            forged #js {:type core/refresh-event-name :target root
                        :detail #js {:fragmentId "panel"
                                     :requestGeneration (:request-generation pending)
                                     :gessoRefreshGrant #js {}}}]
        (is (refused? (request root nil)))
        (is (refused? (request root #js {:type "click" :target root})))
        (is (refused? (request root forged)))
        (is (refused? (request root #js {:type core/refresh-event-name :target (make-child root) :detail detail})))
        (let [nested (request (make-child root) nil)]
          (is (not (:config nested)))
          (is (not (:before nested))))
        (swap! attrs assoc "hx-trigger" "click")
        (is (refused? (request root nil)))
        (is (refused? (request root trigger)))
        (swap! attrs assoc "hx-trigger" core/refresh-event-name)
        (is (= pending (core/pending-refresh runtime root)))
        (is (nil? (core/active-request runtime root)))
        (let [{:keys [config before headers xhr]} (request root trigger)]
          (is (not config))
          (is (not before))
          (is (= requirement (progression.http/decode-request-progression
                              (aget headers progression.http/request-header-name))))
          (is (nil? (core/pending-refresh runtime root)))
          (is (some? (core/active-request runtime root)))
          (is (refused? (request root trigger)))
          (before-swap! runtime root xhr)
          (after-swap! runtime root xhr)
          (after-request! runtime root xhr true)
          (is (nil? (core/active-request runtime root)))
          (is (refused? (request root nil)))
          (swap! attrs dissoc "hx-trigger" core/acquisition-policy-attribute)
          (is (refused? (request root nil))))))))

(deftest automatic-grant-successor-carries-only-unadopted-progression-test
  ;; Match HTMX 2.0.7: afterSwap is emitted by the new element but its
  ;; responseInfo.target is the original, now detached, physical target.
  (doseq [adopt? [true false]]
    (let [root (make-managed-root "panel")
          doc (make-document [root])
          htmx (make-htmx)
          runtime (core/create {:document (:document doc) :htmx (:htmx htmx)})
          a (progression/requirement {:tx-id 1701 :system-time "2026-08-29T05:00:01Z"})
          b (progression/requirement {:tx-id 1702 :system-time "2026-08-29T05:00:02Z"})
          trigger! (fn [] #js {:type core/refresh-event-name :target root
                               :detail (:detail (last @(:calls htmx)))})
          config! (fn [trigger target]
                    (let [headers #js {}
                          config (make-event "htmx:configRequest"
                                             {:elt root :target target
                                              :extra-detail {:headers headers :triggeringEvent trigger}})]
                      (core/on-config-request! runtime (:event config))
                      {:refused? @(:prevented? config)
                       :requirement (some-> (aget headers progression.http/request-header-name)
                                            progression.http/decode-request-progression)}))
          bind! (fn [trigger target]
                  (let [xhr (:xhr (make-xhr 200))
                        detail {:elt root :target target :xhr xhr
                                :extra-detail {:requestConfig #js {:elt root :triggeringEvent trigger}}}
                        before (make-event "htmx:beforeRequest" detail)]
                    (aset xhr "getAllResponseHeaders" (constantly "Content-Type: text/html"))
                    (core/on-before-request! runtime (:event before))
                    (is (not @(:prevented? before)))
                    (core/on-before-send! runtime (:event (make-event "htmx:beforeSend" detail)))
                    xhr))
          original (.-testPrimaryTarget root)]
      (is (= {:refused? true :requirement nil} (config! nil original)))
      (begin-refresh! runtime "panel" a)
      (let [trigger-a (trigger!)
            pending (core/pending-refresh runtime root)]
        (is (= {:refused? true :requirement nil} (config! nil original)))
        (is (= pending (core/pending-refresh runtime root)))
        (is (= {:refused? false :requirement a} (config! trigger-a original)))
        (let [xhr-a (bind! trigger-a original)]
          (begin-refresh! runtime "panel" b)
          (is (= 1 (count @(:calls htmx))))
          (is (= #{b} (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))
          (let [load (make-event "htmx:beforeOnLoad" {:elt root :target original :xhr xhr-a})
                _ (core/on-before-on-load! runtime (:event load))
                swap (before-swap! runtime root xhr-a)]
            (is (not @(:prevented? load)))
            (is (not @(:prevented? swap)))
            (when adopt?
              (let [replacement (.-testPrimaryTarget (make-root "panel"))]
                (aset original "parentElement" nil)
                (aset replacement "parentElement" root)
                (aset root "children" #js [replacement])
                (aset root "testPrimaryTarget" replacement)
                (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap"
                                                                 {:elt replacement :target original :xhr xhr-a})))))
            (is (= adopt? (get-in (core/state runtime) [:fragments "panel" :inflight :adopted?])))
            (after-request! runtime root xhr-a true)
            (let [trigger-b (trigger!)
                  primary (.-testPrimaryTarget root)
                  expected (if adopt? b (progression/compose a b))]
              (is (= 2 (count @(:calls htmx))))
              (is (= {:refused? true :requirement nil} (config! trigger-a primary)))
              (is (= {:refused? false :requirement expected} (config! trigger-b primary)))
              (let [xhr-b (bind! trigger-b primary)
                    active (core/active-request runtime root)]
                (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap"
                                                                 {:elt primary :target original :xhr xhr-a})))
                (after-request! runtime root xhr-a true)
                (is (= active (core/active-request runtime root)))
                (is (= {:refused? true :requirement nil} (config! trigger-a primary)))
                (is (not @(:prevented? (before-swap! runtime root xhr-b))))
                (after-swap! runtime root xhr-b)
                (after-request! runtime root xhr-b true)
                (is (empty? (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))
                (is (nil? (core/active-request runtime root)))
                (is (= 2 (count @(:calls htmx))))))))))))

(deftest command-handoff-fences-only-the-overlapping-managed-read-test
  (let [root (make-managed-root "panel")
        doc (make-document [root])
        htmx (make-htmx)
        runtime (core/create {:document (:document doc) :htmx (:htmx htmx)})
        a (progression/requirement :basis/a)
        b (progression/requirement :basis/b)
        bind! (fn []
                (let [target (.-testPrimaryTarget root)
                      trigger #js {:type core/refresh-event-name :target root
                                   :detail (:detail (last @(:calls htmx)))}
                      xhr (:xhr (make-xhr 200))
                      detail {:elt root :target target :xhr xhr
                              :extra-detail {:requestConfig #js {:elt root :triggeringEvent trigger}}}
                      before (make-event "htmx:beforeRequest" detail)]
                  (aset xhr "getAllResponseHeaders" (constantly "Content-Type: text/html"))
                  (core/on-before-request! runtime (:event before))
                  (is (not @(:prevented? before)))
                  (core/on-before-send! runtime (:event (make-event "htmx:beforeSend" detail)))
                  xhr))
        load! (fn [xhr]
                (let [load (make-event "htmx:beforeOnLoad"
                                       {:elt root :target (.-testPrimaryTarget root) :xhr xhr})]
                  (core/on-before-on-load! runtime (:event load))
                  @(:prevented? load)))]
    (begin-refresh! runtime "panel" a)
    (let [xhr-a (bind!)]
      (core/fence-command-read! runtime "other-panel")
      (is (false? (load! xhr-a)))
      (core/fence-command-read! runtime "panel")
      (is (true? (load! xhr-a)))
      (is @(:prevented? (before-swap! runtime root xhr-a)))
      (begin-refresh! runtime "panel" b)
      (after-request! runtime root xhr-a true)
      (is (= #{a b} (:requirements (core/pending-refresh runtime root))))
      (let [xhr-b (bind!)]
        (is (false? (load! xhr-b)))
        (is (not @(:prevented? (before-swap! runtime root xhr-b))))
        (after-swap! runtime root xhr-b)
        (after-request! runtime root xhr-b true)
        (is (nil? (core/active-request runtime root)))))))

(deftest managed-before-request-consumes-pending-and-binds-exact-physical-request-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (let [generation (request-generation runtime root)]
      (bind-request! runtime root xhr)
      (is (nil? (core/pending-refresh runtime root)))
      (is (= {:fragment-id "fragment-1"
              :request-generation generation
              :request-id "request-1"
              :requirements #{}}
             (core/active-request runtime root)))
      (is (= "request-1"
             (get-in (core/state runtime)
                     [:fragments "fragment-1" :inflight :request-id]))))))

(deftest htmx-trigger-may-synchronously-enter-before-request-test
  (let [root (make-root "fragment-1")
        document-fixture (make-document [root])
        runtime* (atom nil)
        xhr-fixture (make-xhr 200)
        htmx-fixture
        (make-htmx
         (fn [trigger-root name _detail]
           (when (= core/refresh-event-name name)
             (core/on-before-request!
              @runtime*
              (:event
               (make-event
                "htmx:beforeRequest"
                {:elt trigger-root
                 :target trigger-root
                 :xhr (:xhr xhr-fixture)}))))))
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)
          :request-id-fn (id-generator "sync-request")})]
    (reset! runtime* runtime)
    (core/notify-fragment! runtime "fragment-1")
    (is (nil? (core/pending-refresh runtime root)))
    (is (= "sync-request"
           (:request-id (core/active-request runtime root))))
    (is (= "sync-request"
           (get-in (core/state runtime)
                   [:fragments "fragment-1" :inflight :request-id])))))

;; =============================================================================
;; Fail-closed FFI behavior
;; =============================================================================

(deftest request-id-generation-failure-must-prevent-the-unowned-htmx-request-test
  (let [root (make-root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)
          :request-id-fn
          (fn []
            (throw (js/Error. "id generator failed")))})
        {xhr :xhr} (make-xhr 200)
        fixture
        (make-event
         "htmx:beforeRequest"
         {:elt root
          :target root
          :xhr xhr})]
    (begin-refresh! runtime "fragment-1")
    (let [generation (request-generation runtime root)]
      (is (some? (thrown #(core/on-before-request! runtime (:event fixture)))))
      (is (true? @(:prevented? fixture))
          "A failure before semantic request binding must still fail the physical request closed.")
      (is (= generation
             (:request-generation (core/pending-refresh runtime root)))
          "A pre-binding host failure must not silently consume the only pending correlation.")
      (is (nil? (core/active-request runtime root))))))

(deftest malformed-generated-request-id-must-also-fail-closed-test
  (let [root (make-root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)
          :request-id-fn (constantly "   ")})
        {xhr :xhr} (make-xhr 200)
        fixture
        (make-event
         "htmx:beforeRequest"
         {:elt root
          :target root
          :xhr xhr})]
    (begin-refresh! runtime "fragment-1")
    (is (some? (thrown #(core/on-before-request! runtime (:event fixture)))))
    (is (true? @(:prevented? fixture)))
    (is (some? (core/pending-refresh runtime root)))
    (is (nil? (core/active-request runtime root)))))

(deftest authoritative-parser-failure-must-cancel-swap-test
  (let [{:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:authoritative-from-event
          (fn [_]
            (throw (js/Error. "bad response metadata")))})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (let [fixture
          (make-event
           "htmx:beforeSwap"
           {:elt root
            :target root
            :xhr xhr
            :should-swap true})]
      (is (some? (thrown #(core/on-before-swap! runtime (:event fixture)))))
      (is (true? @(:prevented? fixture))
          "A parser/normalization failure at beforeSwap must physically suppress the swap.")
      (is (false? (aget (:detail fixture) "shouldSwap"))))))

(deftest malformed-authoritative-parser-result-must-cancel-swap-test
  (let [{:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:authoritative-from-event (constantly "not-plain-data")})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (let [fixture
          (make-event
           "htmx:beforeSwap"
           {:elt root
            :target root
            :xhr xhr
            :should-swap true})]
      (is (= :invalid-authoritative-parser-result
             (error-kind
              #(core/on-before-swap! runtime (:event fixture)))))
      (is (true? @(:prevented? fixture)))
      (is (false? (aget (:detail fixture) "shouldSwap"))))))

;; =============================================================================
;; Swap / authoritative carrier behavior
;; =============================================================================

(deftest managed-swap-refuses-deferred-installation-before-admission-test
  (doseq [{:keys [spec override delay transition child-source? allowed?]}
          [{:spec "outerHTML" :allowed? true}
           {:spec "outerHTML swap:30ms" :allowed? false}
           {:spec "outerHTML transition:true" :allowed? false}
           {:spec "outerHTML" :override "innerHTML swap:1s" :allowed? false}
           {:spec "outerHTML" :override "innerHTML transition:true" :allowed? false}
           {:spec "outerHTML" :delay 25 :allowed? false}
           {:spec "outerHTML" :transition true :allowed? false}
           {:spec "outerHTML swap:0ms transition:false settle:50ms"
            :delay 25 :transition true :allowed? true}
           {:spec "outerHTML swap:30ms" :override "outerHTML swap:0s"
            :allowed? true}
           {:spec nil :allowed? false}
           {:spec "outerHTML" :child-source? true :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root htmx-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 801 :system-time "2026-08-26T08:10:01Z"})]
      (aset root "getAttribute" (fn [name] (if (= name "hx-swap") spec (old-attr name))))
      (aset (:htmx htmx-fixture) "config"
            #js {:defaultSwapDelay (or delay 0) :globalViewTransitions (boolean transition)})
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :target root :xhr xhr :should-swap true
                                 :extra-detail {:swapOverride override
                                                :requestConfig #js {:elt (if child-source?
                                                                           (make-child root)
                                                                           root)}}})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [spec override delay transition]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when-not allowed?
        (after-request! runtime root xhr true)
        (is (= #{requirement}
               (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
        (is (nil? (core/active-request runtime root)))
        (is (empty? (:continuity (core/state runtime))))))))

(deftest managed-document-effects-refused-before-adoption-test
  (doseq [{:keys [local ancestor detail spec global-focus? response allowed?]}
          [{:allowed? true}
           {:local {"hx-push-url" "false"} :allowed? true}
           {:ancestor {"data-hx-replace-url" "false"} :allowed? true}
           {:local {"hx-push-url" "true"} :allowed? false}
           {:local {"data-hx-push-url" "/other"} :allowed? false}
           {:ancestor {"hx-replace-url" "/other"} :allowed? false}
           {:ancestor {"data-hx-replace-url" "true"} :allowed? false}
           {:local {"hx-push-url" "false"} :ancestor {"hx-push-url" "true"} :allowed? false}
           {:detail {:boosted true} :allowed? false}
           {:detail {:requestConfig #js {:boosted true}} :allowed? false}
           {:detail {:pathInfo #js {:anchor "foreign"}} :allowed? false}
           {:spec "outerHTML scroll:#foreign:bottom" :allowed? false}
           {:spec "outerHTML show:window:top" :allowed? false}
           {:spec "outerHTML show:none" :allowed? false}
           {:spec "outerHTML focus-scroll:true" :allowed? false}
           {:global-focus? true :allowed? false}
           {:global-focus? true :spec "outerHTML focus-scroll:false" :allowed? true}
           {:spec "outerHTML ignoreTitle:true settle:20ms" :allowed? true}
           {:spec "outerHTML ignoreTitle:false" :allowed? false}
           {:spec "outerHTML unknown:modifier" :allowed? false}
           {:response "<title>Foreign</title>" :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root htmx-fixture document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 807 :system-time "2026-08-26T08:10:07Z"})
          early-refusal? (or (some #(not= "false" %) (vals local))
                             (some #(not= "false" %) (vals ancestor))
                             (seq detail))]
      (aset xhr "getAllResponseHeaders" (constantly "Content-Type: text/html"))
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (aset root "getAttribute" (fn [k] (if (= k "hx-swap") (or spec "outerHTML")
                                          (get local k (old-attr k)))))
      (aset root "parentElement" (make-element {:attrs ancestor}))
      (aset (:htmx htmx-fixture) "config" #js {:defaultFocusScroll (boolean global-focus?)})
      (when response
        (swap! (:parsed-responses document-fixture) assoc response
               [(.-testPrimaryTarget (make-root "fragment-1"))]))
      (let [load (make-event "htmx:beforeOnLoad" {:elt root :xhr xhr :extra-detail detail})
            swap (make-event "htmx:beforeSwap"
                             {:elt root :xhr xhr :should-swap true
                              :extra-detail (cond-> detail response (assoc :serverResponse response))})]
        (core/on-before-on-load! runtime (:event load))
        (is (= (boolean early-refusal?) @(:prevented? load)) (pr-str [local ancestor detail]))
        (core/on-before-swap! runtime (:event swap))
        (is (= (not allowed?) @(:prevented? swap)) (pr-str [local ancestor detail spec global-focus? response]))
        (is (= allowed? (aget (:detail swap) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root))))))

(deftest managed-replacement-refuses-new-sse-affordances-test
  (doseq [[attrs allowed?]
          [[{"hx-trigger" "click"} true]
           [{"sse-swap" "live-update"} false]
           [{"data-sse-swap" ""} false]
           [{"sse-connect" "/stream"} false]
           [{"data-sse-connect" "/stream"} false]
           [{"sse-close" "close"} false]
           [{"data-sse-close" "close"} false]
           [{"hx-trigger" "click, sse:live-update"} false]
           [{"data-hx-trigger" "sse:live-update"} false]
           [{core/invalidation-listener-attribute "fragment-1"} false]]]
    (let [captures (atom 0)
          {:keys [runtime root document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          candidate (.-testPrimaryTarget (make-root "fragment-1"))
          child (make-element {:attrs attrs})
          html "controlled SSE shape"
          requirement (progression/requirement
                       {:tx-id 809 :system-time "2026-08-26T08:10:09Z"})]
      (aset candidate "children" #js [child])
      (swap! (:parsed-responses document-fixture) assoc html [candidate])
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :xhr xhr :should-swap true
                                 :extra-detail {:serverResponse html}})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str attrs))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements]))))))

(deftest managed-replacement-refuses-incoming-oob-effects-test
  (doseq [mode ["innerHTML" "outerHTML"]
          {:keys [attrs nested? allowed?]}
          [{:attrs {"data-description" "hx-swap-oob"} :allowed? true}
           {:attrs {"hx-swap-oob" "true"} :allowed? false}
           {:attrs {"data-hx-swap-oob" ""} :allowed? false}
           {:attrs {"hx-swap-oob" "false"} :nested? true :allowed? false}
           {:attrs {"data-hx-swap-oob" "innerHTML:#foreign"} :nested? true :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          candidate (.-testPrimaryTarget (make-root "fragment-1"))
          child (make-element {:attrs (assoc attrs "id" "foreign")})
          wrapper (make-element {})
          html "controlled OOB shape"
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 810 :system-time "2026-08-26T08:10:10Z"})]
      (aset wrapper "children" #js [child])
      (when (= mode "outerHTML")
        (if nested?
          (aset candidate "children" #js [wrapper])
          (let [original (.-getAttribute candidate)]
            (aset candidate "getAttribute" (fn [k] (get attrs k (original k)))))))
      (swap! (:parsed-responses document-fixture) assoc html
             (if (= mode "outerHTML") [candidate] [(if nested? wrapper child)]))
      (aset root "getAttribute" (fn [k] (if (= k "hx-swap") mode (old-attr k))))
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :xhr xhr :should-swap true
                                 :extra-detail {:serverResponse html}})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [mode attrs nested?]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root))))))

(deftest managed-replacement-refuses-global-preservation-effects-test
  (doseq [mode ["innerHTML" "outerHTML"]
          {:keys [attrs pantry? on-target? allowed?]}
          [{:attrs {"id" "ordinary"} :allowed? true}
           {:attrs {"hx-preserve" ""} :allowed? false}
           {:attrs {"id" "foreign" "hx-preserve" "true"} :allowed? false}
           {:attrs {"id" "foreign" "data-hx-preserve" "false"} :allowed? false}
           {:attrs {"hx-preserve" "true"} :on-target? true :allowed? false}
           {:attrs {"id" "--htmx-preserve-pantry--"} :allowed? false}
           {:pantry? true :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          candidate (.-testPrimaryTarget (make-root "fragment-1"))
          child (make-element {:attrs attrs})
          old-attr (.-getAttribute root)
          html "controlled preservation shape"
          requirement (progression/requirement
                       {:tx-id 808 :system-time "2026-08-26T08:10:08Z"})]
      (if (= mode "outerHTML")
        (if on-target?
          (let [original (.-getAttribute candidate)]
            (aset candidate "getAttribute" (fn [k] (get attrs k (original k)))))
          (aset candidate "children" #js [child]))
        nil)
      (swap! (:parsed-responses document-fixture) assoc html
             (if (= mode "outerHTML") [candidate] [child]))
      (aset (:document document-fixture) "getElementById"
            (fn [id] (when (and pantry? (= id "--htmx-preserve-pantry--")) child)))
      (aset root "getAttribute" (fn [k] (if (= k "hx-swap") mode (old-attr k))))
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :xhr xhr :should-swap true
                                 :extra-detail {:serverResponse html}})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [mode attrs pantry? on-target?]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root))))))

(deftest managed-acquisition-extension-boundary-test
  (doseq [{:keys [phase attrs location allowed?]}
          [{:phase :trigger :attrs {"hx-ext" "sse"} :allowed? true}
           {:phase :trigger :attrs {"hx-ext" "sse, debug"} :allowed? false}
           {:phase :trigger :location :ancestor :attrs {"data-hx-ext" "morph"} :allowed? false}
           {:phase :trigger :location :target :attrs {"hx-ext" "morph"} :allowed? false}
           {:phase :bind :attrs {"hx-ext" "morph"} :allowed? false}
           {:phase :load :location :ancestor :attrs {"hx-ext" "sse,ignore:debug"} :allowed? false}
           {:phase :swap :location :target :attrs {"data-hx-ext" "debug"} :allowed? false}
           {:phase :swap :location :existing-child :attrs {"hx-ext" "debug"} :allowed? false}
           {:phase :swap :attrs {"hx-ext" "sse", "data-hx-ext" "debug"} :allowed? false}
           {:phase :swap :attrs {"hx-ext" "sse, ignore:sse"} :allowed? true}
           {:phase :swap :location :incoming :attrs {"hx-ext" "debug"} :allowed? false}
           {:phase :swap :location :incoming :attrs {"data-hx-ext" "sse"} :allowed? true}]]
    (let [captures (atom 0)
          {:keys [runtime root htmx-fixture document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          target (.-testPrimaryTarget root)
          candidate (.-testPrimaryTarget (make-root "fragment-1"))
          html "controlled extension shape"
          requirement (progression/requirement
                       {:tx-id 809 :system-time "2026-08-26T08:10:09Z"})
          install! (fn []
                     (case location
                       :ancestor (aset root "parentElement" (make-element {:attrs attrs}))
                       :existing-child (aset target "children" #js [(make-element {:attrs attrs})])
                       :incoming (aset candidate "children" #js [(make-element {:attrs attrs})])
                       (let [element (if (= :target location) target root)
                             old (.-getAttribute element)]
                         (aset element "getAttribute" (fn [k] (get attrs k (old k)))))))]
      (aset xhr "getAllResponseHeaders" (constantly "Content-Type: text/html"))
      (when (= phase :trigger) (install!))
      (begin-refresh! runtime "fragment-1" requirement)
      (if (and (= phase :trigger) (not allowed?))
        (do (is (= 0 (count @(:calls htmx-fixture))))
            (is (nil? (core/pending-refresh runtime root))))
        (do
          (when (= phase :bind) (install!))
          (let [config (make-event "htmx:configRequest" {:elt root :extra-detail {:headers #js {}}})
                before (make-event "htmx:beforeRequest" {:elt root :xhr xhr})]
            (core/on-config-request! runtime (:event config))
            (core/on-before-request! runtime (:event before))
            (is (= (= phase :bind) @(:prevented? config)))
            (is (= (= phase :bind) @(:prevented? before))))
          (when-not (= phase :bind)
            (when (= phase :load) (install!))
            (let [load (make-event "htmx:beforeOnLoad" {:elt root :xhr xhr})]
              (core/on-before-on-load! runtime (:event load))
              (is (= (= phase :load) @(:prevented? load))))
            (when (= phase :swap) (install!))
            (swap! (:parsed-responses document-fixture) assoc html [candidate])
            (let [swap (make-event "htmx:beforeSwap"
                                   {:elt root :xhr xhr :should-swap true
                                    :extra-detail {:serverResponse html}})]
              (core/on-before-swap! runtime (:event swap))
              (is (= (not allowed?) @(:prevented? swap)))
              (is (= (if allowed? 1 0) @captures)))
            (when allowed? (after-swap! runtime root xhr))
            (after-request! runtime root xhr true))))
      (when-not (= phase :bind)
        (is (= (if allowed? #{} #{requirement})
               (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
        (is (nil? (core/active-request runtime root)))))))

(deftest managed-replacement-response-shape-test
  (doseq [{:keys [mode shape selection override response allowed?]}
          [{:shape :canonical :allowed? true}
           {:shape :whitespace :allowed? true}
           {:shape :empty :allowed? false}
           {:shape :wrong-id :allowed? false}
           {:shape :wrong-tag :allowed? false}
           {:shape :siblings :allowed? false}
           {:shape :text-sibling :allowed? false}
           {:shape :nested-duplicate :allowed? false}
           {:shape :canonical :selection {"hx-select" "#other"} :allowed? false}
           {:shape :canonical :selection {"data-hx-select" "#other"} :allowed? false}
           {:shape :canonical :override {:selectOverride "#other"} :allowed? false}
           {:shape :canonical :override {:select "#other"} :allowed? false}
           {:shape :canonical :response "<html><body>full</body></html>" :allowed? false}
           {:shape :canonical :response "<template></template>" :allowed? false}
           {:shape :canonical :override {:serverResponse nil} :allowed? false}
           {:mode "innerHTML" :shape :empty :allowed? true}
           {:mode "innerHTML" :shape :wrong-id :allowed? true}
           {:mode "innerHTML" :shape :canonical :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          candidate (.-testPrimaryTarget (make-root "fragment-1"))
          foreign (.-testPrimaryTarget (make-root "foreign"))
          duplicate (.-testPrimaryTarget (make-root "fragment-1"))
          text-node (fn [text] #js {:nodeType 3 :nodeValue text})
          nodes (case shape
                  :canonical [candidate]
                  :whitespace [(text-node "  ") candidate (text-node "\n")]
                  :empty []
                  :wrong-id [foreign]
                  :wrong-tag (do (aset candidate "localName" "span") [candidate])
                  :siblings [candidate foreign]
                  :text-sibling [candidate (text-node "extra")]
                  :nested-duplicate (do (aset candidate "children" #js [duplicate]) [candidate]))
          html (or response "test parsed shape")
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 806 :system-time "2026-08-26T08:10:06Z"})]
      (swap! (:parsed-responses document-fixture) assoc html nodes)
      (aset root "getAttribute" (fn [k] (if (= k "hx-swap") (or mode "outerHTML") (old-attr k))))
      (aset root "parentElement" (make-element {:attrs selection}))
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :xhr xhr :should-swap true
                                 :extra-detail (merge {:serverResponse html} override)})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [mode shape selection override response]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root))))))

(deftest managed-swap-requires-explicit-replacement-mode-test
  (doseq [{:keys [spec override default-style allowed?]}
          [{:spec "outerHTML" :allowed? true}
           {:spec "innerHTML" :allowed? true}
           {:spec "  innerHTML  swap:0ms settle:20ms " :allowed? true}
           {:spec "outerHTML" :override "innerHTML" :allowed? true}
           {:spec "innerHTML" :override "outerHTML" :allowed? true}
           {:spec "none" :allowed? false}
           {:spec "delete" :allowed? false}
           {:spec "beforebegin" :allowed? false}
           {:spec "afterend" :allowed? false}
           {:spec "beforeend" :allowed? false}
           {:spec "afterbegin" :allowed? false}
           {:spec "morph" :allowed? false}
           {:spec "OUTERHTML" :allowed? false}
           {:spec "swap:0ms" :default-style "delete" :allowed? false}
           {:spec "settle:20ms outerHTML" :default-style "outerHTML" :allowed? false}
           {:spec "outerHTML" :override "none" :allowed? false}
           {:spec "outerHTML" :override "afterend swap:0ms" :allowed? false}
           {:spec "innerHTML" :override "morph" :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root htmx-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 805 :system-time "2026-08-26T08:10:05Z"})]
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (aset root "getAttribute" (fn [name] (if (= name "hx-swap") spec (old-attr name))))
      (aset (:htmx htmx-fixture) "config" #js {:defaultSwapStyle (or default-style "innerHTML")})
      (let [fixture (make-event "htmx:beforeSwap"
                                {:elt root :target root :xhr xhr :should-swap true
                                 :extra-detail {:swapOverride override}})]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [spec override default-style]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root)))
      (is (= (if allowed? [true] [])
             (mapv :restore-issued? (vals (:continuity (core/state runtime)))))))))

(deftest managed-swap-refuses-request-side-oob-selection-test
  (doseq [{:keys [local parent grandparent allowed?]}
          [{:allowed? true}
           {:local {"hx-select-oob" "#foreign"} :allowed? false}
           {:local {"data-hx-select-oob" "#foreign:delete"} :allowed? false}
           {:parent {"hx-select-oob" "#foreign"} :allowed? false}
           {:grandparent {"data-hx-select-oob" "#foreign"} :allowed? false}
           {:local {"hx-select-oob" "unset"} :allowed? false}
           {:parent {"hx-select-oob" ""} :allowed? false}
           {:parent {"hx-select-oob" "#foreign" "hx-disinherit" "*"}
            :allowed? false}]]
    (let [captures (atom 0)
          {:keys [runtime root]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          old-attr (.-getAttribute root)
          requirement (progression/requirement
                       {:tx-id 802 :system-time "2026-08-26T08:10:02Z"})
          ancestor (make-element {:attrs parent})
          outer (make-element {:attrs grandparent})]
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      ;; Configuration can change after binding; check the live issuing chain.
      (aset root "getAttribute" (fn [name] (get local name (old-attr name))))
      (aset root "parentElement" ancestor)
      (aset ancestor "parentElement" outer)
      (let [fixture (before-swap! runtime root xhr)]
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str [local parent grandparent]))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures)))
      (when-not allowed?
        (after-request! runtime root xhr true)
        (is (= #{requirement}
               (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
        (is (nil? (core/active-request runtime root)))
        (is (empty? (:continuity (core/state runtime))))))))

(deftest managed-response-header-effects-are-refused-before-htmx-processing-test
  (doseq [[headers allowed?]
          [["Content-Type: text/html\r\nX-Gesso-Progression: opaque" true]
           ["" true]
           ["HX-Trigger: update" false]
           ["hx-trigger-after-swap: update" false]
           ["Hx-Trigger-After-Settle: update" false]
           ["HX-Location: /other" false]
           ["HX-Redirect: /other" false]
           ["HX-Refresh: true" false]
           ["HX-Retarget: #foreign" false]
           ["HX-Reswap: delete" false]
           ["HX-Reselect: #foreign" false]
           ["HX-Push: /other" false]
           ["HX-Push-Url: /other" false]
           ["HX-Replace-Url: /other" false]
           ["HX-Refresh: false" false]
           ["X-Other: HX-Trigger: update" false]
           [nil false]
           [:unreadable false]]]
    (let [captures (atom 0)
          {:keys [runtime root document-fixture]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          {unrelated :xhr} (make-xhr 200)
          requirement (progression/requirement
                       {:tx-id 804 :system-time "2026-08-26T08:10:04Z"})
          load-event (fn [x] (make-event "htmx:beforeOnLoad" {:elt root :xhr x}))]
      (aset xhr "getAllResponseHeaders"
            (fn [] (if (= :unreadable headers) (throw (js/Error. "unavailable")) headers)))
      (aset unrelated "getAllResponseHeaders" (constantly "HX-Redirect: /other"))
      (core/start! runtime)
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (let [handler (:handler (installed-listener document-fixture "htmx:beforeOnLoad"))
            other (load-event unrelated)
            fixture (load-event xhr)]
        (handler (:event other))
        (is (false? @(:prevented? other)))
        (handler (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (pr-str headers))
        (is (some? (core/active-request runtime root)))
        (is (zero? @captures)))
      ;; Even a subsequent swap callback cannot undo response refusal.
      (let [swap-event (before-swap! runtime root xhr)]
        (is (= (not allowed?) @(:prevented? swap-event)))
        (is (= (if allowed? 1 0) @captures)))
      (when allowed? (after-swap! runtime root xhr))
      (after-request! runtime root xhr true)
      (is (= (if allowed? #{} #{requirement})
             (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root)))
      (core/stop! runtime))))

(deftest managed-primary-target-must-be-the-exact-bound-inner-element-test
  (doseq [scenario [:normal :foreign :same-id :root :missing :replaced :duplicate :moved]]
    (let [captures (atom 0)
          {:keys [runtime root]}
          (runtime-fixture "fragment-1"
                           {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
          {xhr :xhr} (make-xhr 200)
          target (.-testPrimaryTarget root)
          foreign (make-element {})
          replacement (.-testPrimaryTarget (make-root "fragment-1"))
          requirement (progression/requirement
                       {:tx-id 803 :system-time "2026-08-26T08:10:03Z"})]
      (begin-refresh! runtime "fragment-1" requirement)
      (bind-request! runtime root xhr)
      (case scenario
        :replaced (do (aset replacement "parentElement" root)
                      (aset root "children" #js [replacement]))
        :duplicate (do (aset replacement "parentElement" root)
                       (aset root "children" #js [target replacement]))
        :moved (aset target "parentElement" foreign)
        nil)
      (let [actual (case scenario
                     :foreign foreign
                     :same-id replacement
                     :root root
                     :missing nil
                     :replaced replacement
                     target)
            fixture (make-event "htmx:beforeSwap"
                                {:elt root :xhr xhr :should-swap true
                                 :extra-detail {:target actual}})
            allowed? (= :normal scenario)]
        (core/on-before-swap! runtime (:event fixture))
        (is (= (not allowed?) @(:prevented? fixture)) (name scenario))
        (is (= allowed? (aget (:detail fixture) "shouldSwap")))
        (is (= (if allowed? 1 0) @captures))
        (when-not allowed?
          (after-request! runtime root xhr true)
          (is (= #{requirement}
                 (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
          (is (empty? (:continuity (core/state runtime)))))))))

(deftest replaced-target-refusal-retains-debt-for-new-request-test
  (let [captures (atom 0)
        {:keys [runtime root]} (runtime-fixture "fragment-1"
                                  {:continuity-capture! (fn [_] (swap! captures inc) #js {})})
        old (.-testPrimaryTarget root)
        current (.-testPrimaryTarget (make-root "fragment-1"))
        stale (:xhr (make-xhr 200)) fresh (:xhr (make-xhr 200))
        requirement (progression/requirement {:tx-id 805 :system-time "2026-08-26T08:10:05Z"})
        swap-event! (fn [xhr target]
                      (let [fixture (make-event "htmx:beforeSwap"
                                                {:elt root :xhr xhr :should-swap true
                                                 :extra-detail {:target target}})]
                        (core/on-before-swap! runtime (:event fixture))
                        fixture))]
    (begin-refresh! runtime "fragment-1" requirement)
    (bind-request! runtime root stale)
    (let [original (core/active-request runtime root)]
      (aset old "parentElement" (make-element {}))
      (aset current "parentElement" root)
      (aset root "children" #js [current])
      (aset root "testPrimaryTarget" current)
      (is @(-> (swap-event! stale old) :prevented?))
      (is (zero? @captures))
      (after-request! runtime root stale true)
      (is (= #{requirement} (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))
      (is (nil? (core/active-request runtime root)))
      (begin-refresh! runtime "fragment-1")
      (bind-request! runtime root fresh)
      (let [active (core/active-request runtime root)]
        (is (< (:request-generation original) (:request-generation active)))
        (is (= #{requirement} (:requirements active)))
        (is (not @(:prevented? (swap-event! fresh current))))
        (is (= 1 @captures))
        (after-swap! runtime root fresh)
        (after-request! runtime root fresh true)
        (is (nil? (core/active-request runtime root)))
        (is (empty? (get-in (core/state runtime) [:fragments "fragment-1" :queued-requirements])))))))

(deftest explicit-obsolete-target-refusal-preserves-both-advisories-test
  ;; Exercise the real core/shell/adapter path, with controlled HTMX/DOM
  ;; objects. A successful transport is not an admitted physical swap.
  (let [root (make-element {:fragment-id "panel"
                            :attrs {"hx-trigger" core/refresh-event-name
                                    "hx-swap" "outerHTML"
                                    core/acquisition-policy-attribute "explicit-refresh"}})
        control (make-element {:closest-root root
                               :attrs {core/refresh-control-attribute "panel"}})
        closest (.-closest control)
        _ (aset control "closest" (fn [selector]
                                    (if (= selector "button[data-gesso-live-refresh]")
                                      control (closest selector))))
        doc (make-document [root])
        htmx (make-htmx)
        captures (atom 0)
        runtime (core/create {:document (:document doc) :htmx (:htmx htmx)
                              :continuity-capture! (fn [_] (swap! captures inc) #js {})
                              :request-id-fn (id-generator "stale" "current")})
        a (progression/requirement {:tx-id 1801 :system-time "2026-08-29T05:00:01Z"})
        b (progression/requirement {:tx-id 1802 :system-time "2026-08-29T05:00:02Z"})
        original (.-testPrimaryTarget root)
        current (.-testPrimaryTarget (make-root "panel"))
        click! (fn [] (let [event (:event (make-event "click" {:target control}))]
                        (aset event "isTrusted" true)
                        (core/on-refresh-click! runtime event)))
        debt #(get-in (core/state runtime) [:fragments "panel"])
        trigger! #(js-obj "type" core/refresh-event-name "target" root
                          "detail" (:detail (last @(:calls htmx))))
        config! (fn [trigger target]
                  (let [headers #js {}
                        event (make-event "htmx:configRequest"
                                          {:elt root :target target
                                           :extra-detail {:headers headers :triggeringEvent trigger}})]
                    (core/on-config-request! runtime (:event event))
                    {:refused? @(:prevented? event)
                     :requirement (progression.http/decode-request-progression
                                   (aget headers progression.http/request-header-name))}))
        bind! (fn [trigger target]
                (let [xhr (:xhr (make-xhr 200))
                      detail {:elt root :target target :xhr xhr
                              :extra-detail {:requestConfig #js {:elt root :triggeringEvent trigger}}}
                      before (make-event "htmx:beforeRequest" detail)]
                  (aset xhr "getAllResponseHeaders" (constantly "Content-Type: text/html"))
                  (core/on-before-request! runtime (:event before))
                  (is (not @(:prevented? before)))
                  (core/on-before-send! runtime (:event (make-event "htmx:beforeSend" detail)))
                  xhr))]
    (core/notify-fragment! runtime "panel" a)
    (is (empty? @(:calls htmx)))
    (click!)
    (let [trigger-a (trigger!)
          _ (is (= {:refused? false :requirement a} (config! trigger-a original)))
          stale (bind! trigger-a original)
          stale-generation (:request-generation (core/active-request runtime root))]
      (core/notify-fragment! runtime "panel" b)
      ;; Headerless lifecycle debt is independent of versioned requirements.
      (core/notify-fragment! runtime "panel")
      (click!) ;; Busy click must not grant a successor.
      (is (= #{b} (:queued-requirements (debt))))
      (is (= 1 (count @(:calls htmx))))
      (aset original "parentElement" nil)
      (aset current "parentElement" root)
      (aset root "children" #js [current])
      (aset root "testPrimaryTarget" current)
      (let [swap (make-event "htmx:beforeSwap" {:elt root :target original :xhr stale :should-swap true})]
        (core/on-before-swap! runtime (:event swap))
        (is @(:prevented? swap))
        (is (false? (aget (:detail swap) "shouldSwap")))
        (is (zero? @captures)))
      (after-request! runtime root stale true)
      (is (nil? (:inflight (debt))))
      (is (nil? (core/active-request runtime root)))
      (is (nil? (core/pending-refresh runtime root)))
      (is (= #{a b} (:queued-requirements (debt))))
      (is (true? (:queued-advisory? (debt))))
      (is (empty? (:continuity (core/state runtime))))
      (is (= 1 (count @(:calls htmx))))
      (click!)
      (let [trigger-b (trigger!)
            _ (is (= {:refused? true :requirement nil} (config! trigger-a current)))
            _ (is (= {:refused? false :requirement (progression/compose a b)}
                     (config! trigger-b current)))
            fresh (bind! trigger-b current)
            active (core/active-request runtime root)]
        (is (< stale-generation (:request-generation active)))
        (is (= #{a b} (:requirements active)))
        ;; A late terminal observation of the refused request cannot finish
        ;; the new one or discard either outstanding requirement.
        (after-request! runtime root stale true)
        (is (= active (core/active-request runtime root)))
        (is (not @(:prevented? (before-swap! runtime root fresh))))
        (is (= 1 @captures))
        (after-swap! runtime root fresh)
        (after-request! runtime root fresh true)
        (is (nil? (core/active-request runtime root)))
        (is (empty? (:queued-requirements (debt))))
        (is (false? (:queued-advisory? (debt))))
        (is (= 2 (count @(:calls htmx))))))))

(deftest managed-request-rejects-foreign-target-before-binding-test
  (let [{:keys [runtime root]} (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)
        foreign (.-testPrimaryTarget (make-root "fragment-1"))
        config (make-event "htmx:configRequest" {:elt root :target foreign})
        before (make-event "htmx:beforeRequest" {:elt root :target foreign :xhr xhr})]
    (begin-refresh! runtime "fragment-1")
    (core/on-config-request! runtime (:event config))
    (core/on-before-request! runtime (:event before))
    (is @(:prevented? config))
    (is @(:prevented? before))
    (is (some? (core/pending-refresh runtime root)))
    (is (nil? (core/active-request runtime root)))))

(deftest after-swap-correlates-original-target-even-after-outerhtml-replacement-test
  (let [{:keys [runtime root]} (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)
        original (.-testPrimaryTarget root)
        replacement (.-testPrimaryTarget (make-root "fragment-1"))]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (before-swap! runtime root xhr)
    (aset original "parentElement" nil)
    (aset replacement "parentElement" root)
    (aset root "children" #js [replacement])
    (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap"
                                                    {:elt replacement :xhr xhr :target replacement})))
    (is (false? (get-in (core/state runtime) [:fragments "fragment-1" :inflight :adopted?])))
    (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap"
                                                    {:elt replacement :xhr xhr :target original})))
    (is (true? (get-in (core/state runtime) [:fragments "fragment-1" :inflight :adopted?])))))

(deftest ordinary-managed-swap-captures-and-restores-continuity-without-owning-semantics-test
  (let [captures (atom [])
        restores (atom [])
        releases (atom [])
        {:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:continuity-capture!
          (fn [context]
            (swap! captures conj context)
            #js {:snapshot "opaque"})
          :continuity-restore!
          (fn [context]
            (swap! restores conj context)
            true)
          :continuity-release!
          (fn [context]
            (swap! releases conj context)
            true)})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (let [fixture (before-swap! runtime root xhr)]
      (is (false? @(:prevented? fixture)))
      (is (= 1 (count @captures)))
      (is (= 1 (:continuity (shell/resource-counts (core/shell-runtime runtime))))))
    (after-swap! runtime root xhr)
    (is (= 1 (count @restores)))
    (is (= 0 (:continuity (shell/resource-counts (core/shell-runtime runtime)))))
    (is (empty? @releases))))

(deftest default-core-continuity-is-shell-owned-and-completes-through-adapter-test
  (async done
    (let [{:keys [runtime root]}
          (runtime-fixture "fragment-1")
          {xhr :xhr} (make-xhr 200)]
      (begin-refresh! runtime "fragment-1")
      (bind-request! runtime root xhr)
      (let [fixture (before-swap! runtime root xhr)
            physical-resources
            (vals (:continuity
                   (shell/resources (core/shell-runtime runtime))))
            resource (first physical-resources)]
        (is (false? @(:prevented? fixture)))
        (is (= 1 (count physical-resources)))
        (is (continuity/resource? resource))
        ;; The fake root has no continuity metadata. The real default runtime
        ;; still returns an opaque disabled resource rather than a sentinel or
        ;; semantic value.
        (is (false? (:enabled? resource))))

      (core/on-before-send! runtime (:event (make-event "htmx:beforeSend" {:elt root :xhr xhr})))
      (after-swap! runtime root xhr)

      ;; continuity/restore! returns a Promise even for disabled resources.
      ;; The shell alone translates its completion into the exact adapter slot
      ;; completion and releases physical ownership.
      (js/setTimeout
       (fn []
         (try
           (is (= 0
                  (:continuity
                   (shell/resource-counts (core/shell-runtime runtime)))))
           (is (empty? (:continuity (core/state runtime))))
           (done)
           (catch :default error
             (is false (str "async assertion failed: " (.-message error)))
             (done))))
       0))))

(deftest authoritative-candidate-is-installed-only-after-adapter-approved-swap-and-after-swap-test
  (let [candidate* (atom {:scope :request/id-1
                          :basis :basis-1})
        installed (atom [])
        {:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:authoritative-from-event (fn [_] @candidate*)
          :handlers
          {:authoritative/installed
           (fn [{:keys [effect]}]
             (swap! installed conj effect))}})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (before-swap! runtime root xhr)
    (is (nil? (adapter/authoritative-frontier
               (core/state runtime)
               :request/id-1)))
    (after-swap! runtime root xhr)
    (is (= {:basis :basis-1}
           (adapter/authoritative-frontier
            (core/state runtime)
            :request/id-1)))
    (is (= [{:scope :request/id-1
             :basis :basis-1
             :fragment-id "fragment-1"
             :request-generation
             (:request-generation (core/active-request runtime root))}]
           @installed))))

(deftest nonmonotone-authoritative-candidate-is-physically-prevented-test
  (let [candidate* (atom {:scope :request/id-1
                          :basis :basis-1})
        {:keys [runtime root]}
        (runtime-fixture
         "fragment-1"
         {:authoritative-from-event (fn [_] @candidate*)})
        {xhr-a :xhr} (make-xhr 200)
        {xhr-b :xhr} (make-xhr 200)]
    ;; Establish basis-1.
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr-a)
    (before-swap! runtime root xhr-a)
    (after-swap! runtime root xhr-a)
    (after-request! runtime root xhr-a true)

    ;; A distinct opaque basis without an exact progression witness cannot win.
    (reset! candidate* {:scope :request/id-1
                        :basis :basis-2})
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr-b)
    (let [fixture (before-swap! runtime root xhr-b)]
      (is (true? @(:prevented? fixture)))
      (is (false? (aget (:detail fixture) "shouldSwap")))
      (is (= {:basis :basis-1}
             (adapter/authoritative-frontier
              (core/state runtime)
              :request/id-1))))))

;; =============================================================================
;; Exact XHR correlation / re-entry
;; =============================================================================

(deftest queued-refresh-started-during-after-request-is-not-erased-by-old-cleanup-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        requirement-a
        (progression/requirement
         {:tx-id 201
          :system-time "2026-08-26T08:10:01Z"})
        requirement-b
        (progression/requirement
         {:tx-id 202
          :system-time "2026-08-26T08:10:02Z"})
        {xhr-a :xhr} (make-xhr 200)
        {xhr-b :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1" requirement-a)
    (bind-request! runtime root xhr-a)

    ;; While A is active, invalidate again. Adapter queues instead of starting B.
    (begin-refresh! runtime "fragment-1" requirement-b)
    (is (nil? (core/pending-refresh runtime root)))

    ;; Completing A synchronously emits the next :fragment/refresh. Core must not
    ;; let cleanup for A erase B's new pending generation.
    (after-request! runtime root xhr-a true)
    (let [pending-b (core/pending-refresh runtime root)]
      (is (some? pending-b))
      (is (= #{requirement-a requirement-b} (:requirements pending-b))))

    (bind-request! runtime root xhr-b)
    (is (= "request-2"
           (:request-id (core/active-request runtime root))))))

(deftest queued-progression-requirements-become-next-config-request-header-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        basis-a {:tx-id 101
                 :system-time "2026-08-26T08:00:01Z"}
        basis-b {:tx-id 102
                 :system-time "2026-08-26T08:00:02Z"}
        basis-c {:tx-id 103
                 :system-time "2026-08-26T08:00:03Z"}
        requirement-a (progression/requirement basis-a)
        requirement-b (progression/requirement basis-b)
        requirement-c (progression/requirement basis-c)
        {xhr-a :xhr} (make-xhr 200)
        headers-a (js-obj)
        headers-b (js-obj)]
    ;; Generation A owns only requirement A, and configRequest carries exactly A.
    (begin-refresh! runtime "fragment-1" requirement-a)
    (is (true?
         (core/on-config-request!
          runtime
          (:event
           (make-event
            "htmx:configRequest"
            {:elt root
             :target root
             :extra-detail {:headers headers-a}})))))
    (is (= requirement-a
           (progression.http/decode-request-progression
            (aget headers-a progression.http/request-header-name))))
    (bind-request! runtime root xhr-a)

    ;; B and C arrive while A is active. They must remain queued, and must not
    ;; leak backward into A's already-configured physical request.
    (begin-refresh! runtime "fragment-1" requirement-b)
    (begin-refresh! runtime "fragment-1" requirement-c)
    (is (nil? (core/pending-refresh runtime root)))
    (is (= #{requirement-b requirement-c}
           (get-in (core/state runtime)
                   [:fragments "fragment-1" :queued-requirements])))
    (is (= requirement-a
           (progression.http/decode-request-progression
            (aget headers-a progression.http/request-header-name))))

    ;; Completing A promotes the complete queued set into one new generation.
    ;; With no observed swap, the next configRequest must carry A+B+C,
    ;; preserving the uncovered active requirement as well as queued debt.
    (after-request! runtime root xhr-a true)
    (let [pending-b (core/pending-refresh runtime root)
          expected (progression/compose requirement-a requirement-b requirement-c)]
      (is (= #{requirement-a requirement-b requirement-c}
             (:requirements pending-b)))
      (is (true?
           (core/on-config-request!
            runtime
            (:event
             (make-event
              "htmx:configRequest"
              {:elt root
               :target root
               :extra-detail {:headers headers-b}})))))
      (is (= expected
             (progression.http/decode-request-progression
              (aget headers-b progression.http/request-header-name))))
      (is (= #{basis-a basis-b basis-c}
             (:bases
              (progression.http/decode-request-progression
               (aget headers-b progression.http/request-header-name)))))
      (is (= pending-b (core/pending-refresh runtime root))
          "Configuring the next physical request must not consume generation B."))))

(deftest late-xhr-callback-from-request-a-cannot-fail-newer-request-b-on-same-root-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        queued-requirement
        (progression/requirement
         {:tx-id 301
          :system-time "2026-08-26T08:20:01Z"})
        {xhr-a :xhr} (make-xhr 200)
        {xhr-b :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr-a)
    (begin-refresh! runtime "fragment-1" queued-requirement)
    (after-request! runtime root xhr-a true)
    (bind-request! runtime root xhr-b)

    (let [active-b (core/active-request runtime root)
          late-a
          (:event
           (make-event
            "htmx:sendError"
            {:elt root
             :target root
             :xhr xhr-a}))]
      (is (true? (core/on-request-failed! runtime late-a)))
      (is (= active-b (core/active-request runtime root)))
      (is (= (:request-id active-b)
             (get-in (core/state runtime)
                     [:fragments "fragment-1" :inflight :request-id]))))))

(deftest request-failure-removes-only-the-exact-current-physical-correlation-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 500)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (is (some? (core/active-request runtime root)))
    (core/on-request-failed!
     runtime
     (:event
      (make-event
       "htmx:responseError"
       {:elt root
        :target root
        :xhr xhr})))
    (is (nil? (core/active-request runtime root)))
    (is (nil? (get-in (core/state runtime)
                      [:fragments "fragment-1" :inflight])))

    ;; Duplicate afterRequest for the same XHR is now unrelated/stale physically.
    (after-request! runtime root xhr false)
    (is (nil? (core/active-request runtime root)))))

;; =============================================================================
;; DOM cleanup / semantic retirement
;; =============================================================================

(deftest before-cleanup-retires-root-and-nested-managed-fragments-test
  (let [child-root (make-root "child")
        parent-root (make-root "parent" [child-root])
        document-fixture (make-document [parent-root child-root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)
          :request-id-fn (id-generator "p" "c")})]
    (begin-refresh! runtime "parent")
    (begin-refresh! runtime "child")
    (is (some? (get-in (core/state runtime) [:fragments "parent"])))
    (is (some? (get-in (core/state runtime) [:fragments "child"])))

    (core/on-before-cleanup!
     runtime
     (:event
      (make-event
       "htmx:beforeCleanupElement"
       {:elt parent-root
        :target parent-root})))

    (is (nil? (get-in (core/state runtime) [:fragments "parent"])))
    (is (nil? (get-in (core/state runtime) [:fragments "child"])))
    (is (nil? (core/pending-refresh runtime parent-root)))
    (is (nil? (core/pending-refresh runtime child-root)))))

(deftest cleanup-of-active-fragment-aborts-exact-xhr-and-retires-fragment-test
  (let [{:keys [runtime root]}
        (runtime-fixture "fragment-1")
        {xhr :xhr aborted? :aborted?} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (core/on-before-cleanup!
     runtime
     (:event
      (make-event
       "htmx:beforeCleanupElement"
       {:elt root
        :target root})))
    (is (true? @aborted?))
    (is (nil? (core/active-request runtime root)))
    (is (nil? (get-in (core/state runtime)
                      [:fragments "fragment-1"])))))

;; =============================================================================
;; Listener ownership / diagnostics
;; =============================================================================

(deftest start-installs-each-documented-listener-once-and-stop-removes-it-test
  (let [root (make-root "fragment-1")
        document-fixture (make-document [root])
        htmx-fixture (make-htmx)
        runtime
        (core/create
         {:document (:document document-fixture)
          :htmx (:htmx htmx-fixture)})]
    (is (identical? runtime (core/start! runtime)))
    (is (identical? runtime (core/start! runtime)))
    (is (= (count core/listener-specs)
           (count @(:added document-fixture))))
    (is (= (set (map first core/listener-specs))
           (set (map first @(:added document-fixture)))))
    (is (true? (:started? (core/diagnostics runtime))))

    (is (= :stopped (core/stop! runtime)))
    (is (= (count core/listener-specs)
           (count @(:removed document-fixture))))
    (is (= (set @(:added document-fixture))
           (set @(:removed document-fixture))))
    (is (false? (:started? (core/diagnostics runtime))))))

(deftest diagnostics-never-expose-dom-htmx-or-xhr-host-resources-test
  (let [capture-fn (fn [_runtime _root _target _box] :captured)
        restore-fn (fn [_runtime _root _target _box _state] :restored)
        {:keys [runtime root document-fixture htmx-fixture]}
        (runtime-fixture
         "fragment-1"
         {:continuity-options
          {:boxes
           {:diagnostic-only-name
            {:capture capture-fn
             :restore restore-fn}}}})
        {xhr :xhr} (make-xhr 200)]
    (begin-refresh! runtime "fragment-1")
    (bind-request! runtime root xhr)
    (let [diagnostics (core/diagnostics runtime)]
      (is (false? (deep-identical? diagnostics root)))
      (is (false? (deep-identical? diagnostics xhr)))
      (is (false? (deep-identical? diagnostics (:document document-fixture))))
      (is (false? (deep-identical? diagnostics (:htmx htmx-fixture))))
      (is (false? (deep-identical? diagnostics capture-fn)))
      (is (false? (deep-identical? diagnostics restore-fn)))
      (is (= (continuity/diagnostics (core/continuity-runtime runtime))
             (:continuity diagnostics)))
      (is (contains? (set (get-in diagnostics
                                  [:continuity :registered-box-types]))
                     "diagnostic-only-name"))
      (is (adapter/state? (core/state runtime))))))

;; =============================================================================
;; Shared document-event observation seam
;; =============================================================================

(defn- installed-listener
  [document-fixture event-name]
  (some (fn [[name handler capture? :as registration]]
          (when (= event-name name)
            {:handler handler
             :capture? capture?
             :registration registration}))
        @(:added document-fixture)))

(deftest event-observer-seam-uses-only-core-owned-document-listeners-test
  (let [document-fixture (make-document [])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        seen (atom [])]
    (is (= :optimistic/config
           (core/register-event-observer!
            runtime
            "htmx:configRequest"
            :optimistic/config
            #(swap! seen conj %))))
    (is (= {"htmx:configRequest" #{:optimistic/config}}
           (core/event-observers runtime)))
    (is (empty? @(:added document-fixture))
        "Registering a physical observer must not acquire a document listener.")

    (core/start! runtime)
    (is (= (count core/listener-specs)
           (count @(:added document-fixture))))
    (let [{:keys [handler capture?]}
          (installed-listener document-fixture "htmx:configRequest")
          event (js-obj)]
      (is (fn? handler))
      (is (false? capture?))
      (is (true? (handler event)))
      (is (= 1 (count @seen)))
      (is (identical? event (first @seen))))

    (is (= :optimistic/config
           (core/unregister-event-observer!
            runtime
            "htmx:configRequest"
            :optimistic/config)))
    (is (empty? (core/event-observers runtime)))
    (is (= (count core/listener-specs)
           (count @(:added document-fixture)))
        "Removing an observer must not alter Core's document-listener ownership.")
    (core/stop! runtime)))

(deftest observer-replacement-is-exactly-keyed-by-event-and-owner-test
  (let [document-fixture (make-document [])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        seen (atom [])
        old-handler #(swap! seen conj [:old %])
        new-handler #(swap! seen conj [:new %])]
    (core/register-event-observer!
     runtime "htmx:beforeSend" :optimistic/send old-handler)
    (core/register-event-observer!
     runtime "htmx:beforeSend" :optimistic/send new-handler)
    (core/register-event-observer!
     runtime "htmx:configRequest" :optimistic/send old-handler)
    (is (= {"htmx:beforeSend" #{:optimistic/send}
            "htmx:configRequest" #{:optimistic/send}}
           (core/event-observers runtime)))

    (core/start! runtime)
    (let [event (js-obj)]
      ((:handler (installed-listener document-fixture "htmx:beforeSend")) event)
      (is (= 1 (count @seen)))
      (is (= :new (ffirst @seen)))
      (is (identical? event (second (first @seen)))))

    (core/unregister-event-observer!
     runtime "htmx:beforeSend" :optimistic/send)
    (is (= {"htmx:configRequest" #{:optimistic/send}}
           (core/event-observers runtime))
        "Removing one event/owner pair must not remove the same owner from another event.")
    (core/stop! runtime)))

(deftest observer-delivery-snapshots-registration-for-the-current-browser-event-test
  (let [document-fixture (make-document [])
        htmx-fixture (make-htmx)
        runtime (core/create {:document (:document document-fixture)
                              :htmx (:htmx htmx-fixture)})
        calls (atom {:a 0 :b 0 :c 0})
        c-handler (fn [_] (swap! calls update :c inc))]
    (core/register-event-observer!
     runtime
     "htmx:beforeSend"
     :a
     (fn [_]
       (swap! calls update :a inc)
       (core/unregister-event-observer! runtime "htmx:beforeSend" :b)
       (core/register-event-observer! runtime "htmx:beforeSend" :c c-handler)))
    (core/register-event-observer!
     runtime "htmx:beforeSend" :b
     (fn [_] (swap! calls update :b inc)))

    (core/start! runtime)
    (let [handler (:handler (installed-listener document-fixture "htmx:beforeSend"))]
      (handler (js-obj))
      (is (= {:a 1 :b 1 :c 0} @calls)
          "Observer mutation during delivery must affect only later browser events.")
      (is (= {"htmx:beforeSend" #{:a :c}}
             (core/event-observers runtime)))

      (handler (js-obj))
      (is (= {:a 2 :b 1 :c 1} @calls)))
    (core/stop! runtime)))

(deftest observers-run-before-core-request-normalization-test
  (let [{:keys [runtime root document-fixture]} (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)
        observed (atom nil)]
    (begin-refresh! runtime "fragment-1")
    (let [generation (request-generation runtime root)]
      (core/register-event-observer!
       runtime
       "htmx:beforeRequest"
       :optimistic/correlation
       (fn [event]
         (reset! observed
                 {:same-event? (identical? event event)
                  :pending (core/pending-refresh runtime root)
                  :active (core/active-request runtime root)})))
      (core/start! runtime)
      (let [fixture (make-event "htmx:beforeRequest"
                                {:elt root
                                 :target root
                                 :xhr xhr})]
        (is (true?
             ((:handler (installed-listener document-fixture "htmx:beforeRequest"))
              (:event fixture))))
        (is (= generation
               (get-in @observed [:pending :request-generation])))
        (is (nil? (:active @observed))
            "The observer must run before Core consumes the pending refresh.")
        (is (nil? (core/pending-refresh runtime root)))
        (is (= generation
               (:request-generation (core/active-request runtime root))))))
    (core/stop! runtime)))

(deftest observer-exception-fails-before-core-built-in-normalization-test
  (let [{:keys [runtime root document-fixture]} (runtime-fixture "fragment-1")
        {xhr :xhr} (make-xhr 200)
        fixture (make-event "htmx:beforeRequest"
                            {:elt root
                             :target root
                             :xhr xhr})]
    (begin-refresh! runtime "fragment-1")
    (let [generation (request-generation runtime root)]
      (core/register-event-observer!
       runtime
       "htmx:beforeRequest"
       :failing/integration
       (fn [event]
         (.preventDefault event)
         (throw (ex-info "observer failed" {:owner :failing/integration}))))
      (core/start! runtime)
      (is (some?
           (thrown
            #((:handler (installed-listener document-fixture "htmx:beforeRequest"))
              (:event fixture)))))
      (is (true? @(:prevented? fixture)))
      (is (= generation
             (:request-generation (core/pending-refresh runtime root)))
          "Core built-in request normalization must not run after an observer failure.")
      (is (nil? (core/active-request runtime root))))
    (core/stop! runtime)))

(deftest event-observer-diagnostics-expose-identities-not-callbacks-test
  (let [{:keys [runtime]} (runtime-fixture "fragment-1")
        handler-a (fn [_] :a)
        handler-b (fn [_] :b)]
    (core/register-event-observer!
     runtime "htmx:configRequest" :optimistic/config handler-a)
    (core/register-event-observer!
     runtime "htmx:beforeSend" :optimistic/send handler-b)
    (let [diagnostics (core/diagnostics runtime)]
      (is (= {"htmx:configRequest" #{:optimistic/config}
              "htmx:beforeSend" #{:optimistic/send}}
             (:event-observers diagnostics)))
      (is (false? (deep-identical? diagnostics handler-a)))
      (is (false? (deep-identical? diagnostics handler-b))))))

(deftest event-observer-registration-validates-the-owned-listener-contract-test
  (let [{:keys [runtime]} (runtime-fixture "fragment-1")]
    (is (= :unsupported-observed-event
           (error-kind
            #(core/register-event-observer! runtime "click" :x identity))))
    (is (= :invalid-observer-id
           (error-kind
            #(core/register-event-observer!
              runtime "htmx:configRequest" "x" identity))))
    (is (= :invalid-callable
           (error-kind
            #(core/register-event-observer!
              runtime "htmx:configRequest" :x :not-a-function))))))

(deftest selected-response-witness-gates-swap-and-debt-discharge-test
  (doseq [scenario [:missing :wrong-scope :wrong-minimum :changed-body :no-xhr :no-replacement :adopted]]
    (let [retained (atom [])
          {:keys [runtime root]} (runtime-fixture "panel" {:response-progression? true
                                                            :read-retained-minimum (constantly nil)
                                                            :record-adopted-minimum! #(swap! retained conj [%1 %2 %3])})
          minimum (progression/requirement :basis-a)
          witness {:version 1 :fragment-id "panel" :basis :basis-b :minimum minimum
                   :advances [(progression/advance :basis-a :basis-b)]}
          witness (case scenario
                    :wrong-scope (assoc witness :fragment-id "other")
                    :wrong-minimum (assoc witness :minimum nil :advances [])
                    witness)
          xhr (:xhr (make-xhr 200))
          original (.-testPrimaryTarget root)]
      (aset xhr "getResponseHeader"
            (fn [name] (when (and (= name progression.http/response-header-name)
                                  (not= :missing scenario))
                         (progression.http/encode-response-witness witness))))
      (aset xhr "responseText" (if (= :changed-body scenario) "other" "<div id=\"panel\"></div>"))
      (begin-refresh! runtime "panel" minimum)
      (bind-request! runtime root xhr)
      (let [swap (before-swap! runtime root (when-not (= :no-xhr scenario) xhr))
            allowed? (contains? #{:no-replacement :adopted} scenario)]
        (is (= (not allowed?) @(:prevented? swap)))
        (is (nil? (adapter/authoritative-frontier (core/state runtime) "panel")))
        (when (= :adopted scenario)
          (let [replacement (.-testPrimaryTarget (make-root "panel"))]
            (aset original "parentElement" nil)
            (aset replacement "parentElement" root)
            (aset root "children" #js [replacement])
            (aset root "testPrimaryTarget" replacement)))
        (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap" {:elt root :target original})))
        (is (false? (get-in (core/state runtime) [:fragments "panel" :inflight :adopted?])))
        (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap" {:elt root :target original :xhr xhr})))
        (is (= (= :adopted scenario) (get-in (core/state runtime) [:fragments "panel" :inflight :adopted?])))
        (is (= (if (= :adopted scenario) [["panel" minimum :basis-b]] []) @retained))
        (after-request! runtime root xhr true)
        (is (= (if (= :adopted scenario) #{} #{minimum})
               (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))
        (when (= :adopted scenario)
          (is (= {:basis :basis-b} (adapter/authoritative-frontier (core/state runtime) "panel")))
          (begin-refresh! runtime "panel")
          (let [headers #js {}]
            (core/on-config-request! runtime (:event (make-event "htmx:configRequest" {:elt root :extra-detail {:headers headers}})))
            (is (= (progression/requirement :basis-b)
                   (progression.http/decode-request-progression (aget headers progression.http/request-header-name))))))))))

(deftest retained-minimum-restores-through-original-acquisition-policy
  (doseq [policy ["automatic" "explicit-refresh"]]
    (let [root (make-element {:fragment-id "panel"
                              :attrs {"hx-trigger" core/refresh-event-name
                                      "hx-swap" "outerHTML"
                                      core/acquisition-policy-attribute policy}})
          document (make-document [root])
          htmx (make-htmx)
          minimum (progression/requirement :old)
          runtime (core/create {:document (:document document) :htmx (:htmx htmx)
                                :response-progression? true
                                :read-retained-minimum (fn [id] (when (= id "panel") minimum))
                                :record-adopted-minimum! (fn [& _] (throw (js/Error. "not adopted")))})]
      (core/start! runtime)
      (is (nil? (adapter/authoritative-frontier (core/state runtime) "panel")))
      (if (= policy "automatic")
        (do (is (= 1 (count @(:calls htmx))))
            (is (= #{minimum} (:requirements (core/pending-refresh runtime root)))))
        (do (is (empty? @(:calls htmx)))
            (is (= #{minimum} (get-in (core/state runtime) [:fragments "panel" :queued-requirements])))))
      (core/stop! runtime))))

(deftest retained-minimum-storage-refusal-fails-start-closed
  (let [root (make-managed-root "panel")
        document (make-document [root])
        htmx (make-htmx)
        runtime (core/create {:document (:document document) :htmx (:htmx htmx)
                              :response-progression? true
                              :read-retained-minimum (fn [_] (throw (js/Error. "storage refused")))
                              :record-adopted-minimum! (fn [& _] nil)})]
    (is (some? (thrown #(core/start! runtime))))
    (is (false? @(:started? runtime)))
    (is (empty? @(:calls htmx)))
    (is (empty? @(:listeners runtime)))))

(deftest fresh-core-restores-retained-minimum-after-abandoned-read
  (let [values (atom {})
        storage #js {:getItem #(get @values %) :setItem #(swap! values assoc %1 %2)}
        slot "test-minimum"
        a (progression/requirement :a)
        b (progression/requirement :b)
        new-runtime (fn []
                      (let [root (make-managed-root "panel")
                            document (make-document [root])
                            htmx (make-htmx)
                            runtime (core/create
                                     {:document (:document document) :htmx (:htmx htmx)
                                      :response-progression? true
                                      :read-retained-minimum (fn [_] (checkpoint/read-minimum storage slot))
                                      :record-adopted-minimum! (fn [_ minimum basis]
                                                                 (checkpoint/retain-adopted-basis! storage slot minimum basis))})]
                        (core/start! runtime)
                        [runtime root htmx]))]
    (checkpoint/retain-minimum! storage slot a)
    (let [[first-runtime first-root] (new-runtime)]
      (is (= #{a} (:requirements (core/pending-refresh first-runtime first-root))))
      (core/stop! first-runtime))
    (is (= a (checkpoint/read-minimum storage slot)))
    (let [[successor root htmx] (new-runtime)
          xhr (:xhr (make-xhr 200))
          original (.-testPrimaryTarget root)
          witness {:version 1 :fragment-id "panel" :basis :c :minimum a
                   :advances [(progression/advance :a :c)]}]
      (is (= #{a} (:requirements (core/pending-refresh successor root))))
      (is (nil? (adapter/authoritative-frontier (core/state successor) "panel")))
      (aset xhr "getResponseHeader" (fn [_] (progression.http/encode-response-witness witness)))
      (aset xhr "responseText" "<div id=\"panel\"></div>")
      (let [trigger #js {:type core/refresh-event-name :target root
                         :detail (:detail (first @(:calls htmx)))}
            headers #js {}
            config (make-event "htmx:configRequest" {:elt root :extra-detail {:triggeringEvent trigger :headers headers}})
            detail {:elt root :xhr xhr :extra-detail {:requestConfig (:detail config)}}
            before (make-event "htmx:beforeRequest" detail)]
        (core/on-config-request! successor (:event config))
        (is (not @(:prevented? config)))
        (is (= a (progression.http/decode-request-progression (aget headers progression.http/request-header-name))))
        ;; A newer retained minimum is not part of the already configured wire.
        (checkpoint/retain-minimum! storage slot b)
        (core/on-before-request! successor (:event before))
        (is (not @(:prevented? before)))
        (is (some? (core/active-request successor root)))
        (core/on-before-send! successor (:event (make-event "htmx:beforeSend" detail))))
      (is (false? @(:prevented? (before-swap! successor root xhr))))
      (let [replacement (.-testPrimaryTarget (make-root "panel"))]
        (aset original "parentElement" nil)
        (aset replacement "parentElement" root)
        (aset root "children" #js [replacement])
        (aset root "testPrimaryTarget" replacement))
      (core/on-after-swap! successor (:event (make-event "htmx:afterSwap" {:elt root :target original :xhr xhr})))
      (is (= (progression/requirement-from-bases [:b :c]) (checkpoint/read-minimum storage slot)))
      (after-request! successor root xhr true)
      (core/stop! successor))
    (let [[third-runtime root] (new-runtime)]
      (is (= #{(progression/requirement-from-bases [:b :c])}
             (:requirements (core/pending-refresh third-runtime root))))
      (is (nil? (adapter/authoritative-frontier (core/state third-runtime) "panel")))
      (core/stop! third-runtime))))

(deftest initial-document-floor-requires-the-selected-owner
  (let [wire (progression.http/encode-initial-document "panel" :page)
        root (fn [value] (make-element {:fragment-id "panel"
                                        :attrs {"hx-trigger" core/refresh-event-name
                                                progression.http/initial-document-attribute value}}))
        valid (root wire)]
    (is (= (progression/requirement :page)
           (core/initial-document-minimum! (:document (make-document [valid])) "panel")))
    (doseq [roots [[] [(root nil)] [(root "malformed")] [valid (root wire)]
                   [(root (progression.http/encode-initial-document "foreign" :page))]
                   [(make-root "panel")]]]
      (is (some? (thrown #(core/initial-document-minimum! (:document (make-document roots)) "panel")))))
    (aset valid "children" #js [])
    (is (some? (thrown #(core/initial-document-minimum! (:document (make-document [valid])) "panel"))))))

(deftest initial-document-floor-is-not-an-installed-frontier
  (let [floor (progression/requirement :page)
        retained (progression/requirement :prior)
        minimum (progression/compose floor retained)
        {:keys [runtime root]} (runtime-fixture "panel" {:response-progression? true
                                                         :initial-document-minima {"panel" floor}
                                                         :read-retained-minimum (constantly retained)
                                                         :record-adopted-minimum! (fn [& _] nil)})
        headers #js {}
        xhr (:xhr (make-xhr 200))
        original (.-testPrimaryTarget root)
        witness {:version 1 :fragment-id "panel" :basis :new :minimum minimum
                 :advances [(progression/advance :page :new) (progression/advance :prior :new)]}]
    (is (nil? (adapter/authoritative-frontier (core/state runtime) "panel")))
    (begin-refresh! runtime "panel")
    (let [config (make-event "htmx:configRequest" {:elt root :extra-detail {:headers headers}})]
      (core/on-config-request! runtime (:event config))
      (is (= minimum (progression.http/decode-request-progression (aget headers progression.http/request-header-name))))
      (aset xhr "getResponseHeader" (fn [_] (progression.http/encode-response-witness witness)))
      (aset xhr "responseText" "<div id=\"panel\"></div>")
      (bind-request! runtime root xhr (:detail config)))
    (is (false? @(:prevented? (before-swap! runtime root xhr))))
    (is (nil? (adapter/authoritative-frontier (core/state runtime) "panel")))
    (let [replacement (.-testPrimaryTarget (make-root "panel"))]
      (aset original "parentElement" nil)
      (aset replacement "parentElement" root)
      (aset root "children" #js [replacement])
      (aset root "testPrimaryTarget" replacement))
    (core/on-after-swap! runtime (:event (make-event "htmx:afterSwap" {:elt root :target original :xhr xhr})))
    (is (= {:basis :new} (adapter/authoritative-frontier (core/state runtime) "panel")))
    (after-request! runtime root xhr true)
    (begin-refresh! runtime "panel")
    (let [headers #js {}]
      (core/on-config-request! runtime (:event (make-event "htmx:configRequest" {:elt root :extra-detail {:headers headers}})))
      (is (= (progression/requirement-from-bases [:prior :new])
             (progression.http/decode-request-progression (aget headers progression.http/request-header-name)))))))

(deftest initial-document-minima-are-strict-only
  (doseq [options [{:initial-document-minima {"panel" (progression/requirement :a)}}
                   {:response-progression? true :initial-document-minima {"panel" nil}}
                   {:response-progression? true :initial-document-minima {"panel" (progression/requirement-from-bases [:a :b])}}]]
    (is (some? (thrown #(core/create options))))))

(deftest strict-request-minimum-requires-exact-configured-carrier
  (doseq [scenario [:missing-config :different-config :replaced-headers
                    :changed-header :removed-header :duplicate-header :missing-xhr
                    :valid :valid-without-minimum]]
    (let [{:keys [runtime root]} (runtime-fixture "panel" {:response-progression? true})
          minimum (when-not (= :valid-without-minimum scenario) (progression/requirement :a))
          headers #js {}
          config (make-event "htmx:configRequest" {:elt root :extra-detail {:headers headers}})
          xhr (:xhr (make-xhr 200))
          header progression.http/request-header-name]
      (if minimum (begin-refresh! runtime "panel" minimum) (begin-refresh! runtime "panel"))
      (when-not (= :missing-config scenario)
        (core/on-config-request! runtime (:event config))
        (is (not @(:prevented? config))))
      (case scenario
        :replaced-headers (aset (:detail config) "headers" (js/Object.assign #js {} headers))
        :changed-header (aset headers header (progression.http/encode-request-progression (progression/requirement :other)))
        :removed-header (js-delete headers header)
        :duplicate-header (aset headers "Gesso-Live-Progression" (aget headers header))
        nil)
      (let [before (make-event "htmx:beforeRequest"
                               {:elt root :xhr (when-not (= :missing-xhr scenario) xhr)
                                :extra-detail {:requestConfig (if (= :different-config scenario)
                                                                (js/Object.assign #js {} (:detail config))
                                                                (:detail config))}})
            allowed? (contains? #{:valid :valid-without-minimum} scenario)]
        (core/on-before-request! runtime (:event before))
        (is (= (not allowed?) @(:prevented? before)) (name scenario))
        (is (= allowed? (some? (core/active-request runtime root))))
        (is (= (not allowed?) (some? (core/pending-refresh runtime root))))))))

(deftest strict-config-refuses-unowned-header-and-repeated-configuration
  (doseq [scenario [:canonical :alias :repeat :missing-headers]]
    (let [{:keys [runtime root]} (runtime-fixture "panel" {:response-progression? true})
          headers #js {}
          minimum (progression/requirement :a)
          config! (fn [headers] (make-event "htmx:configRequest" {:elt root :extra-detail {:headers headers}}))]
      (begin-refresh! runtime "panel" minimum)
      (case scenario
        :canonical (aset headers progression.http/request-header-name "foreign")
        :alias (aset headers "Gesso-Live-Progression" "foreign")
        :repeat (core/on-config-request! runtime (:event (config! #js {})))
        nil)
      (let [config (config! (when-not (= :missing-headers scenario) headers))]
        (is (= :invalid-progression-request-configuration
               (error-kind #(core/on-config-request! runtime (:event config)))))
        (is @(:prevented? config))
        (is (some? (core/pending-refresh runtime root)))
        (is (nil? (core/active-request runtime root)))))))
