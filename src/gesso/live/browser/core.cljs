(ns gesso.live.browser.core
  "Thin HTMX/browser normalization boundary for Gesso Live.

   Semantic browser state lives in gesso.live.browser.adapter. Imperative
   effect execution and opaque host resources live in gesso.live.browser.shell.
   This namespace owns only the physical integration between documented HTMX
   lifecycle observations and those two layers.

   In particular, core owns:

   - locating the stable Gesso Live fragment root associated with an HTMX event
   - correlating one adapter-issued fragment request generation with one
     physical HTMX request
   - normalizing HTMX lifecycle callbacks into plain adapter events
   - physically allowing/cancelling HTMX requests and swaps when the adapter
     requests that disposition
   - triggering an HTMX-owned refresh from :fragment/refresh effects
   - translating fragment removal into :fragment/retire
   - exposing a small explicit invalidation entry point for SSE/other wakeups
   - turning browser recovery boundaries into advisory managed-fragment repair
   - installing/removing the documented browser listeners on their native
     Document/Window owners

   It deliberately does not:

   - decide whether a request, swap, callback, or basis is current
   - compare authoritative bases or progression requirements
   - advance Choreo machines directly
   - own optimistic policy
   - own continuity semantics
   - retain raw DOM/HTMX/XHR objects in AdapterState
   - issue XMLHttpRequest/fetch directly
   - recreate HTMX request, target, swap, include, or synchronization behavior
   - treat lifecycle recovery as authoritative progression evidence

   Physical request correlation is intentionally outside AdapterState. A stable
   fragment root may temporarily be associated with adapter generation data and
   an XHR object in WeakMaps, but those host values are used only to normalize
   later HTMX callbacks. The adapter remains the sole semantic arbiter.

   The adapter emits :fragment/refresh. Core responds by asking HTMX to trigger
   `gesso:live-refresh` on the stable fragment root. Core never synthesizes an
   HTTP request itself.

   Browser lifecycle recovery follows the same rule. `online`, persisted
   `pageshow`, and foreground `visibilitychange` are advisory evidence that the
   browser may have missed invalidations. Core therefore notifies AdapterState
   for each currently managed root; AdapterState still owns generation and
   single-flight/coalescing semantics.

   Continuity defaults to one per-core physical gesso.live.browser.continuity
   runtime. That runtime captures/restores only browser-local presentation
   state; adapter generation ownership and semantic completion remain in
   adapter/shell. Applications may configure the physical runtime or replace
   individual continuity handler seams without changing the adapter protocol."
  (:require
   [gesso.live.wire-edn :as wire-edn]
   [clojure.string :as str]
   [gesso.live.acquisition :as acquisition]
   [gesso.live.browser.continuity :as continuity]
   [gesso.live.browser.shell :as shell]
   [gesso.live.progression :as progression]
   [gesso.live.progression.http :as progression.http]))

;; =============================================================================
;; Public identity / browser vocabulary
;; =============================================================================

(def runtime-version
  "3.2.0-dev")

(def runtime-type
  :gesso.live.browser.core/runtime)

(def fragment-attribute
  "data-gesso-live-fragment")

(def fragment-selector
  (str "[" fragment-attribute "]"))

(def refresh-event-name
  "gesso:live-refresh")

(def acquisition-policy-attribute
  "data-gesso-live-acquisition-policy")

(def refresh-control-attribute
  "data-gesso-live-refresh")

(def invalidated-event-name
  "gesso:live-invalidated")

(def invalidation-listener-attribute
  "data-gesso-live-invalidation")

(def sse-before-message-event-name
  "htmx:sseBeforeMessage")

(def sse-open-event-name
  "htmx:sseOpen")

(def managed-request-marker
  "gesso-live-managed-request")

(def failure-event-types
  #{"htmx:responseError"
    "htmx:sendError"
    "htmx:timeout"
    "htmx:abort"})

(def listener-specs
  "Document-owned lifecycle events observed by the browser core.

   Core remains the single owner of Document/HTMX listener registration.
   Higher browser realizations may register read/write event observers through
   register-event-observer! without installing competing document listeners.

   `visibilitychange` is included here because its native owner is Document.
   Window-owned recovery events (`online` and `pageshow`) are deliberately
   registered separately and are not part of the shared HTMX observer seam."
  [["htmx:configRequest" :config-request]
   ["htmx:beforeRequest" :before-request]
   ["htmx:beforeSend" :before-send]
   ["htmx:beforeOnLoad" :before-on-load]
   ["htmx:beforeSwap" :before-swap]
   ["htmx:afterSwap" :after-swap]
   ["htmx:afterRequest" :after-request]
   ["htmx:responseError" :request-failed]
   ["htmx:sendError" :request-failed]
   ["htmx:timeout" :request-failed]
   ["htmx:abort" :request-failed]
   ["htmx:beforeCleanupElement" :before-cleanup]
   [sse-before-message-event-name :sse-before-message]
   [sse-open-event-name :sse-open]
   [invalidated-event-name :invalidated]
   ["click" :refresh-click]
   ["visibilitychange" :visibility-change]])

(def window-lifecycle-listener-specs
  "Window-owned advisory convergence-repair events.

   These do not expose a generic raw-event observation seam. They exist only to
   re-enter the managed fragment adapter after browser lifecycle boundaries
   where advisory invalidations may have been missed."
  [["online" :online]
   ["pageshow" :pageshow]])

(def option-keys
  #{:document
    :htmx
    :request-id-fn
    :authoritative-from-event
    :response-progression?
    :initial-document-minima
    :read-retained-minimum
    :record-adopted-minimum!
    :handlers
    :continuity-options
    :continuity-capture!
    :continuity-restore!
    :continuity-release!
    :shell-options})

(def protected-handler-kinds
  "Physical effects whose implementation belongs to this HTMX normalization
   boundary and cannot be replaced by application handlers."
  #{:fragment/refresh
    :htmx/allow-request
    :htmx/cancel-request
    :htmx/allow-swap
    :htmx/cancel-swap
    :continuity/capture
    :continuity/restore
    :continuity/release})

;; =============================================================================
;; Errors / validation
;; =============================================================================

(defn- core-error
  ([kind message data]
   (core-error kind message data nil))
  ([kind message data cause]
   (ex-info
    message
    (merge
     {:error/type :gesso.live.browser.core/error
      :error/kind kind}
     data)
    cause)))

(defn- require-map!
  [label value]
  (when-not (map? value)
    (throw
     (core-error
      :invalid-map
      (str label " must be a map.")
      {:label label
       :value value})))
  value)

(defn- require-callable!
  [label value]
  (when-not (fn? value)
    (throw
     (core-error
      :invalid-callable
      (str label " must be callable.")
      {:label label
       :value value})))
  value)

(defn- require-optional-callable!
  [label value]
  (when (some? value)
    (require-callable! label value))
  value)

(defn- check-option-keys!
  [options]
  (let [unknown (seq (remove option-keys (keys options)))]
    (when unknown
      (throw
       (core-error
        :unknown-options
        "Gesso Live browser core options contain unsupported keys."
        {:unknown-keys (set unknown)
         :allowed-keys option-keys}))))
  options)

(defn- require-nonblank-string!
  [label value]
  (when-not (and (string? value)
                 (not (str/blank? value)))
    (throw
     (core-error
      :invalid-string
      (str label " must be a non-blank string.")
      {:label label
       :value value})))
  value)

;; =============================================================================
;; Small browser helpers
;; =============================================================================

(defn event-detail
  [event]
  (when event
    (.-detail event)))

(defn detail-field
  [event field]
  (when-let [detail (event-detail event)]
    (aget detail field)))

(defn event-type
  [event]
  (some-> event .-type str))

(defn xhr-from-event
  [event]
  (detail-field event "xhr"))

(defn request-successful?
  "Normalize HTMX request success without treating HTTP status as semantic
   command success. This function says only whether the physical HTTP request
   completed successfully enough for HTMX."
  [event]
  (let [detail (event-detail event)
        explicit (when detail
                   (aget detail "successful"))
        xhr (when detail
              (aget detail "xhr"))
        status (when xhr
                 (.-status xhr))]
    (if (boolean? explicit)
      explicit
      (boolean
       (and (number? status)
            (<= 200 status 399))))))

(defn failure-reason
  "Return a transport/lifecycle reason only. It is not a domain outcome."
  [event]
  (case (event-type event)
    "htmx:responseError" :http/response-error
    "htmx:sendError" :http/send-error
    "htmx:timeout" :http/timeout
    "htmx:abort" :http/aborted
    :http/request-failed))

(defn prevent-event!
  [event]
  (when-let [prevent-default (some-> event .-preventDefault)]
    (when (= "function"
             (js* "typeof ~{}" prevent-default))
      (.call prevent-default event)))
  false)

(defn cancel-swap-event!
  "Physically suppress one HTMX swap."
  [event]
  (when-let [detail (event-detail event)]
    (aset detail "shouldSwap" false))
  (prevent-event! event)
  false)

(defn- node-element?
  [value]
  (boolean
   (and value
        (= 1 (.-nodeType value)))))

(defn- element-attr
  [element name]
  (when (node-element? element)
    (.getAttribute element name)))

(defn fragment-id-from-root
  [root]
  (some-> (element-attr root fragment-attribute)
          str
          not-empty))

(defn fragment-root?
  [element]
  (boolean
   (and (node-element? element)
        (some? (fragment-id-from-root element)))))

(defn managed-fragment-root?
  "Return true when root is a Gesso-managed fragment whose HTMX request path
   is owned by the adapter.

   Managed server markup deliberately gives the stable root one request trigger:
   gesso:live-refresh. Legacy fragments with direct sse:* triggers therefore do
   not enter this path while migration is in progress."
  [root]
  (boolean
   (and (fragment-root? root)
        (= refresh-event-name
           (some-> (element-attr root "hx-trigger")
                   str
                   str/trim)))))

(defn invalidation-listener?
  "Return true when element is the non-swapping SSE listener owned by one
   managed fragment. The attribute value is the logical fragment id."
  [element]
  (boolean
   (and (node-element? element)
        (some-> (element-attr element invalidation-listener-attribute)
                str
                not-empty))))

(defn fragment-root-from-element
  "Return the nearest stable Gesso Live fragment root for element."
  [element]
  (cond
    (fragment-root? element)
    element

    (node-element? element)
    (let [closest (.-closest element)]
      (when (= "function"
               (js* "typeof ~{}" closest))
        (.call closest element fragment-selector)))

    :else
    nil))

(defn event-elements
  "Candidate physical elements carried by documented HTMX event shapes."
  [event]
  (let [candidates [(detail-field event "elt")
                    (detail-field event "target")
                    (when event (.-target event))]]
    (reduce
     (fn [result candidate]
       (if (and (node-element? candidate)
                (not-any? #(identical? % candidate) result))
         (conj result candidate)
         result))
     []
     candidates)))

(defn fragment-root-from-event
  "Resolve the stable behavior-owning fragment root associated with an HTMX
   lifecycle event. Returns nil for unrelated HTMX traffic."
  [event]
  (some fragment-root-from-element
        (event-elements event)))

(defn- nested-fragment-roots
  [element]
  (if-not (node-element? element)
    []
    (let [nested
          (try
            (vec (array-seq (.querySelectorAll element fragment-selector)))
            (catch :default _
              []))]
      (if (fragment-root? element)
        (into [element]
              (remove #(identical? element %))
              nested)
        nested))))

;; =============================================================================
;; Default host seams
;; =============================================================================

(defn- default-document
  []
  js/document)

(defn- default-htmx
  []
  (aget js/window "htmx"))

(defn- default-request-id
  []
  (str (random-uuid)))

(defn- default-authoritative-from-event
  [_event]
  nil)

;; =============================================================================
;; Core runtime construction / accessors
;; =============================================================================

(defn core?
  [value]
  (and (map? value)
       (= runtime-type
          (:gesso.live.browser.core/type value))))

(defn require-core!
  [value]
  (when-not (core? value)
    (throw
     (core-error
      :invalid-runtime
      "Expected a Gesso Live browser core runtime."
      {:value value})))
  value)

(defn shell-runtime
  [runtime]
  (:shell (require-core! runtime)))

(defn continuity-runtime
  "Return this core runtime's physical continuity runtime."
  [runtime]
  (:continuity (require-core! runtime)))

(defn state
  [runtime]
  (shell/state (shell-runtime runtime)))

(declare event-observers)

(defn diagnostics
  "Plain diagnostics. WeakMap/XHR/DOM/Window resources are deliberately absent."
  [runtime]
  (let [runtime (require-core! runtime)]
    {:gesso.live.browser.core/type runtime-type
     :gesso.live.browser.core/version runtime-version
     :started? @(:started? runtime)
     :event-observers (event-observers runtime)
     :continuity (continuity/diagnostics (:continuity runtime))
     :shell (shell/diagnostics (:shell runtime))}))

;; =============================================================================
;; Shared document-event observation seam
;; =============================================================================

(defn event-observers
  "Return event-name -> observer-id set for registered physical observers."
  [runtime]
  (let [runtime (require-core! runtime)]
    (into {}
          (keep (fn [[event-name observers]]
                  (when (seq observers)
                    [event-name (set (keys observers))])))
          @(:event-observers runtime))))

(defn register-event-observer!
  "Register one observer on an event already owned by Core's Document listener
   set.

   Window-only lifecycle repair, trusted Refresh clicks and response admission
   are framework-owned and not exposed through this raw-event observer seam."
  [runtime event-name observer-id handler]
  (let [runtime (require-core! runtime)
        event-name (require-nonblank-string!
                    "Browser core observed event name"
                    event-name)
        supported (disj (set (map first listener-specs)) "click" "htmx:beforeOnLoad")]
    (when-not (contains? supported event-name)
      (throw
       (core-error
        :unsupported-observed-event
        "Browser core observer event is not part of the supported listener contract."
        {:event-name event-name
         :supported-events supported})))
    (when-not (keyword? observer-id)
      (throw
       (core-error
        :invalid-observer-id
        "Browser core observer id must be a keyword."
        {:observer-id observer-id})))
    (require-callable! "Browser core event observer" handler)
    (swap! (:event-observers runtime)
           update event-name
           (fnil assoc {})
           observer-id
           handler)
    observer-id))

(defn unregister-event-observer!
  "Remove exactly one observer owned by observer-id from event-name."
  [runtime event-name observer-id]
  (let [runtime (require-core! runtime)]
    (swap! (:event-observers runtime)
           (fn [observers]
             (let [event-observers'
                   (dissoc (get observers event-name {}) observer-id)]
               (if (seq event-observers')
                 (assoc observers event-name event-observers')
                 (dissoc observers event-name)))))
    observer-id))

(defn- notify-event-observers!
  [runtime event-name event]
  (doseq [[_ handler] (get @(:event-observers runtime) event-name {})]
    (handler event))
  true)

(defn- option-document
  [options]
  (or (:document options)
      (default-document)))

(defn- option-htmx
  [options]
  (or (:htmx options)
      (default-htmx)))

(defn- document-window
  "Return the Window naturally associated with this runtime's Document.

   Custom host-independent Documents may intentionally have no defaultView; in
   that case Window-only lifecycle listeners are simply unavailable while all
   Document/HTMX behavior remains testable."
  [document]
  (when document
    (.-defaultView document)))

(defn- htmx-trigger!
  [runtime root event-name detail]
  (let [htmx (:htmx runtime)
        trigger (when htmx
                  (aget htmx "trigger"))]
    (when-not (= "function"
                 (js* "typeof ~{}" trigger))
      (throw
       (core-error
        :missing-htmx-trigger
        "Managed Gesso Live fragment refresh requires window.htmx.trigger."
        {:event-name event-name
         :fragment-id (fragment-id-from-root root)})))
    (.call trigger htmx root event-name detail)))

(defn- fragment-roots
  [runtime]
  (let [document (:document runtime)]
    (if document
      (try
        (vec (array-seq (.querySelectorAll document fragment-selector)))
        (catch :default _
          []))
      [])))

(defn- managed-fragment-roots
  [runtime]
  (filterv managed-fragment-root?
           (fragment-roots runtime)))

(defn- fragment-root-by-id
  [runtime fragment-id]
  (some
   (fn [root]
     (when (= fragment-id
              (fragment-id-from-root root))
       root))
   (fragment-roots runtime)))

(defn- explicit-refresh-root?
  [root]
  (and (managed-fragment-root? root)
       (= "explicit-refresh" (element-attr root acquisition-policy-attribute))))

(defn- unique-current-root?
  [runtime root]
  (let [id (fragment-id-from-root root)
        matches (filterv #(= id (fragment-id-from-root %)) (fragment-roots runtime))]
    (and (= 1 (count matches)) (identical? root (first matches)))))

(defn- primary-target
  "Resolve the single replaceable direct child of the stable owner. The
   canonical panel declares its logical fragment id on that child. Never
   infer mutation authority from a selector or an id on a foreign element."
  [root]
  (let [id (fragment-id-from-root root)
        matches (when id
                  (filterv #(and (node-element? %)
                                 (= id (element-attr % "id"))
                                 (identical? root (.-parentElement %)))
                           (array-seq (.-children root))))]
    (when (= 1 (count matches))
      (first matches))))

(defn initial-document-minimum!
  "Read the selected page's floor from its unique stable managed owner.
   Never seed AdapterState's installed authority from initial HTML."
  [document fragment-id]
  (let [runtime {:document document}
        root (fragment-root-by-id runtime fragment-id)]
    (when-not (and root (unique-current-root? runtime root)
                   (managed-fragment-root? root) (primary-target root))
      (throw (core-error :invalid-initial-document-owner
                         "Initial progression requires a unique managed owner and target." {})))
    (progression.http/decode-initial-document
     fragment-id (element-attr root progression.http/initial-document-attribute))))

(defn- admitted-extension-declarations?
  "Only the pinned SSE extension is supported by this managed acquisition
   profile. Inspect both spellings without trusting ignore/inheritance to
   suppress an otherwise unqualified extension. A name is not proof of the
   registered implementation: the host must retain the trusted SSE asset."
  [element]
  (every? (fn [attribute]
            (acquisition/extension-declaration? (element-attr element attribute)))
          ["hx-ext" "data-hx-ext"]))

(defn- admitted-extension-subtree?
  [element]
  (every? admitted-extension-declarations?
          (tree-seq node-element? #(array-seq (.-children %)) element)))

(defn- admitted-acquisition-extensions?
  [root]
  (and (loop [element root]
         (if (node-element? element)
           (and (admitted-extension-declarations? element)
                (recur (.-parentElement element)))
           true))
       (if-let [target (primary-target root)]
         (admitted-extension-subtree? target)
         true)))

(defn- acquisition-policy
  [root]
  (case (element-attr root acquisition-policy-attribute)
    (nil "automatic") :automatic
    "explicit-refresh" :explicit-refresh
    nil))

(defn- managed-acquisition-candidate?
  [root]
  (and (fragment-root? root)
       (or (managed-fragment-root? root)
           (= refresh-event-name (some-> (element-attr root "data-hx-trigger") str/trim))
           (some? (element-attr root acquisition-policy-attribute)))))

(defn- current-acquisition-owner?
  [runtime root]
  (let [owner (get @(:acquisition-owners runtime) (fragment-id-from-root root))]
    (and owner
         (identical? root (:root owner))
         (= (:policy owner) (acquisition-policy root))
         (unique-current-root? runtime root))))

(defn- admit-acquisition-owner!
  "Policy is immutable for an admitted physical owner lifetime. Replacement
   requires retiring the old root, then admitting a fresh root. No grant or
   debt is transferred across potentially different disclosure scopes."
  [runtime root]
  (let [id (fragment-id-from-root root)
        policy (acquisition-policy root)
        owner (get @(:acquisition-owners runtime) id)]
    (when (and policy (unique-current-root? runtime root)
               (not (.has (:retired-acquisition-roots runtime) root)))
      (if owner
        (current-acquisition-owner? runtime root)
        (do (swap! (:acquisition-owners runtime) assoc id {:root root :policy policy
                                                            :managed? (boolean (managed-acquisition-candidate? root))})
            true)))))

(defn- weak-get
  [^js weak-map key]
  (when (and weak-map key)
    (.get weak-map key)))

(defn- weak-set!
  [^js weak-map key value]
  (.set weak-map key value)
  value)

(defn- weak-delete!
  [^js weak-map key]
  (when (and weak-map key)
    (.delete weak-map key)))

(defn- delete-if-same!
  "Identity-safe physical cleanup."
  [^js weak-map key expected]
  (when (and key
             (identical? expected
                         (weak-get weak-map key)))
    (weak-delete! weak-map key))
  nil)

(defn- matching-active-request
  [runtime root effect-data]
  (let [record (weak-get (:active-requests runtime) root)]
    (when (and record
               (= (:fragment-id effect-data)
                  (:fragment-id record))
               (= (:request-generation effect-data)
                  (:request-generation record))
               (= (:request-id effect-data)
                  (:request-id record)))
      record)))

(defn fence-command-read!
  "Refuse a correlated managed GET already in flight at command handoff.
   Its terminal callback still retires the read and retains unadopted debt.
   A later read owns a different record and is not fenced by this call."
  [runtime target-id]
  (let [runtime (require-core! runtime)]
    (when-let [root (fragment-root-by-id runtime target-id)]
      (when-let [record (weak-get (:active-requests runtime) root)]
        (when (and (:grant record) (current-acquisition-owner? runtime root))
          (reset! (:response-refused? record) true)))))
  nil)

(defn- unsettled-optimistic-target?
  [runtime target-id]
  (let [s (state runtime)
        execution-id (get-in s [:targets target-id :execution-id])]
    (contains? #{:awaiting-provisional :provisional}
               (get-in s [:optimistic execution-id :status]))))

(defn- register-active-request!
  [runtime root record]
  (weak-set! (:active-requests runtime) root record)
  (when-let [xhr (:xhr record)]
    (weak-set! (:requests-by-xhr runtime)
               xhr
               {:root root
                :record record}))
  record)

(defn- unregister-active-request!
  [runtime root record]
  (delete-if-same! (:active-requests runtime) root record)
  (when-let [xhr (:xhr record)]
    (when-let [entry (weak-get (:requests-by-xhr runtime) xhr)]
      (when (identical? record (:record entry))
        (weak-delete! (:requests-by-xhr runtime) xhr))))
  nil)

(defn- active-request-from-event
  "Resolve the exact physical managed request represented by an HTMX event."
  [runtime event]
  (let [xhr (xhr-from-event event)]
    (if xhr
      (when-let [{:keys [root record]}
                 (weak-get (:requests-by-xhr runtime) xhr)]
        (when (identical? record
                          (weak-get (:active-requests runtime) root))
          {:root root
           :record record}))
      (when-let [root (fragment-root-from-event event)]
        (when-let [record (weak-get (:active-requests runtime) root)]
          {:root root
           :record record})))))

(defn- abort-xhr!
  [xhr]
  (when xhr
    (let [abort (.-abort xhr)]
      (when (= "function"
               (js* "typeof ~{}" abort))
        (.call abort xhr))))
  true)

(defn- physical-event
  [physical]
  (:event physical))

(defn- physical-root
  [physical]
  (:fragment-root physical))

(defn- abandon-pending-refresh!
  [runtime shell-runtime root pending]
  (when (identical? pending (weak-get (:pending-refreshes runtime) root))
    (delete-if-same! (:pending-refreshes runtime) root pending)
    (shell/dispatch! shell-runtime
                     {:event :fragment/refresh-unbound
                      :fragment-id (:fragment-id pending)
                      :request-generation (:request-generation pending)})))

(defn- built-in-handlers
  [runtime options shell-ref]
  (let [continuity-handlers (continuity/handlers (:continuity runtime))
        capture! (or (:continuity-capture! options)
                     (:continuity-capture! continuity-handlers))
        restore! (or (:continuity-restore! options)
                     (:continuity-restore! continuity-handlers))
        release! (or (:continuity-release! options)
                     (:continuity-release! continuity-handlers))]
    {:fragment/refresh
     (fn [{:keys [effect physical]}]
       (let [fragment-id (:fragment-id effect)
             root (or (fragment-root-by-id runtime fragment-id)
                      (:root (get @(:acquisition-owners runtime) fragment-id))
                      (throw
                       (core-error
                        :missing-fragment-root
                        "Adapter requested refresh for a fragment root that is not present."
                        {:fragment-id fragment-id
                         :effect effect})))
             explicit? (explicit-refresh-root? root)
             grant (when (managed-acquisition-candidate? root) (js-obj))
             pending (cond-> {:fragment-id fragment-id
                              :request-generation (:request-generation effect)
                              :requirements (set (:requirements effect))}
                       grant (assoc :grant grant)
                       (:response-progression? runtime) (assoc :configured-request (atom nil)))
             detail (clj->js {:fragmentId fragment-id
                              :requestGeneration (:request-generation effect)})]
         (if-not (and (current-acquisition-owner? runtime root)
                      (admitted-acquisition-extensions? root)
                      (or (not explicit?) (identical? root (physical-root physical))))
           (do (shell/dispatch! @shell-ref
                                {:event :fragment/refresh-unbound
                                 :fragment-id fragment-id
                                 :request-generation (:request-generation effect)})
               :owner-not-current)
           (do
             (when grant (aset detail "gessoRefreshGrant" grant))
             (weak-set! (:pending-refreshes runtime) root pending)
             (try
               (htmx-trigger!
                runtime
                root
                refresh-event-name
                detail)
               ;; Both policies require immediate managed trigger binding.
               ;; Cancellation or a missing listener must not strand a generation.
               (.then (js/Promise.resolve nil)
                      (fn [_] (abandon-pending-refresh! runtime @shell-ref root pending)))
               :triggered
               (catch :default error
                 (if (identical? pending (weak-get (:pending-refreshes runtime) root))
                   (do (abandon-pending-refresh! runtime @shell-ref root pending)
                       (.warn js/console "Gesso managed refresh trigger failed." error)
                       :failed)
                   (do (delete-if-same! (:pending-refreshes runtime) root pending)
                       (throw error)))))))))

     :htmx/allow-request
     (fn [{:keys [physical]}]
       (when-let [disposition (:disposition physical)]
         (reset! disposition :allowed))
       :allowed)

     :htmx/cancel-request
     (fn [{:keys [effect physical]}]
       (when-let [disposition (:disposition physical)]
         (reset! disposition :cancelled))
       (when-let [event (physical-event physical)]
         (prevent-event! event))
       (let [root (or (physical-root physical)
                      (fragment-root-by-id runtime (:fragment-id effect)))]
         (when-let [record (and root
                                (matching-active-request runtime root effect))]
           (abort-xhr! (:xhr record))))
       :cancelled)

     :htmx/allow-swap
     (fn [{:keys [physical]}]
       (when-let [disposition (:disposition physical)]
         (reset! disposition :allowed))
       :allowed)

     :htmx/cancel-swap
     (fn [{:keys [physical]}]
       (when-let [disposition (:disposition physical)]
         (reset! disposition :cancelled))
       (when-let [event (physical-event physical)]
         (cancel-swap-event! event))
       :cancelled)

     :continuity/capture
     (fn [context]
       (capture! context))

     :continuity/restore
     (fn [context]
       (restore! context))

     :continuity/release
     (fn [context]
       (release! context))}))

(defn create
  "Create one HTMX/browser normalization runtime.

   The returned value owns one shell runtime plus only physical correlation
   WeakMaps and listener registrations. No raw browser object enters the shell's
   AdapterState."
  ([]
   (create nil))
  ([options]
   (let [options (or options {})
         _ (require-map! "Browser core options" options)
         _ (check-option-keys! options)
         _ (when (and (contains? options :response-progression?)
                      (not (boolean? (:response-progression? options))))
             (throw (core-error :invalid-response-progression-option
                                "Response progression selection must be boolean." {})))
         initial-minima (get options :initial-document-minima {})
         _ (when-not (and (map? initial-minima)
                          (every? (fn [[id minimum]]
                                    (and (string? id) (not (str/blank? id))
                                         (progression/requirement? minimum)
                                         (= 1 (count (progression/required-bases minimum)))))
                                  initial-minima)
                          (or (empty? initial-minima) (true? (:response-progression? options))))
             (throw (core-error :invalid-initial-document-minima
                                "Initial document minima require strict response progression and singleton floors." {})))
         _ (doseq [key [:read-retained-minimum :record-adopted-minimum!]]
             (require-optional-callable! (str key) (get options key)))
         _ (when (and (some #(contains? options %) [:read-retained-minimum :record-adopted-minimum!])
                      (not (and (true? (:response-progression? options))
                                (:read-retained-minimum options)
                                (:record-adopted-minimum! options))))
             (throw (core-error :invalid-retained-minimum-options
                                "Retained progression requires both callbacks and strict response progression." {})))
         request-id-fn (or (:request-id-fn options)
                           default-request-id)
         authoritative-from-event
         (or (:authoritative-from-event options)
             default-authoritative-from-event)
         custom-handlers (or (:handlers options) {})
         _ (require-map! "Browser core handlers" custom-handlers)
         _ (require-callable! "Browser core :request-id-fn" request-id-fn)
         _ (require-callable! "Browser core :authoritative-from-event"
                              authoritative-from-event)
         continuity-options (or (:continuity-options options) {})
         _ (require-map! "Browser core :continuity-options" continuity-options)
         continuity-runtime (continuity/create continuity-options)
         _ (require-optional-callable! "Browser core :continuity-capture!"
                                       (:continuity-capture! options))
         _ (require-optional-callable! "Browser core :continuity-restore!"
                                       (:continuity-restore! options))
         _ (require-optional-callable! "Browser core :continuity-release!"
                                       (:continuity-release! options))
         collisions (seq (filter protected-handler-kinds
                                 (keys custom-handlers)))
         _ (when collisions
             (throw
              (core-error
               :protected-handler-override
               "Application handlers may not replace framework-owned HTMX or continuity effect handlers."
               {:effect-kinds (set collisions)})))
         shell-options (or (:shell-options options) {})
         _ (require-map! "Browser core :shell-options" shell-options)
         _ (when (contains? shell-options :handlers)
             (throw
              (core-error
               :nested-shell-handlers
               "Supply shell effect handlers through browser core :handlers."
               {})))
         runtime-base
         {:gesso.live.browser.core/type runtime-type
          :document (option-document options)
          :htmx (option-htmx options)
          :request-id-fn request-id-fn
          :authoritative-from-event authoritative-from-event
          :response-progression? (true? (:response-progression? options))
          :initial-document-minima initial-minima
          :read-retained-minimum (:read-retained-minimum options)
          :record-adopted-minimum! (:record-adopted-minimum! options)
          :continuity continuity-runtime
          :acquisition-owners (atom {})
          :retired-acquisition-roots (js/WeakSet.)
          :retired-acquisition-xhrs (js/WeakSet.)
          :pending-refreshes (js/WeakMap.)
          :consumed-refresh-clicks (js/WeakSet.)
          :active-requests (js/WeakMap.)
          :requests-by-xhr (js/WeakMap.)
          :listeners (atom [])
          :window-listeners (atom [])
          :event-observers (atom {})
          :started? (atom false)}
         shell-ref (atom nil)
         built-ins (built-in-handlers runtime-base options shell-ref)
         handlers (merge built-ins custom-handlers)
         shell-runtime
         (shell/create
          (assoc shell-options :handlers handlers))]
     (reset! shell-ref shell-runtime)
     (assoc runtime-base
            :shell shell-runtime))))

;; =============================================================================
;; Physical request correlation
;; =============================================================================

(defn pending-refresh
  "Return DOM-light pending correlation data for tests/diagnostics, or nil."
  [runtime root]
  (when-let [pending
             (weak-get (:pending-refreshes (require-core! runtime)) root)]
    (select-keys pending
                 [:fragment-id :request-generation :requirements])))

(defn active-request
  "Return DOM-light active request correlation data, excluding XHR."
  [runtime root]
  (when-let [record
             (weak-get (:active-requests (require-core! runtime)) root)]
    (select-keys record
                 [:fragment-id
                  :request-generation
                  :request-id
                  :requirements])))

(defn- physical-context
  [runtime event root record disposition]
  {:event event
   :fragment-root root
   :request
   (when record
     (select-keys record
                  [:fragment-id
                   :request-generation
                   :request-id
                   :requirements]))
   :disposition disposition})

(defn- normalized-request-event
  [kind record]
  {:event kind
   :fragment-id (:fragment-id record)
   :request-generation (:request-generation record)
   :request-id (:request-id record)})

(defn- event-authoritative-candidate
  [runtime event]
  (let [value ((:authoritative-from-event runtime) event)]
    (when (some? value)
      (when-not (map? value)
        (throw
         (core-error
          :invalid-authoritative-parser-result
          "Browser authoritative parser must return nil or a plain map."
          {:value value})))
      value)))

;; =============================================================================
;; Explicit invalidation / lifecycle recovery boundary
;; =============================================================================

(defn- read-managed-sse-payload
  "Decode one managed Gesso Live SSE payload from HTMX's MessageEvent detail."
  [event]
  (let [data (detail-field event "data")]
    (when (some? data)
      (when-not (string? data)
        (throw
         (core-error
          :invalid-sse-payload
          "Managed Gesso Live SSE payload data must be an EDN string."
          {:data data})))
      (let [payload
            (try
              (wire-edn/read-one! data)
              (catch :default error
                (throw
                 (core-error
                  :invalid-sse-payload
                  "Managed Gesso Live SSE payload is not readable EDN."
                  {:data data}
                  error))))]
        (when-not (map? payload)
          (throw
           (core-error
            :invalid-sse-payload
            "Managed Gesso Live SSE payload must decode to a map."
            {:data data
             :payload payload})))
        payload))))

(defn- decode-progression-wire!
  [wire location]
  (try
    (progression/wire->requirement wire)
    (catch :default error
      (throw
       (core-error
        :invalid-sse-progression
        "Managed Gesso Live SSE payload contains invalid progression wire data."
        {:location location
         :wire wire}
        error)))))

(defn- payload-progression
  "Return {:present? boolean :requirement normalized-or-nil} for one decoded
   managed LiveEvent payload."
  [payload]
  (if (nil? payload)
    {:present? false
     :requirement nil}
    (let [top-present? (contains? payload :progression)
          invalidation (:invalidation payload)
          nested-present? (and (map? invalidation)
                               (contains? invalidation :progression))]
      (cond
        (and (not top-present?)
             (not nested-present?))
        {:present? false
         :requirement nil}

        (not= top-present? nested-present?)
        (throw
         (core-error
          :inconsistent-sse-progression
          "Managed Gesso Live SSE progression must be present at both transport locations or neither."
          {:top-level-present? top-present?
           :nested-present? nested-present?
           :payload payload}))

        :else
        (let [top (decode-progression-wire! (:progression payload) :event)
              nested (decode-progression-wire!
                      (:progression invalidation)
                      :invalidation)]
          (when-not (= top nested)
            (throw
             (core-error
              :inconsistent-sse-progression
              "Managed Gesso Live SSE progression copies disagree."
              {:event-progression top
               :invalidation-progression nested})))
          {:present? true
           :requirement top})))))

(defn- require-refresh-requirement!
  [requirement]
  (try
    (progression/require-requirement! requirement)
    (catch :default error
      (throw
       (core-error
        :invalid-progression-requirement
        "Managed fragment refresh requirement must be a canonical Gesso Live progression requirement."
        {:requirement requirement}
        error)))))

(defn- invalidation-event-kind
  [runtime fragment-id]
  (let [root (fragment-root-by-id runtime fragment-id)
        policy (element-attr root acquisition-policy-attribute)]
    (case policy
      (nil "automatic") :live/invalidated
      "explicit-refresh" :live/advisory-observed
      (throw (core-error :invalid-acquisition-policy
                         "Unknown managed fragment acquisition policy."
                         {:fragment-id fragment-id :policy policy})))))

(defn notify-fragment!
  "Observe an invalidation under the stable root's declared acquisition policy.
   Missing policy metadata retains the legacy automatic behavior. Explicit
   Refresh policy records debt only; this entry point never grants user intent.

   The two-argument runtime/fragment form is advisory and carries no
   authoritative minimum-read requirement."
  ([runtime fragment-id]
   (notify-fragment! runtime fragment-id nil false))
  ([runtime fragment-id requirement]
   (notify-fragment! runtime fragment-id requirement true))
  ([runtime fragment-id requirement requirement-present?]
   (let [runtime (require-core! runtime)
         fragment-id (require-nonblank-string! "Fragment id" fragment-id)
         requirement
         (when requirement-present?
           (require-refresh-requirement! requirement))
         kind (invalidation-event-kind runtime fragment-id)
         root (fragment-root-by-id runtime fragment-id)
         _ (when (and (or root (get @(:acquisition-owners runtime) fragment-id))
                      (not (and root (admit-acquisition-owner! runtime root))))
             (throw (core-error :acquisition-owner-replacement
                                "Retire the admitted fragment owner before replacing its root or acquisition policy."
                                {:fragment-id fragment-id})))
         event
         (cond-> {:event kind
                  :fragment-id fragment-id}
           requirement-present?
           (assoc :requirement requirement))]
     (shell/dispatch! (:shell runtime) event))))

(defn on-refresh-click!
  "Admit one trusted button activation for its unique current explicit owner.
   A busy click is consumed without authorizing a successor. Synthetic or
   replayed activations cannot authorize another generation."
  [runtime event]
  (let [runtime (require-core! runtime)
        target (some-> event .-target)
        control (when (node-element? target)
                  (some-> target (.closest (str "button[" refresh-control-attribute "]"))))
        root (fragment-root-from-element control)
        id (fragment-id-from-root root)]
    (when control
      (prevent-event! event)
      (when (and (true? (.-isTrusted event))
                 (not (.-disabled control))
                 (not (.has (:consumed-refresh-clicks runtime) event)))
        (.add (:consumed-refresh-clicks runtime) event)
        (when (and (explicit-refresh-root? root)
                   (= id (element-attr control refresh-control-attribute))
                   (admit-acquisition-owner! runtime root))
          (shell/dispatch! (:shell runtime)
                           {:event :fragment/refresh-requested :fragment-id id}
                           {:event event :fragment-root root})))))
  true)

(defn- repair-managed-fragments!
  "Advisory convergence repair for every currently managed stable root.

   Lifecycle events say only that the browser may have missed invalidations.
   They never carry or synthesize progression requirements."
  [runtime]
  (let [runtime (require-core! runtime)]
    (doseq [root (managed-fragment-roots runtime)
            :let [fragment-id (fragment-id-from-root root)]
            :when fragment-id]
      (notify-fragment! runtime fragment-id)))
  true)

(defn on-online!
  "Treat Window online as an advisory convergence-repair boundary."
  [runtime _event]
  (repair-managed-fragments! runtime))

(defn on-pageshow!
  "Repair after bfcache restoration only.

   Ordinary pageshow participates in normal page startup and must not create a
   duplicate refresh merely because the page became visible."
  [runtime event]
  (when (true? (when event
                 (.-persisted event)))
    (repair-managed-fragments! runtime))
  true)

(defn on-visibility-change!
  "Repair when the runtime Document becomes visible again.

   Transitioning into hidden/background state is not itself permission to issue
   work."
  [runtime _event]
  (let [runtime (require-core! runtime)
        document (:document runtime)]
    (when (= "visible"
             (some-> document .-visibilityState str))
      (repair-managed-fragments! runtime)))
  true)

(defn- managed-sse-owner
  [element]
  (loop [root (fragment-root-from-element element)]
    (when root
      (if (managed-fragment-root? root)
        root
        (recur (fragment-root-from-element (.-parentElement root)))))))

(defn on-sse-before-message!
  "Cancel every direct SSE swap issued inside a managed owner. Only its
   stable, marked listener may normalize a message into invalidation debt."
  [runtime event]
  (let [listener (detail-field event "elt")
        owner (managed-sse-owner listener)]
    (when owner (prevent-event! event))
    (when (invalidation-listener? listener)
      (prevent-event! event)
      (let [root (fragment-root-from-element listener)
            listener-id (some-> (element-attr listener
                                              invalidation-listener-attribute)
                                str
                                not-empty)
            fragment-id (fragment-id-from-root root)]
        (when-not (and (managed-fragment-root? root)
                       fragment-id
                       (identical? root (.-parentElement listener))
                       (= fragment-id listener-id))
          (throw
           (core-error
            :invalid-sse-invalidation-listener
            "Managed SSE invalidation listener must belong to the matching managed fragment root."
            {:listener-fragment-id listener-id
             :root-fragment-id fragment-id
             :managed-root? (managed-fragment-root? root)})))
        (when (and (unique-current-root? runtime root)
                   (not (.has (:retired-acquisition-roots runtime) root)))
          (let [{:keys [present? requirement]}
                (payload-progression (read-managed-sse-payload event))]
            (if present?
              (notify-fragment! runtime fragment-id requirement)
              (notify-fragment! runtime fragment-id)))))))
  true)

(defn on-sse-open!
  "Treat opening or reopening a managed fragment's EventSource as an
   invalidation."
  [runtime event]
  (when-let [root (some-> (detail-field event "elt")
                          fragment-root-from-element)]
    (when (and (managed-fragment-root? root)
               (unique-current-root? runtime root)
               (not (.has (:retired-acquisition-roots runtime) root)))
      (when-let [fragment-id (fragment-id-from-root root)]
        (notify-fragment! runtime fragment-id))))
  true)

(defn on-invalidated!
  "Normalize one explicit DOM invalidation event."
  [runtime event]
  (let [fragment-id (detail-field event "fragmentId")
        detail (event-detail event)
        requirement-present?
        (boolean
         (and detail
              (.call (.-hasOwnProperty (.-prototype js/Object))
                     detail
                     "requirement")))
        requirement
        (when requirement-present?
          (js->clj
           (aget detail "requirement")
           :keywordize-keys true))]
    (when fragment-id
      (notify-fragment!
       runtime
       (str fragment-id)
       requirement
       requirement-present?)))
  true)

;; =============================================================================
;; HTMX lifecycle normalization
;; =============================================================================

(defn- compose-refresh-requirements
  [requirements]
  (apply progression/compose requirements))

(defn- correlated-minimum [runtime record]
  (let [installed (when (:response-progression? runtime)
                    (get-in (state runtime) [:authoritative (:fragment-id record) :basis]))]
    (progression/compose
     (compose-refresh-requirements (:requirements record))
     (when-let [read! (:read-retained-minimum runtime)]
       (read! (:fragment-id record)))
     (if installed
       (progression/requirement installed)
       (get (:initial-document-minima runtime) (:fragment-id record))))))

(defn- request-headers-from-event
  [event]
  (some-> (event-detail event)
          (aget "headers")))

(defn- progression-header-keys [headers]
  (filter #(= progression.http/request-header-name (str/lower-case %))
          (array-seq (js/Object.keys headers))))

(defn- configure-strict-minimum! [runtime pending event]
  (let [slot (:configured-request pending)
        config (event-detail event)
        headers (request-headers-from-event event)]
    (when-not (and slot (nil? @slot) config headers
                   (empty? (progression-header-keys headers)))
      (throw (core-error :invalid-progression-request-configuration
                         "Strict progression requires one fresh configuration and an unowned header." {})))
    (let [minimum (correlated-minimum runtime pending)
          wire (progression.http/encode-request-progression minimum)]
      (when wire (aset headers progression.http/request-header-name wire))
      (reset! slot {:config config :headers headers :wire wire :minimum minimum}))))

(defn- configured-minimum-matches? [pending event]
  (let [{:keys [config headers wire]} (some-> pending :configured-request deref)]
    (and config headers (xhr-from-event event)
         (identical? config (detail-field event "requestConfig"))
         (identical? headers (aget config "headers"))
         (= (if wire [progression.http/request-header-name] [])
            (vec (progression-header-keys headers)))
         (= wire (aget headers progression.http/request-header-name)))))

(defn- root-issued-request?
  [root event]
  (identical? root (detail-field event "elt")))

(defn- managed-request-authorized?
  [runtime root event pending]
  (let [config (or (detail-field event "requestConfig") (event-detail event))
        trigger (some-> config (aget "triggeringEvent"))
        grant (:grant pending)]
    (and grant
         (managed-fragment-root? root)
         (current-acquisition-owner? runtime root)
         (= refresh-event-name (some-> trigger .-type))
         (identical? root (some-> trigger .-target))
         (identical? grant (some-> trigger .-detail (aget "gessoRefreshGrant"))))))

(defn- managed-request-boundary?
  "A policy marker or admitted managed owner keeps the request boundary
   in force even if its trigger is subsequently damaged. Legacy unmanaged
   roots retain their separate compatibility path."
  [runtime root pending]
  (or (:grant pending)
      (managed-acquisition-candidate? root)
      (and root
           (or (.has (:retired-acquisition-roots runtime) root)
               (:managed? (get @(:acquisition-owners runtime)
                               (fragment-id-from-root root)))))))

(defn- stale-managed-trigger?
  [runtime root event pending]
  (let [config (or (detail-field event "requestConfig") (event-detail event))
        trigger (some-> config (aget "triggeringEvent"))
        detail (some-> trigger .-detail)]
    (and root
         (= refresh-event-name (some-> trigger .-type))
         (not (and pending
                   (unique-current-root? runtime root)
                   (root-issued-request? root event)
                   (identical? root (some-> trigger .-target))
                   (= (:fragment-id pending) (some-> detail (aget "fragmentId")))
                   (= (:request-generation pending) (some-> detail (aget "requestGeneration"))))))))

(defn- direct-managed-sse-request?
  [event]
  (let [config (or (detail-field event "requestConfig") (event-detail event))
        trigger (some-> config (aget "triggeringEvent"))]
    (and (managed-sse-owner (detail-field event "elt"))
         (acquisition/direct-sse-trigger? (some-> trigger .-type)))))

(defn on-config-request!
  "Attach the adapter-approved authoritative progression requirement to one
   managed HTMX fragment refresh."
  [runtime event]
  (let [runtime (require-core! runtime)
        root (fragment-root-from-event event)
        pending (and root
                     (weak-get (:pending-refreshes runtime) root))]
    (cond
      (direct-managed-sse-request? event)
      (prevent-event! event)

      (and root (root-issued-request? root event)
           (get @(:acquisition-owners runtime) (fragment-id-from-root root))
           (not (current-acquisition-owner? runtime root)))
      (prevent-event! event)

      (and (managed-request-boundary? runtime root pending)
           (not (root-issued-request? root event)))
      nil

      (and (managed-request-boundary? runtime root pending)
           (not (managed-request-authorized? runtime root event pending)))
      (prevent-event! event)

      (stale-managed-trigger? runtime root event pending)
      (prevent-event! event)

      (and pending (not (root-issued-request? root event)))
      nil

      (and pending (not (admitted-acquisition-extensions? root)))
      (prevent-event! event)

      (and pending
           (not (when-let [target (primary-target root)]
                  (identical? target (detail-field event "target")))))
      (prevent-event! event)

      pending
      (try
        (if (:response-progression? runtime)
          (configure-strict-minimum! runtime pending event)
          (when-some [requirement
                      (correlated-minimum runtime pending)]
            (let [headers (request-headers-from-event event)]
              (when-not headers
                (throw
                 (core-error
                  :missing-config-request-headers
                  "Managed HTMX configRequest did not expose mutable request headers."
                  {:fragment-id (:fragment-id pending)
                   :request-generation (:request-generation pending)})))
              (aset headers
                    progression.http/request-header-name
                    (progression.http/encode-request-progression requirement)))))
        (catch :default error
          (prevent-event! event)
          (throw error)))))
  true)

(defn- expire-unsent-request!
  [runtime root record event]
  (when (and (identical? record (weak-get (:active-requests runtime) root))
             (not @(:before-send-observed? record)))
    ;; HTMX 2.0.7 returns synchronously when beforeRequest is cancelled.
    ;; No terminal callback follows. Only the exact unsent bound request
    ;; can be retired here; this is not a timeout for an in-flight read.
    (unregister-active-request! runtime root record)
    (shell/dispatch!
     (:shell runtime)
     (assoc (normalized-request-event :http/failed record)
            :reason :http/before-send-cancelled)
     (physical-context runtime event root record (atom :observed)))))

(defn on-before-request!
  "Bind the adapter-issued request generation to one physical HTMX request."
  [runtime event]
  (let [runtime (require-core! runtime)
        root (fragment-root-from-event event)
        pending (and root
                     (weak-get (:pending-refreshes runtime) root))]
    (cond
      (direct-managed-sse-request? event)
      (prevent-event! event)

      (and root (root-issued-request? root event)
           (get @(:acquisition-owners runtime) (fragment-id-from-root root))
           (not (current-acquisition-owner? runtime root)))
      (prevent-event! event)

      (and (managed-request-boundary? runtime root pending)
           (not (root-issued-request? root event)))
      nil

      (and (managed-request-boundary? runtime root pending)
           (not (managed-request-authorized? runtime root event pending)))
      (prevent-event! event)

      (stale-managed-trigger? runtime root event pending)
      (prevent-event! event)

      (and pending (not (root-issued-request? root event)))
      nil

      (and pending (not (admitted-acquisition-extensions? root)))
      (prevent-event! event)

      (and pending
           (not (when-let [target (primary-target root)]
                  (identical? target (detail-field event "target")))))
      (prevent-event! event)

      (and pending (:response-progression? runtime)
           (not (configured-minimum-matches? pending event)))
      (prevent-event! event)

      pending
      (let [disposition (atom :undecided)]
        (try
          (let [request-id ((:request-id-fn runtime))
                _ (require-nonblank-string!
                   "Physical HTMX request id"
                   request-id)
                record (assoc pending
                              :request-id request-id
                              :xhr (xhr-from-event event)
                              :primary-target (primary-target root)
                              :before-send-observed? (atom false)
                              ;; A read begun during unresolved optimism is
                              ;; not a safe replacement, even if it arrives
                              ;; after the command has settled.
                              :response-refused? (atom (boolean (and (:grant pending)
                                                                     (unsettled-optimistic-target? runtime (:fragment-id pending)))))
                              :response-minimum (if (:response-progression? runtime)
                                                  (:minimum @(:configured-request pending))
                                                  (correlated-minimum runtime pending))
                              :admitted-replacement (atom nil))
                physical
                (physical-context runtime event root record disposition)
                result
                (shell/dispatch!
                 (:shell runtime)
                 (normalized-request-event :htmx/before-request record)
                 physical)]
            (delete-if-same! (:pending-refreshes runtime) root pending)
            (if (= :cancelled @disposition)
              (unregister-active-request! runtime root record)
              (do
                (register-active-request! runtime root record)
                (.then (js/Promise.resolve nil)
                       (fn [_] (expire-unsent-request!
                                runtime root record event)))))
            result)
          (catch :default error
            (prevent-event! event)
            (throw error))))))
  true)

(defn on-before-send!
  "Observe the synchronous HTMX send boundary for the exact bound XHR.
   This is not evidence that transmission succeeded or content was adopted."
  [runtime event]
  (let [runtime (require-core! runtime)]
    (when (xhr-from-event event)
      (when-let [observed? (some-> (active-request-from-event runtime event)
                                  :record :before-send-observed?)]
        (reset! observed? true))))
  true)

(defn- passive-response-headers?
  "Match the pinned HTMX 2.0.7 control-header inventory, including legacy
   HX-Push. HTMX's hasHeader searches the entire raw header block, so use
   the same conservative substring semantics, not merely parsed names.
   Inaccessible metadata cannot establish admission."
  [xhr]
  (try
    (let [headers (.getAllResponseHeaders xhr)]
      (and (string? headers)
           (not (re-find #"hx-(?:trigger(?:-after-swap|-after-settle)?|location|redirect|refresh|retarget|reswap|reselect|push(?:-url)?|replace-url):"
                         (str/lower-case headers)))))
    (catch :default _ false)))

(defn- passive-document-request?
  "History is calculated before beforeSwap. Refuse history-producing root
   configuration and boosted/anchor requests before response processing.
   Explicit false history declarations are harmless; do not resolve mutable
   inheritance to justify other declarations."
  [root event]
  (and (not (detail-field event "boosted"))
       (not (some-> (detail-field event "requestConfig") (aget "boosted")))
       (let [anchor (some-> (detail-field event "pathInfo") (aget "anchor"))]
         (or (nil? anchor) (= "" anchor)))
       (loop [element root]
         (if (node-element? element)
           (and (every? #(contains? #{nil "false"} (element-attr element %))
                        ["hx-push-url" "data-hx-push-url"
                         "hx-replace-url" "data-hx-replace-url"])
                (recur (.-parentElement element)))
           true))))

(defn on-before-on-load!
  "Refuse ungranted response-header effects before HTMX handles them.
   Cancellation leaves terminal request handling responsible for debt."
  [runtime event]
  (let [runtime (require-core! runtime)
        xhr (xhr-from-event event)]
    (when xhr
      (if (.has (:retired-acquisition-xhrs runtime) xhr)
        (prevent-event! event)
        (when-let [{:keys [root record]} (active-request-from-event runtime event)]
          (when (or @(:response-refused? record)
                    (not (current-acquisition-owner? runtime root))
                    (not (admitted-acquisition-extensions? root))
                    (not (passive-document-request? root event))
                    (not (passive-response-headers? xhr)))
            (reset! (:response-refused? record) true)
            (prevent-event! event))))))
  true)

(defn- managed-swap-spec
  [root event]
  (let [override (detail-field event "swapOverride")]
    (if (and (some? override) (not= "" override))
      override
      (or (not-empty (element-attr root "hx-swap"))
          (element-attr root "data-hx-swap")))))

(defn- synchronous-managed-swap?
  "The managed fragment lifecycle currently requires installation before
   HTMX afterRequest. HTMX 2.0.7 may schedule a swap timer or View Transition
   after that event. Refuse those schedules at beforeSwap, before admitting
   a semantic swap. Only explicit innerHTML and outerHTML replacement modes
   are admitted; no-op, insertion, deletion, extension-defined and implicit
   default modes are not evidence of a complete fragment replacement.
   Require the issuing root's explicit swap specification (or the response
   override); do not guess inherited HTMX configuration."
  [runtime root event]
  (let [spec (managed-swap-spec root event)
        config (some-> (:htmx runtime) (aget "config"))
        source (some-> (detail-field event "requestConfig") (aget "elt"))]
    (when (and (or (nil? source) (identical? root source))
               (string? spec) (not (str/blank? spec))
               (not= "unset" spec))
      (let [tokens (str/split (str/trim spec) #"\s+")
            delay (last (filter #(str/starts-with? % "swap:") tokens))
            transition (last (filter #(str/starts-with? % "transition:") tokens))]
        (and (acquisition/replacement-tokens? tokens)
             (or (some #{"focus-scroll:false"} (rest tokens))
                 (not (some-> config (aget "defaultFocusScroll"))))
             (if delay
               (contains? #{"swap:0" "swap:0ms" "swap:0s" "swap:0m"} delay)
               (zero? (js/Number (or (some-> config (aget "defaultSwapDelay")) 0))))
             (if transition
               (= "transition:false" transition)
               (not (some-> config (aget "globalViewTransitions")))))))))

(defn- single-target-selection?
  "The managed single-target profile does not admit request-side OOB
   selection. HTMX resolves hx-select-oob from the issuing element and its
   ancestors after beforeSwap. Conservatively refuse either spelling anywhere
   on that chain, even if current inheritance settings would suppress it."
  [root]
  (loop [element root]
    (if (node-element? element)
      (if (or (some? (element-attr element "hx-select-oob"))
              (some? (element-attr element "data-hx-select-oob")))
        false
        (recur (.-parentElement element)))
      true)))

(defn- replacement-selection?
  [root event]
  (and (nil? (detail-field event "select"))
       (nil? (detail-field event "selectOverride"))
       (loop [element root]
         (if (node-element? element)
           (if (or (some? (element-attr element "hx-select"))
                   (some? (element-attr element "data-hx-select")))
             false
             (recur (.-parentElement element)))
           true))))

(defn- passive-oob-content?
  "HTMX extracts OOB elements before the primary swap, even if the primary
   wrapper has the correct identity. Refuse every OOB attribute spelling
   recognized by the shared canonical response contract."
  [content]
  (zero? (.-length (.querySelectorAll
                    content
                    (str/join ", " (map #(str "[" % "]") acquisition/oob-swap-attributes))))))

(defn- passive-preservation?
  "HTMX 2.0.7 resolves hx-preserve ids across the document and restores
   the global preservation pantry after every HTML swap. Admit neither
   preservation declarations nor the reserved pantry in this profile."
  [runtime content]
  (and (nil? (.getElementById (:document runtime) "--htmx-preserve-pantry--"))
       (zero? (.-length (.querySelectorAll
                        content
                        "[hx-preserve], [data-hx-preserve], [id='--htmx-preserve-pantry--']")))))

(defn- passive-sse-content?
  [nodes]
  (not-any? (fn [element]
              (some (fn [attribute]
                      (acquisition/unadmitted-sse-affordance?
                       attribute (element-attr element attribute)))
                    acquisition/sse-affordance-attributes))
            (filter node-element?
                    (mapcat #(tree-seq node-element? (fn [n] (array-seq (.-children n))) %)
                            nodes))))

(defn- replacement-response-shape?
  "Inspect inert parsed partial HTML, never insert it into the live document.
   Outer replacement must leave one canonical direct-child target; inner
   replacement must not introduce a duplicate of the surviving target id.
   Full documents, title elements and template delimiters are outside this restricted profile
   because HTMX's wrapper parser can interpret them differently. Selection
   and extension transformations are not part of this shape contract."
  [runtime root event]
  (try
    (let [response (detail-field event "serverResponse")
          id (fragment-id-from-root root)
          outer? (= "outerHTML" (first (str/split (str/trim (managed-swap-spec root event)) #"\s+")))]
      (when (and (string? response) id
                 (replacement-selection? root event)
                 (not (re-find #"<\s*(?:/?\s*(?:html|head|body|template|title)(?:\s|/|>)|!doctype)"
                               (str/lower-case response))))
        (let [template (.createElement (:document runtime) "template")
              _ (set! (.-innerHTML template) response)
              content (.-content template)
              nodes (array-seq (.-childNodes content))
              significant (remove #(and (= 3 (.-nodeType %))
                                        (str/blank? (.-nodeValue %))) nodes)
              matching (filter #(= id (element-attr % "id"))
                               (array-seq (.querySelectorAll content "[id]")))]
          (and (every? admitted-extension-declarations?
                       (array-seq (.querySelectorAll content "[hx-ext], [data-hx-ext]")))
               (passive-oob-content? content)
               (passive-preservation? runtime content)
               (passive-sse-content? nodes)
               (if outer?
                 (let [candidate (first significant)]
                   (and (= 1 (count significant))
                        (node-element? candidate)
                        (= (.-localName (primary-target root)) (.-localName candidate))
                        (= 1 (count matching))
                        (identical? candidate (first matching))))
                 (empty? matching))))))
    (catch :default _ false)))

(defn- selected-response-candidate [runtime event record]
  (try
    (let [xhr (:xhr record)
          witness (progression.http/decode-response-witness
                   (.getResponseHeader xhr progression.http/response-header-name))
          scope (:fragment-id record)
          current (get-in (state runtime) [:authoritative scope :basis])]
      (when (and (identical? xhr (xhr-from-event event))
                 (= 200 (.-status xhr))
                 (= (.-responseText xhr) (detail-field event "serverResponse"))
                 (progression.http/response-witness-matches? witness scope (:response-minimum record)))
        (cond-> {:scope scope :basis (:basis witness)}
          current (assoc :progression (some #(when (= current (:from %)) %) (:advances witness))))))
    (catch :default _ nil)))

(defn on-before-swap!
  "Normalize HTMX beforeSwap for the exact currently correlated managed request."
  [runtime event]
  (let [runtime (require-core! runtime)
        {:keys [root record]} (active-request-from-event runtime event)]
    (when (and (xhr-from-event event)
               (.has (:retired-acquisition-xhrs runtime) (xhr-from-event event)))
      (cancel-swap-event! event))
    (when record
      (when (:response-progression? runtime)
        (reset! (:admitted-replacement record) nil))
      (let [disposition (atom :undecided)
            physical
            (physical-context runtime event root record disposition)]
        (try
          (cond
            (or @(:response-refused? record)
                (not (current-acquisition-owner? runtime root)))
            (cancel-swap-event! event)

            (false? (detail-field event "shouldSwap"))
            nil

            (not (and (:primary-target record)
                      (identical? (:primary-target record) (primary-target root))
                      (identical? (:primary-target record) (detail-field event "target"))))
            (do
              (cancel-swap-event! event)
              (.warn js/console
                     "Gesso managed fragment swap refused: primary target identity changed."))

            (not (admitted-acquisition-extensions? root))
            (cancel-swap-event! event)

            (not (passive-document-request? root event))
            (cancel-swap-event! event)

            (not (single-target-selection? root))
            (do
              (cancel-swap-event! event)
              (.warn js/console
                     "Gesso managed fragment swap refused: request-side OOB selection is unsupported."))

            (not (synchronous-managed-swap? runtime root event))
            (do
              (cancel-swap-event! event)
              (.warn js/console
                     "Gesso managed fragment swap refused: synchronous replacement mode required."))

            (not (replacement-response-shape? runtime root event))
            (do
              (cancel-swap-event! event)
              (.warn js/console
                     "Gesso managed fragment swap refused: invalid replacement response shape."))

            :else
            (let [strict? (:response-progression? runtime)
                  candidate (if strict?
                              (selected-response-candidate runtime event record)
                              (event-authoritative-candidate runtime event))]
              (if (and strict? (nil? candidate))
                (do (reset! (:response-refused? record) true)
                    (cancel-swap-event! event))
                (do
                  (shell/dispatch!
                   (:shell runtime)
                   (cond-> (normalized-request-event :htmx/before-swap record)
                     candidate (assoc :authoritative candidate))
                   physical)
                  (when (and strict? (= :allowed @disposition))
                    (reset! (:admitted-replacement record)
                            (first (str/split (str/trim (managed-swap-spec root event)) #"\s+"))))))))
          (catch :default error
            (cancel-swap-event! event)
            (throw error))))))
  true)

(defn on-after-swap!
  "Normalize HTMX afterSwap."
  [runtime event]
  (let [runtime (require-core! runtime)
        {:keys [root record]} (active-request-from-event runtime event)]
    ;; HTMX afterSwap carries the original responseInfo.target even after
    ;; outerHTML has detached that element. Do not re-resolve its replacement
    ;; here; admission concerned the exact object that was mutated.
    (when (and record (current-acquisition-owner? runtime root)
               (:primary-target record)
               (identical? (:primary-target record) (detail-field event "target"))
               (or (not (:response-progression? runtime))
                   (and (identical? (:xhr record) (xhr-from-event event))
                        (not @(:response-refused? record))
                        (when-let [replacement (primary-target root)]
                          (case @(:admitted-replacement record)
                            "outerHTML" (not (identical? replacement (:primary-target record)))
                            "innerHTML" (identical? replacement (:primary-target record))
                            false)))))
      (let [id (:fragment-id record)
            was-adopted? (get-in (state runtime) [:fragments id :inflight :adopted?])]
        (shell/dispatch!
         (:shell runtime)
         (normalized-request-event :htmx/after-swap record)
         (physical-context runtime event root record (atom :observed)))
        (when-let [retain! (:record-adopted-minimum! runtime)]
          (let [inflight (get-in (state runtime) [:fragments id :inflight])]
            (when (and (not was-adopted?) (:adopted? inflight)
                       (= (:request-id record) (:request-id inflight)))
              (when-let [basis (get-in (state runtime) [:authoritative id :basis])]
                (retain! id (:response-minimum record) basis))))))))
  true)

(defn- finish-active-request!
  [runtime event failure?]
  (let [{:keys [root record]}
        (active-request-from-event runtime event)]
    (when record
      (let [normalized
            (if failure?
              (assoc
               (normalized-request-event :http/failed record)
               :reason (failure-reason event))
              (normalized-request-event :htmx/after-request record))
            result
            (shell/dispatch!
             (:shell runtime)
             normalized
             (physical-context runtime event root record (atom :observed)))]
        (unregister-active-request! runtime root record)
        result))))

(defn on-after-request!
  "Finish one managed HTMX request."
  [runtime event]
  (finish-active-request!
   (require-core! runtime)
   event
   (not (request-successful? event)))
  true)

(defn on-request-failed!
  "Normalize HTMX transport/error events."
  [runtime event]
  (finish-active-request!
   (require-core! runtime)
   event
   true)
  true)

(defn on-before-cleanup!
  "Retire managed fragments whose stable roots are being removed."
  [runtime event]
  (let [runtime (require-core! runtime)
        element (or (detail-field event "elt")
                    (when event (.-target event)))]
    (doseq [root (nested-fragment-roots element)
            :let [fragment-id (fragment-id-from-root root)
                  record (weak-get (:active-requests runtime) root)
                  owner (get @(:acquisition-owners runtime) fragment-id)]
            :when (and fragment-id owner (identical? root (:root owner)))]
      (.add (:retired-acquisition-roots runtime) root)
      (when-let [xhr (:xhr record)]
        (.add (:retired-acquisition-xhrs runtime) xhr))
      (swap! (:acquisition-owners runtime) dissoc fragment-id)
      (shell/dispatch!
       (:shell runtime)
       {:event :fragment/retire
        :fragment-id fragment-id
        :reason :dom-cleanup}
       {:event event
        :fragment-root root})
      (weak-delete! (:pending-refreshes runtime) root)
      (when record
        (unregister-active-request! runtime root record))))
  true)

;; =============================================================================
;; Listener installation / removal
;; =============================================================================

(defn add-document-listener!
  ([document name handler]
   (add-document-listener! document name handler false))
  ([document name handler capture?]
   (.addEventListener document name handler capture?)
   [name handler capture?]))

(defn remove-document-listener!
  [document name handler capture?]
  (.removeEventListener document name handler capture?)
  true)

(defn- add-window-listener!
  [window name handler capture?]
  (.addEventListener window name handler capture?)
  [window name handler capture?])

(defn- remove-window-listener!
  [window name handler capture?]
  (.removeEventListener window name handler capture?)
  true)

(defn- built-in-handler-for
  [runtime handler-id]
  (case handler-id
    :observe-only nil
    :config-request #(on-config-request! runtime %)
    :before-request #(on-before-request! runtime %)
    :before-send #(on-before-send! runtime %)
    :before-on-load #(on-before-on-load! runtime %)
    :before-swap #(on-before-swap! runtime %)
    :after-swap #(on-after-swap! runtime %)
    :after-request #(on-after-request! runtime %)
    :request-failed #(on-request-failed! runtime %)
    :before-cleanup #(on-before-cleanup! runtime %)
    :sse-before-message #(on-sse-before-message! runtime %)
    :sse-open #(on-sse-open! runtime %)
    :invalidated #(on-invalidated! runtime %)
    :refresh-click #(on-refresh-click! runtime %)
    :visibility-change #(on-visibility-change! runtime %)
    :online #(on-online! runtime %)
    :pageshow #(on-pageshow! runtime %)))

(defn- handler-for
  [runtime event-name handler-id]
  (let [built-in (built-in-handler-for runtime handler-id)]
    (fn [event]
      (notify-event-observers! runtime event-name event)
      (when built-in
        (built-in event))
      true)))

(defn- window-lifecycle-handler-for
  [runtime handler-id]
  (or (built-in-handler-for runtime handler-id)
      (throw
       (core-error
        :missing-window-lifecycle-handler
        "Window lifecycle listener has no framework handler."
        {:handler-id handler-id}))))

(defn- remove-installed-listeners!
  [runtime]
  (let [document (:document runtime)]
    (doseq [[name handler capture?] @(:listeners runtime)]
      (try
        (remove-document-listener! document name handler capture?)
        (catch :default _
          nil)))
    (doseq [[window name handler capture?] @(:window-listeners runtime)]
      (try
        (remove-window-listener! window name handler capture?)
        (catch :default _
          nil)))
    (reset! (:listeners runtime) [])
    (reset! (:window-listeners runtime) [])
    true))

(defn start!
  "Install Core's Document/HTMX and browser lifecycle listeners exactly once.

   `visibilitychange` is installed on Document. `online` and `pageshow` are
   installed on Document.defaultView when that Window seam exists. Host-
   independent fake Documents may omit defaultView; this preserves portable
   Node tests without pretending those Window events were installed elsewhere."
  [runtime]
  (let [runtime (require-core! runtime)]
    (when (compare-and-set! (:started? runtime) false true)
      (let [document (:document runtime)]
        (when-not document
          (reset! (:started? runtime) false)
          (throw
           (core-error
            :missing-document
            "Browser core requires a document to install lifecycle listeners."
            {})))
        (try
          (doseq [[name handler-id] listener-specs]
            (let [handler (handler-for runtime name handler-id)
                  registration
                  (add-document-listener!
                   document
                   name
                   handler
                   false)]
              (swap! (:listeners runtime) conj registration)))

          (when-let [window (document-window document)]
            (doseq [[name handler-id] window-lifecycle-listener-specs]
              (let [handler
                    (window-lifecycle-handler-for runtime handler-id)
                    registration
                    (add-window-listener!
                     window
                     name
                     handler
                     false)]
                (swap! (:window-listeners runtime)
                       conj
                       registration))))

          ;; Recover read debt via the normal acquisition policy, not a new
          ;; authorization path. Explicit-refresh roots receive advisory debt.
          (when-let [read! (:read-retained-minimum runtime)]
            (doseq [root (managed-fragment-roots runtime)
                    :let [id (fragment-id-from-root root)]
                    :when (unique-current-root? runtime root)
                    :let [minimum (read! id)]
                    :when minimum]
              (notify-fragment! runtime id minimum)))

          (catch :default error
            ;; Partial physical acquisition must never survive a failed start.
            (remove-installed-listeners! runtime)
            (reset! (:started? runtime) false)
            (throw error)))))
    runtime))

(defn stop!
  "Remove installed listeners and shut down the shell runtime.

   Shell shutdown semantically retires owned work before best-effort physical
   cleanup. Listener removal itself carries no semantic authority."
  [runtime]
  (let [runtime (require-core! runtime)]
    (when @(:started? runtime)
      (remove-installed-listeners! runtime)
      (reset! (:started? runtime) false))
    (shell/shutdown! (:shell runtime))
    (reset! (:acquisition-owners runtime) {})
    :stopped))

;; =============================================================================
;; Small browser-global entry point
;; =============================================================================

(defonce ^:private default-runtime*
  (atom nil))

(defn default-runtime
  []
  @default-runtime*)

(defn- install-public-api!
  [runtime]
  (let [api
        #js {:version runtime-version
             :state (fn []
                      (clj->js (diagnostics runtime)))
             :notifyFragment
             (fn
               ([fragment-id]
                (notify-fragment! runtime fragment-id))
               ([fragment-id requirement]
                (notify-fragment!
                 runtime
                 fragment-id
                 (js->clj requirement))))
             :shutdown (fn []
                         (stop! runtime))}]
    (aset js/window "gessoLive" api)
    true))

(defn ^:export init!
  "Create/start the default browser runtime once."
  ([]
   (init! nil))
  ([options]
   (or @default-runtime*
       (let [runtime (create options)]
         (if (compare-and-set! default-runtime* nil runtime)
           (do
             (try
               (start! runtime)
               (install-public-api! runtime)
               runtime
               (catch :default error
                 (reset! default-runtime* nil)
                 (try
                   (stop! runtime)
                   (catch :default _
                     nil))
                 (throw error))))
           @default-runtime*)))))

(defn ^:export shutdown!
  "Stop and forget the default runtime. Intended for hot reload/tests and full
   page runtime teardown."
  []
  (when-let [runtime @default-runtime*]
    (reset! default-runtime* nil)
    (stop! runtime))
  :stopped)
