(ns gesso.assurance.example.claim-boot
  "Source-owned Claim assembly and canonical Biff startup. Trusted deployment
   inputs still own physical model execution and access policy."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-settlement :as settlement-contract]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-choreo :as choreo]
            [gesso.assurance.example.claim-view :as view]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.operational-installation-inventory :as installation]
            [gesso.choreo.identity :as identity]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.model-publication :as model-publication]
            [gesso.http :as http]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.rendered-surface :as rendered-surface]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.browser.build :as build]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.model :as live-model]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.initialization :as initialization]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.progression.http :as progression-http]
            [gesso.live.outbox.writer-policy :as writer-policy]
            [gesso.live.ui :as ui]
            [gesso.model.inductive-plan :as induction])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.security MessageDigest]
           [java.util HexFormat WeakHashMap]
           [java.lang.ref WeakReference]))

(defn- require! [ok reason]
  (when-not ok
    (throw (ex-info "Selected Claim application cannot start." {:error/type ::invalid-boot :reason reason}))))

(defn browser-declaration []
  (let [source (model/model-source) derived (choreo/derive! source)
        {:keys [operation direct-options]} (:source derived)
        role (:browser-role direct-options)]
    (choreo/require-construction! source derived)
    {:name :example/claim-browser :plans {operation (get-in derived [:command-plans role])}
     :required-plan-keys #{operation} :browser-role role :optimistic? true :optimistic-htmx? true}))

(defn build-browser!
  "Advanced-compile the source-derived manifest using the owned build path."
  [path]
  (build/build-application-artifact! (browser-declaration) path
    {:realization-options-var 'gesso.assurance.example.claim-browser-realization/realization-options}))

(defn- projection! [ctx]
  ;; Read only the original selected request and mapped assignment in the
  ;; admitted location. A different assignment for the same request cannot
  ;; supply its helper. Missing or ambiguous projections are not renderable.
  (let [scope (get-in requirements/surface-declaration [:reader :scope])
        request-id (get-in requirements/surface-declaration [:control :arguments :request-id])
        assignment-id (nth (:assignment/helper model/target-map) 2)
        {:keys [basis rows]} (frontier/q-with-basis! ctx
                              ["SELECT r.status, a.helper FROM requests r LEFT JOIN request_assignments a ON r._id = a.request_id AND a._id = ? AND a.\"request$location_id\" = ? WHERE r._id = ? AND r.\"request$location_id\" = ?"
                               assignment-id scope request-id scope])
        row (first rows)]
    (when-not (and (some? basis) (= 1 (count rows)) (settlement-contract/projection? row))
      (throw (ex-info "Selected Claim reader projection is incomplete or inconsistent."
                      {:error/type ::invalid-boot :reason :reader-projection-mismatch})))
    {:basis basis :row row}))

(def ^:private ^WeakHashMap settlement-projectors (WeakHashMap.))

(defn build-settlement-projector!
  "Build the selected source-owned projector using the same observation as
   page and fragment reads. An optional trusted observer runs after the read;
   its return cannot replace the settlement. The adapter owns admission and
   the final replay disclosure check. No proof of arbitrary observers."
  ([] (build-settlement-projector! (fn [_ _] nil)))
  ([observe!]
   (require! (fn? observe!) :invalid-settlement-observer)
   (let [{:keys [requirements source-fingerprint]} (requirements/describe! (model/model-source))
         projector (fn [invocation result]
                     (let [helper (when (identity/principal? (:principal invocation))
                                    (identity/raw-value (:principal invocation)))
                           outcome (:outcome result)
                           status (:status result)
                           branch (case (:outcome outcome)
                                    :request/claimed :accept
                                    :request/not-claimable :refuse
                                    nil)
                           declared (when (and branch (contains? (get-in requirements [:claim/access :helpers]) helper))
                                      (get-in requirements [:claim/outcomes (model/alternative-id helper branch)]))]
                       (require! (and (#{:incorporated :replay} status) branch
                                      (contains? (get-in requirements [:claim/access :helpers]) helper)
                                      (= (:operation invocation) (:claim/operation requirements))
                                      (= (:arguments invocation) (:arguments declared))
                                      (= outcome (:outcome declared))) :settlement-outcome-mismatch)
                       (let [{:keys [basis row]} (projection! (:ctx invocation))
                             settlement {:resolution (cond (= :refuse branch) :rejected
                                                           (= :replay status) :already-incorporated
                                                           :else :confirmed)
                                         :outcome (:outcome outcome)
                                         :authoritative (protocol/authoritative
                                                          {:presence :present :basis basis :projection row})}]
                         (observe! invocation result)
                         settlement)))]
     (locking settlement-projectors
       (.put settlement-projectors projector {:reference (WeakReference. projector)
                                             :source-fingerprint source-fingerprint}))
     projector)))

(defn- require-settlement-projector! [executor expected-source]
  (let [projector (model-publication/registered-projector executor)
        registration (locking settlement-projectors (.get settlement-projectors projector))
        ^WeakReference witness (:reference registration)]
    (require! (and projector witness (identical? projector (.get witness))
                   (= expected-source (:source-fingerprint registration)))
              :settlement-projector-mismatch)))

(defn- read-view! [ctx may-claim? csrf-for & [page?]]
  (let [{:keys [row] :as projection} (projection! ctx)
        open? (= :open (:status row))
        ;; One presentation observation per read. A full page can offer
        ;; recovery even when the request is no longer open. Submission and
        ;; recovery authorization remain independent at the POST boundary.
        claim-capable? (and (or open? page?) (true? (may-claim? ctx)))
        token (when claim-capable? (csrf-for ctx))]
    (assoc projection :may-claim? (and open? claim-capable?) :open? open?
           :claim-capable? claim-capable?
           :csrf (when (and (string? token) (not (str/blank? token))) token)
           :anti-forgery-token (ui/anti-forgery-token ctx))))

(defn- render-fragment [source capabilities {:keys [id row anti-forgery-token] :as observed}]
  (let [ctx (ui/with-optimistic-operation-capabilities {:anti-forgery-token anti-forgery-token} capabilities)
        control (view/claim-control source ctx observed)]
    (cond-> [:section {:id id} [:span {:data-field "status"} (some-> (:status row) name)]
             [:span {:data-field "helper"} (or (:helper row) "unassigned")]
             (view/reader-local-controls)]
      control (conj control))))

(defn- publication-profile [source]
  (let [contributions (mapcat :contributions (vals (:publication-derivations source)))
        subject-keys (into {} (map (juxt :topic :field)) contributions)
        entities (reduce (fn [m {:keys [target topic]}] (update m (second target) (fnil conj #{}) topic)) {} contributions)]
    {:subject-keys subject-keys :model-entity-topics entities :require-derived-model? true
     :operation-model-entities {:request/claim (set (keys entities))}}))

(defn require-original-assembly!
  "Enforce the original Claim construction coverage against a prepared
   execution assembly. Refusal retains the original inventory."
  [source execution-assembly]
  (let [report (requirements/compare-prepared! source execution-assembly)]
    (when-not (every? #{:matched-prepared}
                     (map (:dispositions report) requirements/construction-keys))
      (throw (ex-info "Selected Claim application cannot start."
                      {:error/type ::invalid-boot :reason :original-requirements-not-covered
                       :requirements-report report})))
    report))

(defn- require-original-reader-routes!
  "Check the selected original reader against the actual closed acquisition
   product. Check the private scope, publication graph and selected target.
   This establishes declared correspondence, not HTTP behavior."
  [{:keys [fragment fragment-route stream-route topic scope target-id]}
   {:keys [backbone compiled]} {:keys [subject-keys]}]
  (let [reads (:acquisition-assembly backbone)
        realization (get-in reads [:realizations fragment])
        check! (fn [ok requirement]
                 (when-not ok
                   (throw (ex-info "Prepared Claim reader differs from its original routes."
                                   {:error/type ::invalid-boot :reason :original-reader-route-mismatch
                                    :requirement requirement}))))]
    (check! (and (acquisition/acquisition-assembly? reads)
                 (= compiled (:live-app reads))) :acquisition-assembly)
    ;; Route coverage alone omits scopes and initial-only fragments outside
    ;; the invalidation graph. The original selected reader is the entire
    ;; supported inventory here, not merely a required subset.
    (check! (= #{fragment} (set (keys (:scopes compiled)))
               (set (keys (:fragments compiled)))
               (set (keys (:realizations reads)))) :reader-inventory)
    (check! (= (acquisition/fragment-route {:fragment fragment :path fragment-route})
               (:fragment-route realization)) :fragment-route)
    (check! (= (acquisition/stream-route {:fragment fragment :path stream-route})
               (:stream-route realization)) :stream-route)
    (let [scope-desc (get-in compiled [:scopes fragment])
          fragment-desc (get-in compiled [:fragments fragment])]
      (check! (and (= fragment (:scope fragment-desc))
                   (= topic (:topic scope-desc))
                   (= :request/location-id (:id-key scope-desc))
                   ;; Scope labels participate in the durable publication manifest.
                   (= (live-model/default-label fragment) (:label scope-desc))
                   (not (true? (:public? scope-desc)))) :reader-scope)
      (check! (= (into {} (map (fn [[event field]]
                                [event [{:scope fragment :id-key field}]])) subject-keys)
                 (:graph compiled)) :reader-publications)
      (check! (and (= :outerHTML (:swap fragment-desc))
                   (= target-id (live/fragment-dom-id compiled fragment scope))) :reader-target))))

(defn- require-deployment-callback! [ok requirement]
  (when-not ok
    (throw (ex-info "Prepared Claim differs from deployment callbacks."
                    {:error/type ::invalid-boot :reason :deployment-callback-mismatch
                     :requirement requirement}))))

(defn- require-deployment-execution!
  "Retain the deployment's exact principal and executor at selected Claim
   preparation. Identity is not proof of authentication or execution semantics."
  [{:keys [backbone]} {:keys [principal-fn executor]}]
  (let [server (get-in backbone [:execution-assembly :server])]
    (require-deployment-callback! (and (fn? principal-fn)
                                      (identical? principal-fn (:principal-fn server))) :principal)
    (require-deployment-callback!
     (and (fn? executor)
          (identical? executor (get-in server [:operations :request/claim :execute!]))) :executor)
    ;; The selected source delegates settlement classification to its executor.
    ;; An additional server contract can suppress its result after execution.
    (require-deployment-callback!
     (nil? (get-in server [:operations :request/claim :settlement-contract])) :settlement-contract)
    ;; The selected source does not declare an alternate HTTP status contract.
    (require-deployment-callback!
     (not (contains? (get-in server [:operations :request/claim]) :response-status-contract))
     :response-status-contract)))

(declare require-fragment-surface!)

(def ^:private ^WeakHashMap reader-bindings (WeakHashMap.))

(defn- bound-reader!
  "Construct the source-owned reader functions together. Retain local identity
   evidence, not a claim about the behavior of the deployment callbacks."
  [source requirements caps {:keys [may-read? may-claim? csrf-for]}]
  (let [{:keys [scope target-id]} (:claim/reader requirements)
        authorized? (fn [ctx id] (and (= scope id) (true? (may-read? ctx))))
        id-fn (fn [id] (when (= scope id) target-id))
        query (fn [ctx id]
                (when-not (= scope id)
                  (throw (ex-info "Selected Claim reader scope not admitted."
                                  {:error/type :gesso.live/not-authorized})))
                (assoc (read-view! ctx may-claim? csrf-for) :id target-id))
        render (fn [observed]
                 (require-fragment-surface! requirements (render-fragment source caps observed) observed))]
    ;; Weak keys and weak identity witnesses avoid retaining retired readers.
    ;; Never take binding evidence from candidate metadata or a supplied report.
    (locking reader-bindings
      (.put reader-bindings authorized?
            {:authorization (WeakReference. authorized?)
             :query (WeakReference. query) :render (WeakReference. render)
             :id-fn (WeakReference. id-fn)
             :may-read? may-read? :may-claim? may-claim? :csrf-for csrf-for
             :source source :requirements requirements :capabilities caps}))
    {:authorized? authorized? :query query :render render :id-fn id-fn}))

(defn- require-reader-callbacks!
  [source requirements {:keys [backbone capabilities]} {:keys [may-read? may-claim? csrf-for]}]
  (let [fragment (get-in requirements [:claim/reader :fragment])
        compiled (get-in backbone [:acquisition-assembly :live-app])
        authorized? (get-in compiled [:scopes fragment :authorized?])
        {:keys [query render id-fn]} (get-in compiled [:fragments fragment])
        binding (locking reader-bindings (.get reader-bindings authorized?))
        matches? (fn [role callback]
                   (when-let [^WeakReference witness (get binding role)]
                     (identical? callback (.get witness))))
        assembled-caps (get-in backbone [:execution-assembly :route-assembly
                                         :operation-assembly :operation-capabilities])]
    (require-deployment-callback!
     (and (fn? may-read?) (matches? :authorization authorized?)
          (identical? may-read? (:may-read? binding))) :reader-authorization)
    (require-deployment-callback!
     (and (fn? may-claim?) (fn? csrf-for) (matches? :query query)
          (identical? may-claim? (:may-claim? binding))
          (identical? csrf-for (:csrf-for binding))) :reader-query)
    (require-deployment-callback!
     (and (matches? :render render) (= source (:source binding))
          (= requirements (:requirements binding))
          (= assembled-caps capabilities (:capabilities binding))) :reader-render)
    (require-deployment-callback! (matches? :id-fn id-fn) :reader-target-function)
    ;; The generic fragment response path uses the compiled default.
    ;; The managed HTTP transport independently supplies its checked serializer.
    (require-deployment-callback!
     (identical? http/html-response (:response compiled)) :reader-response)))

(defn prepare-backbone!
  "Prepare Claim's public construction with its own mapped policy."
  [{:keys [executor principal-fn may-read? may-claim? csrf-for] :as inputs}]
  (require! (every? fn? [executor principal-fn may-read? may-claim? csrf-for]) :invalid-preparation-input)
  (let [source (model/model-source)
        {:keys [original] derived :construction} (choreo/describe-and-derive! source)
        r (:requirements original)
        {:keys [fragment-route stream-route fragment topic]} (:claim/reader r)
        op (:claim/operation r)
        pub (publication-profile source)
        {:keys [backbone] :as prepared}
        (authoring/prepare-backbone!
         {:name :example/claim :operation-ids #{op}
          :browser-declaration (browser-declaration)
          :operation-options {op (merge (:direct-options (:source derived))
                                        {:execute! executor :published-change-topics (:claim/publication-topics r)})}
          :routes {op (:claim/route r)} :principal-fn principal-fn
          :fragment fragment :fragment-route fragment-route :stream-route stream-route
          :live-declaration
          (fn [caps]
            (let [{:keys [authorized? query render id-fn]} (bound-reader! source r caps inputs)]
              {:response http/html-response
               :scopes {fragment {:topic topic :id-key :request/location-id :authorized? authorized?}}
               :graph (into {} (map (fn [[topic field]] [topic [{:scope fragment :id-key field}]])) (:subject-keys pub))
               :fragments {fragment {:scope fragment :id-fn id-fn
                                     :query query :render render :swap :outerHTML}}}))})
        report (require-original-assembly! source (:execution-assembly backbone))]
    (require-original-reader-routes! (:claim/reader r) prepared pub)
    (require-deployment-execution! prepared inputs)
    (require-reader-callbacks! source r prepared inputs)
    (assoc prepared :source source :original original :publication pub
           :requirements-report report
           :required-sampled-affordances (:required-sampled-affordances original))))

(defn- require-prepared-source!
  "Check the source-owned data consumed outside the closed backbone: page
   construction, startup publication and the candidate's original report."
  [prepared source original]
  (doseq [[field expected] [[:source source] [:original original]
                            [:publication (publication-profile source)]]]
    (when-not (= expected (get prepared field))
      (throw (ex-info "Prepared Claim source data differs from its original."
                      {:error/type ::invalid-boot :reason :prepared-source-mismatch
                       :requirement field}))))
  prepared)

(defn- require-source-application! [prepared options]
  (let [source (model/model-source)
        {:keys [original] derived :construction} (choreo/describe-and-derive! source)
        {:keys [requirements required-sampled-affordances]} original
        {:claim/keys [operation route reader roles]} requirements
        command {:name (get-in derived [:source :direct-options :name])
                 :plans (:command-plans derived)
                 :published-change-topics (:claim/publication-topics requirements)}]
    (authoring/require-source-application! requirements/application-id
      (authoring/original-route-inventory requirements/application-id {operation route} reader)
      {operation roles} {operation command} required-sampled-affordances
      (fn [candidate]
        (require-original-reader-routes! reader candidate (publication-profile source))
        (require-deployment-execution! candidate options)
        (require-reader-callbacks! source requirements candidate options)
        (require-prepared-source! candidate source original))
      prepared options)))

(defn prepare!
  "Prepare the selected application; no provider or listener is started."
  [{:keys [artifact-path] :as inputs}]
  (require! (string? artifact-path) :invalid-preparation-input)
  (let [prepared (prepare-backbone! inputs)]
    (assoc prepared :assembly (require-source-application! prepared inputs))))

(defn- descriptor [^bytes bytes]
  {:algorithm :sha-256 :digest (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes))
   :size (alength bytes)})

(defn- page-node [panel node recovery-csrf]
  [:html [:head [:meta {:charset "utf-8"}] [:title "Claim example"] [:link {:rel "icon" :href "data:,"}]]
   [:body (assoc panel 3 node)
    [:p {:id "claim-recovery-status" :role "status" :hidden true}
     "Claim outcome not yet confirmed. Recovery required."
     (when recovery-csrf
       [:button {:id "claim-recover" :type "button" :data-csrf recovery-csrf}
        "Recover original outcome"])]
    [:script {:src "/claim-assets/htmx.js"}]
    [:script {:src "/claim-assets/sse.js"}]
    (ui/live-script {:src "/claim-assets/runtime.js"})]])

(defn- page-elements
  "Inspect the selected plain Hiccup page, retaining element ancestry.
   Attribute maps are not traversed as children."
  [body]
  (letfn [(visit [node ancestors]
            (cond
              (and (vector? node) (keyword? (first node)))
              (let [[tag maybe-attrs & children] node
                    attrs (if (map? maybe-attrs) maybe-attrs {})
                    children (if (map? maybe-attrs) children (cons maybe-attrs children))
                    element {:tag tag :attrs attrs}]
                (cons (assoc element :ancestors ancestors)
                      (mapcat #(visit % (conj ancestors element)) children)))
              (sequential? node) (mapcat #(visit % ancestors) node)
              :else nil))]
    (vec (visit body []))))

(defn- html-elements-by-id [elements id]
  (filterv #(some #{id} (rendered-surface/identity-values % "id")) elements))

(defn- html-tag? [tag element]
  (= tag (str/lower-case (:tag element))))

(defn- transport-values [element attribute]
  (mapcat #(rendered-surface/identity-values element %)
          [attribute (str "data-" attribute)]))

(defn- claim-click-surface? [element]
  ;; The selected open Claim is a normal click control. An annotation and
  ;; request coordinate do not establish that a user can activate it.
  ;; Inspect normalized physical spellings, including data-hx aliases and
  ;; boolean attributes whose string value does not remove their presence.
  ;; This fixed surface has no disabled-fieldset/legend exception or custom
  ;; triggers. Do not impose these constraints on generic Gesso buttons.
  (let [ancestry (conj (:ancestors element) element)
        present? (fn [node attribute]
                   (seq (rendered-surface/identity-values node attribute)))
        triggers (vec (transport-values element "hx-trigger"))]
    (and (not (present? element "disabled"))
         (contains? #{[] ["click"]} triggers)
         (not-any? (fn [node]
                     (or (some #(present? node %)
                               ["hidden" "inert" "hx-disable" "data-hx-disable"])
                         (and (html-tag? "fieldset" node)
                              (present? node "disabled"))))
                   ancestry))))

(defn- require-claim-affordance!
  "Join the original operation to its actual coordinate and per-read binding."
  [{reader :claim/reader control :claim/browser-control route :claim/route}
   body {:keys [may-claim? open? csrf basis]} scan check!]
  (let [{:keys [affordances request-coordinates]} scan
        mutations (filterv #(#{:post :put :patch :delete} (:method %)) request-coordinates)
        elements (page-elements body)
        buttons (filterv #(= (:id control) (get-in % [:attrs :id])) elements)
        html-elements (rendered-surface/rendered-elements body)
        physical (html-elements-by-id html-elements (:id control))
        button (first physical)
        html-annotated (filterv #(some (fn [[k _]] (= "data-gesso-live-optimistic" k)) (:attrs %)) html-elements)
        form-ancestors (filterv #(html-tag? "form" %) (:ancestors (first physical)))
        annotated (filterv #(some (fn [k] (contains? (:attrs %) k))
                                  [:data-gesso-live-optimistic "data-gesso-live-optimistic"])
                           elements)
        actual (first affordances)
        attrs (:attrs (first buttons))
        expected (select-keys route [:method :path])
        target-id (:target-id reader)]
    (check!
     (if (and may-claim? open? csrf)
       (and (= 1 (count affordances) (count mutations) (count buttons) (count annotated) (count physical) (count html-annotated))
            (= physical html-annotated)
            (html-tag? "button" button)
            (claim-click-surface? button)
            ;; Require a single emitted binding even when the canonical
            ;; Hiccup keys still contain the expected values.
            (= [(:id control)] (rendered-surface/identity-values button "id"))
            (= ["button"] (rendered-surface/identity-values button "type"))
            (= [(:path route)] (transport-values button "hx-post"))
            (not-any? #(seq (transport-values button %)) ["hx-get" "hx-put" "hx-patch" "hx-delete"])
            (= ["none"] (transport-values button "hx-swap"))
            (= [(:hx-headers attrs)] (transport-values button "hx-headers"))
            (= [(:data-gesso-live-optimistic attrs)]
               (rendered-surface/identity-values button "data-gesso-live-optimistic"))
            (= :button (:tag (first buttons)))
            (= "button" (:type attrs))
            (= 1 (count form-ancestors))
            (= (first form-ancestors) (peek (:ancestors (first physical))))
            (= {:data-gesso-live-post true} (:attrs (peek (:ancestors (first buttons)))))
            (= (first buttons) (first annotated))
            (= (:operation control) (:operation actual) (:plan-key actual))
            (= expected (select-keys actual [:method :path])
                        (select-keys (first mutations) [:method :path]))
            (= (:render-path actual) (:render-path (first mutations)))
            (= attrs (get-in body (conj (:render-path actual) 1)))
            (some #(= target-id (get-in % [:attrs :id])) (:ancestors (first buttons)))
            (= "none" (:hx-swap attrs))
            (not-any? #(contains? attrs %) ["hx-swap" "hx-headers" "data-gesso-live-optimistic"])
            (try
              (and (= (ui/optimistic-action {:operation (:operation control)
                                             :plan-key (:operation control)
                                             :arguments (:arguments control)
                                             :target-id target-id :observed-basis basis})
                      (edn/read-string (:data-gesso-live-optimistic attrs)))
                   (= {"x-gesso-proving-csrf" csrf} (json/read-str (:hx-headers attrs))))
              (catch Exception _ false)))
       (and (empty? affordances) (empty? mutations) (empty? buttons) (empty? annotated) (empty? physical) (empty? html-annotated)))
     :claim-affordance)))

(defn- require-projection-surface!
  "Check the original displayed values against this read, including duplicate
   physical field spellings. No query or deployment callback is resampled."
  [body target-id {:keys [row]} check!]
  (let [elements (rendered-surface/rendered-elements body)
        expected {"status" (some-> (:status row) name)
                  "helper" (or (:helper row) "unassigned")}]
    (doseq [[field value] expected]
      (let [matches (filterv #(some #{field}
                                    (rendered-surface/identity-values % "data-field")) elements)
            element (first matches)]
        (check! (and (= 1 (count matches))
                     (= [field] (vec (rendered-surface/identity-values element "data-field")))
                     (= [target-id] (vec (rendered-surface/identity-values
                                          (peek (:ancestors element)) "id")))
                     (= [:span {:data-field field} value] (get-in body (:path element))))
                :reader-projection)))))

(defn- require-fragment-surface!
  "Check each replacement before the canonical HTTP serializer receives it."
  [{reader :claim/reader :as requirements} body observed]
  (let [scan (rendered-surface/scan-rendered-surfaces {:claim/fragment body})
        elements (rendered-surface/rendered-elements body)
        target-id (:target-id reader)
        recovery-ids (set (map :id ((juxt :recovery-notice :recovery-control) (:page-surface reader))))
        check! (fn [ok requirement]
                 (when-not ok
                   (throw (ex-info "Selected Claim fragment differs from its original surface."
                                   {:error/type ::invalid-boot :reason :fragment-surface-mismatch
                                    :requirement requirement}))))]
    (check! (and (= target-id (get-in body [1 :id]))
                 (= 1 (count (html-elements-by-id elements target-id)))
                 (= [target-id] (vec (rendered-surface/identity-values (first elements) "id")))) :fragment-target)
    (check! (empty? (:errors scan)) :fragment-structure)
    (check! (and (every? #(empty? (html-elements-by-id elements %)) recovery-ids)
                 (not-any? #(or (html-tag? "script" %)
                                (some (fn [[k _]] (= "data-gesso-live-fragment" k)) (:attrs %))) elements))
            :page-only-elements)
    (require-claim-affordance! requirements body observed scan check!)
    (require-projection-surface! body target-id observed check!)
    body))

(defn- require-page-surface!
  "Enforce the original selected page floor on the exact rendered Hiccup.
   This is not a browser DOM or recovery transport observation."
  [{reader :claim/reader :as requirements}
   body {:keys [may-claim? csrf] :as observed} acquisition-policy]
  (let [{:keys [target-id page-surface fragment-route stream-route scope]} reader
        recovery-csrf csrf
        {:keys [recovery-notice recovery-control scripts]} page-surface
        elements (page-elements body)
        physical (rendered-surface/rendered-elements body)
        by-id (fn [id] (filterv #(= id (get-in % [:attrs :id])) elements))
        scan (rendered-surface/scan-rendered-surfaces {:claim/page body})
        notices (by-id (:id recovery-notice))
        controls (by-id (:id recovery-control))
        ;; These fixed recovery elements are owned by the deferred recovery
        ;; script. Extra attributes can disable it or attach independent HTMX
        ;; behavior, so a subset of the required attributes is not enough.
        matches? (fn [required {:keys [tag attrs]}]
                   (and (map? required) (= (:tag required) tag)
                        (= (dissoc required :tag) attrs)))
        check! (fn [ok requirement]
                 (when-not ok
                   ;; Never include the page or its recovery token in diagnostics.
                   (throw (ex-info "Selected Claim page differs from its original surface."
                                   {:error/type ::invalid-boot :reason :page-surface-mismatch
                                    :requirement requirement}))))]
    (check! (= 1 (count (by-id target-id)) (count (html-elements-by-id physical target-id))) :fragment-target)
    (let [owners (filterv #(contains? (:attrs %) :data-gesso-live-fragment) elements)
          attrs (:attrs (first owners))]
      (check! (and (= 1 (count owners))
                   (= target-id (:data-gesso-live-fragment attrs))) :reader-owner)
      (check! (and (= (str fragment-route "?scope=" scope) (:hx-get attrs))
                   (= (str stream-route "?scope=" scope) (:sse-connect attrs))) :reader-routes)
      (check! (= (name acquisition-policy) (:data-gesso-live-acquisition-policy attrs)) :reader-policy)
      (let [attribute progression-http/initial-document-attribute
            expected (progression-http/encode-initial-document target-id (:basis observed))
            carriers (filterv #(seq (rendered-surface/identity-values % attribute)) physical)]
        (check! (and (= 1 (count carriers))
                     (= [target-id] (rendered-surface/identity-values (first carriers) "data-gesso-live-fragment"))
                     (= [expected] (rendered-surface/identity-values (first carriers) attribute))
                     (= expected (get attrs (keyword attribute)))) :initial-document-progression))
      ;; Reuse the generic owner, target, listener and Refresh checks. Do not
      ;; propagate scanner diagnostics containing application-rendered values.
      (check! (empty? (:errors scan)) :reader-structure)
      ;; The generic scanner allows supported innerHTML replacement and
      ;; arbitrary named events. This original reader serves a complete
      ;; replacement target and listens to the selected live-update stream.
      ;; Inspect the actual normalized attributes, not the prepared panel.
      (let [owner (first (filter #(= [target-id] (vec (rendered-surface/identity-values % "data-gesso-live-fragment"))) physical))
            listener (first (filter #(= [target-id] (vec (rendered-surface/identity-values % "data-gesso-live-invalidation"))) physical))]
        (check! (and (= ["outerHTML"] (transport-values owner "hx-swap"))
                     (= ["live-update"] (transport-values listener "sse-swap")))
                :reader-delivery)))
    (check! (and (= 1 (count notices) (count (html-elements-by-id physical (:id recovery-notice))))
                 (matches? recovery-notice (first notices))
                 (= :body (:tag (peek (:ancestors (first notices)))))
                 (not-any? #(= target-id (get-in % [:attrs :id]))
                           (:ancestors (first notices))))
            :recovery-notice)
    (check! (if recovery-csrf
              (and (= 1 (count controls) (count (html-elements-by-id physical (:id recovery-control))))
                   (matches? (assoc recovery-control :data-csrf recovery-csrf) (first controls))
                   (= (:id recovery-notice)
                      (get-in (peek (:ancestors (first controls))) [:attrs :id])))
              (and (empty? controls) (empty? (html-elements-by-id physical (:id recovery-control)))))
            :recovery-control)
    (let [notice (first (html-elements-by-id physical (:id recovery-notice)))
          descendants (filterv #(some (fn [ancestor] (= (:path notice) (:path ancestor))) (:ancestors %)) physical)]
      (check! (= (if recovery-csrf (html-elements-by-id physical (:id recovery-control)) []) descendants)
              :recovery-notice))
    (let [actual (filterv #(= :script (:tag %)) elements)]
      (check! (and (seq scripts) (= (count scripts) (count (filter #(html-tag? "script" %) physical)))
                   (= scripts (mapv :attrs actual))
                   (every? #(= :body (:tag (peek (:ancestors %)))) actual))
              :scripts))
    (require-claim-affordance! requirements body observed scan check!)
    (require-projection-surface! body target-id observed check!)
    body))

(defn- shell [prepared may-read? may-claim? csrf-for artifact]
  (let [{:keys [source compiled capabilities]} prepared
        {:keys [page fragment scope target-id fragment-route stream-route acquisition-policies] :as reader} (get-in prepared [:original :requirements :claim/reader])
        assets {"/claim-assets/htmx.js" (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"))
                "/claim-assets/sse.js" (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"))
                "/claim-assets/runtime.js" (String. ^bytes artifact StandardCharsets/UTF_8)}]
    (fn [ctx]
      (let [uri (:uri ctx)]
        (cond
          (and (= :get (:request-method ctx)) (contains? assets uri))
          {:status 200 :headers {"content-type" "text/javascript; charset=utf-8" "cache-control" "no-store"} :body (get assets uri)}
          (and (= :get (:request-method ctx)) (= page uri))
          (let [request (live/bind-request-progression ctx)
                denied {:status 403 :headers {"cache-control" "no-store"} :body "Denied"}
                selected (frontier/bind-selected-context request)]
            (if (and selected (true? (may-read? selected)))
              (let [observed (assoc (read-view! selected may-claim? csrf-for true) :id target-id)
                    node (render-fragment source capabilities observed)
                    acquisition-policy (get acquisition-policies
                                            (if (:claim-capable? observed) :claim-capable :read-only))
                    panel (live/model-fragment-panel compiled fragment scope
                            {:fragment-url (str fragment-route "?scope=" scope)
                             :stream-url (str stream-route "?scope=" scope)
                             :event "live-update"
                             :client-continuity view/reader-continuity
                             :acquisition-policy acquisition-policy})
                    recovery-csrf (:csrf observed)
                    body (page-node (assoc-in panel [1 (keyword progression-http/initial-document-attribute)]
                                              (progression-http/encode-initial-document target-id (:basis observed)))
                                    node recovery-csrf)
                    response (http/html-response (require-page-surface! (get-in prepared [:original :requirements]) body observed acquisition-policy))
                    ;; Rebind from the original request, not the initial snapshot.
                    current (frontier/bind-selected-context request)]
                (if (and current (true? (may-read? current)))
                  (assoc-in response [:headers "cache-control"] "no-store")
                  denied))
              denied))
          :else {:status 404 :headers {"content-type" "text/plain"} :body "Not found"})))))

(defn- require-static-assets!
  "Check the original static GET surface against the exact selected delegate.
   No page readers or deployment policy callbacks are invoked here."
  [delegate required runtime]
  (require! (and (map? required)
                 (= :generated-runtime (get required "/claim-assets/runtime.js")))
            :invalid-static-asset-inventory)
  (into {} (for [[path source] required
                 :let [expected (if (= :generated-runtime source)
                                  runtime
                                  (descriptor (.getBytes (slurp (io/resource source)) StandardCharsets/UTF_8)))
                       asset (delegate {:request-method :get :uri path})
                       actual (when (string? (:body asset))
                                (descriptor (.getBytes ^String (:body asset) StandardCharsets/UTF_8)))]]
             (do
               (when-not (and (= 200 (:status asset))
                              (= "text/javascript; charset=utf-8" (get-in asset [:headers "content-type"]))
                              (= expected actual))
                 (throw (ex-info "Selected Claim static asset differs from its source."
                                 {:error/type ::invalid-boot :reason :served-artifact-mismatch
                                  :path path :expected expected :actual actual
                                  :status (:status asset)})))
               [path actual]))))

(def ^:private candidate-requirements
  [:candidate/original-source :candidate/current-induction
   :candidate/browser-artifact :candidate/application-assembly])

(defn- candidate-step! [report requirement check!]
  (try
    (let [value (check!)]
      (swap! report assoc-in [:requirements requirement] :checked)
      value)
    (catch Exception error
      (let [data (ex-data error)
            status (if (#{:artifact-stamp-correspondence-failed
                          :generated-artifact-content-mismatch} (:error/kind data))
                     :stale :blocked)]
        (swap! report assoc-in [:requirements requirement] status)
        (throw (ex-info "Claim candidate applicability check failed."
                        (assoc data :candidate-requirement requirement
                               :candidate-report (assoc @report :status :blocked))
                        error))))))

(defn prepare-candidate!
  "Recheck original source, live conditional induction handles and emitted
   browser bytes before startup. Diagnostic only; not a release credential."
  [{:keys [mapped-source admission artifact-path] :as options}]
  (let [report (atom {:application-id requirements/application-id
                      :requirements (zipmap candidate-requirements (repeat :not-examined))
                      :authority :none :certificate :not-issued})
        prepared (candidate-step! report :candidate/original-source
                   (fn []
                     (let [source (model/model-source)
                           original (requirements/describe! source)
                           prepared (require-prepared-source! (prepare-backbone! options) source original)]
                       (swap! report assoc :source-fingerprint (:source-fingerprint original)
                              :original-requirements (:requirements original))
                       (require! (= (:catalog source) (get-in mapped-source [:inductive-source :catalog])) :mapped-catalog-mismatch)
                       (require! (= (select-keys source [:target-map :publication-derivations])
                                    (select-keys mapped-source [:target-map :publication-derivations])) :mapped-source-mismatch)
                       (require! (= model/document-effects (:document-effects mapped-source)) :mapped-document-effects-mismatch)
                       (require! (= (model/residual-assertion-derivations) (:residual-assertion-derivations mapped-source)) :mapped-residual-assertions-mismatch)
                       prepared)))
        proof (candidate-step! report :candidate/current-induction
                #(induction/require-current-mapped-admission! admission mapped-source))
        _ (swap! report assoc :conditional-induction
                 (select-keys proof [:catalog-fingerprint :induction-fingerprint
                                     :original-open-obligations :open-obligations :open-premises
                                     :transaction-authority :runtime-induction-gating]))
        {:keys [receipt bytes]} (candidate-step! report :candidate/browser-artifact
                                  (fn []
                                    (require! (string? artifact-path) :invalid-preparation-input)
                                    (let [receipt (build/verify-generated-artifact! (:browser prepared) artifact-path)
                                          bytes (Files/readAllBytes (.toPath (io/file artifact-path)))]
                                      (require! (= (:artifact receipt) (descriptor bytes)
                                                   (descriptor (.getBytes (String. bytes StandardCharsets/UTF_8) StandardCharsets/UTF_8))) :served-artifact-mismatch)
                                      {:receipt receipt :bytes bytes})))
        _ (swap! report assoc :artifact (:artifact receipt) :browser-stamp (:stamp receipt))
        assembly (candidate-step! report :candidate/application-assembly
                   #(require-source-application! prepared options))]
    {:prepared (assoc prepared :assembly assembly) :receipt receipt :bytes bytes
     :report (assoc @report :status :selected-checks-passed-only)}))

(defn- require-initialization-root!
  [node token admission source-id initializer checked publication-descriptor]
  (let [{:keys [observation root]} (writer-policy/activated-policy-root node admission token)
        {:keys [manifest-tx-id initialization-tx-id system-time]} observation
        fingerprints [:catalog-fingerprint :case-fingerprint :initialization-fingerprint]]
    (require! (and (= root {:initializer initializer :descriptor publication-descriptor})
                   (= source-id (:source-id observation))
                   (= (select-keys checked fingerprints) (select-keys observation fingerprints))
                   (= :matched (:manifest-envelope observation) (:initialization-envelope observation))
                   (= :checked-supplied-projection (:physical-correspondence observation))
                   (= :none (:authority observation))
                   (integer? manifest-tx-id) (integer? initialization-tx-id)
                   (< manifest-tx-id initialization-tx-id)
                   (instance? java.time.Instant system-time))
              :initialization-root-mismatch)
    (assoc observation :scope :selected-initialization-root
           :subsequent-history :not-evaluated :certificate :not-issued)))

(defn- require-admitted-candidate! [expected report receipt]
  (when (some? expected)
    (require! (and (map? (:report expected)) (map? (:receipt expected))
                   (= expected {:report report :receipt receipt}))
              :admitted-candidate-installation-mismatch)))

(defn- start-owned!
  [{:keys [admission initializer authorize-request? may-read? may-claim? csrf-for executor principal-fn
           source-id xtdb-config worker-options observe!] :as options} inspect! private? & [expected activation-check!]]
  (require! (and (every? fn? [authorize-request? may-read? may-claim? csrf-for observe!])
                 (vector? initializer)) :invalid-host-input)
  (let [{:keys [prepared receipt bytes report]} (prepare-candidate! options)
        _ (require-admitted-candidate! expected report receipt)
        _ (require-settlement-projector! executor (:source-fingerprint report))
        {:keys [assembly publication]} prepared
        checked (induction/check-mapped-initialization! admission initializer)
        {:keys [scope fragment]} (get-in prepared [:original :requirements :claim/reader])
        resolve-id (fn [ctx selected]
                     (when (and (= fragment selected)
                                (= (str "scope=" scope) (:query-string ctx)))
                       scope))
        delegate (shell prepared may-read? may-claim? csrf-for bytes)
        publication-descriptor (manifest/descriptor (:compiled prepared) (:subject-keys publication))
        transport-options {:assembled-operations (cond-> {:authorize-request? authorize-request?}
                                                  (contains? options :authority-policy)
                                                  (assoc :authority-policy (:authority-policy options)))
                           :assembled-fragments {:resolve-id resolve-id}
                           :assembled-sse {:resolve-id resolve-id :session-authorized? may-read?
                                           :sse-options {:keepalive-ms 50} :max-connections 6}}
        mapped-policy {:admission admission :initializer initializer :observe! observe!}
        effect-bindings {:executors {:request/claim executor} :principal-fn principal-fn
                         :compiled (:compiled prepared) :transport-options transport-options
                         :mapped-policy mapped-policy}
        deployment-config (cond-> (merge transport-options
                                  {:xtdb-config xtdb-config :source-id source-id
                                   :rules-context {} :live-options {} :worker-options worker-options
                                   :http-jdk {:port (get options :http-port 0)}
                                   :mapped-writer-policy mapped-policy :assembled-publication publication})
                            activation-check! (assoc :private-activation-check! activation-check!)
                            (contains? options :local-custody) (assoc :local-custody (:local-custody options))
                            (contains? options :writer-isolation) (assoc :writer-isolation (:writer-isolation options)))
        observed (atom nil)
        inspect-installation! (fn [system verifier]
                              (let [node (:xtdb/connectable system) token (:gesso.live.outbox.host/mapped-policy-token system)]
                                (require! (host/installed-binding-matches? system assembly delegate) :handler-installation-mismatch)
                                (require! (and (some? token)
                                               (identical? admission (:gesso.live.outbox.host/mapped-admission system))
                                               (identical? token (xtdb/current-submission-policy-token node))
                                               (= :open (:phase (xtdb/owned-submission-policy-state node token)))) :writer-installation-mismatch)
                                (require! (initialization/initialized? node source-id checked) :initializer-not-observed)
                                (require! (= source-id (:gesso.live.outbox/source-id system)
                                             (get-in system [host/config-key :source-id])) :source-installation-mismatch)
                                (require! (= [{:xt/id source-id :profile-version 1 :descriptor publication-descriptor}]
                                             (frontier/q-from! node ["SELECT _id, profile_version, descriptor FROM gesso_publication_manifests WHERE _id = ?" source-id]))
                                          :publication-installation-mismatch)
                                (let [provider-config (installation/require-claim-provider-config!
                                                       xtdb-config (get-in system [host/config-key :xtdb-config])
                                                       :installed-config)
                                      initial-root (require-initialization-root! node token admission source-id
                                                                                initializer checked publication-descriptor)
                                      inventory (installation/require-claim! system assembly delegate admission)
                                      effects (installation/require-effect-bindings! system assembly delegate effect-bindings)
                                      callbacks (installation/require-claim-config-callbacks! system assembly delegate
                                                                                          (assoc deployment-config :pre-traffic-check! verifier))
                                      deployment (installation/require-claim-deployment-config!
                                                  (assoc deployment-config :pre-traffic-check! verifier)
                                                  (get system host/config-key) :installed-config)
                                      publication-rules (installation/require-claim-publication-rules!
                                                         system assembly delegate (:compiled prepared) publication)
                                      worker-bindings (installation/require-claim-worker-bindings!
                                                       system assembly delegate)]
                                ;; Check only the original static GET routes on the exact
                                ;; delegate, without providers. Public HTTP is still closed.
                                (let [assets (require-static-assets! delegate
                                               (get-in prepared [:original :requirements :claim/reader :static-assets])
                                               (:artifact receipt))]
                                  {:handler :matched-installed-delegate-and-listener
                                   :source-id source-id :publication :matched-durable-manifest
                                   :artifact (get assets "/claim-assets/runtime.js")
                                   :static-assets assets :asset-observation :pre-traffic-static-delegate
                                   :initialization-root initial-root :operational-inventory inventory
                                   :effect-bindings (assoc effects :config-callbacks callbacks
                                                          :provider-config provider-config :deployment-config deployment
                                                          :publication-rules publication-rules :worker-bindings worker-bindings)
                                   :command-authority (when (contains? options :authority-policy)
                                                        (let [binding (host/read-command-authority-binding! system)]
                                                          (require! (= (:authority-policy options) (:policy binding))
                                                                    :command-authority-installation-mismatch)
                                                          {:binding binding
                                                           :authentication :trusted-deployment-resolver
                                                           :qualification :not-established}))}))))
        check-installation! (fn check-installation! [system]
                              (reset! observed (inspect-installation! system check-installation!))
                              (when inspect!
                                (let [active? (atom true)
                                      lock (Object.)
                                      id (str (random-uuid))
                                      observe-current! (fn []
                                                         (locking lock
                                                           (require! @active? :installation-probe-expired)
                                                           (let [worker (lifecycle/status (get system managed/handle-key))
                                                                 ring-status (:status ((:biff.ring/handler system)
                                                                                       {:request-method :get :uri "/claim-assets/runtime.js"}))]
                                                             (require! (and (= 503 ring-status)
                                                                            (= :waiting-for-activation (:status worker))
                                                                            (zero? (:cycles worker))
                                                                            (false? (:in-cycle? worker))) :installation-not-fenced)
                                                             {:id id :candidate-report report :browser-receipt receipt
                                                              :worker-ref (str (lifecycle/lifecycle-reference (get system managed/handle-key)))
                                                              :source-fingerprint (get-in prepared [:original :source-fingerprint])
                                                              :installation (inspect-installation! system check-installation!)
                                                              :fence {:ring-status ring-status :worker-status (:status worker)
                                                                      :cycles (:cycles worker)}})))]
                                  (try (inspect! observe-current!)
                                       (finally (locking lock (reset! active? false))))))
                              true)
        config (assoc deployment-config :pre-traffic-check! check-installation!)
        check-startup! (fn [actual-assembly actual-delegate actual-config]
                         (installation/require-claim-acquisition-bindings!
                          assembly delegate actual-assembly actual-delegate)
                         (installation/require-claim-startup-config! config actual-config)
                         (installation/require-claim-source-id! source-id (:source-id actual-config))
                         (installation/require-claim-provider-config!
                          xtdb-config (:xtdb-config actual-config) :pre-acquisition)
                         (installation/require-claim-deployment-config! config actual-config :pre-acquisition)
                         true)
        system (if private?
                 (host/install-private! assembly delegate config check-startup!)
                 (host/start! assembly delegate config check-startup!))]
    (cond-> {:system system :assembly assembly :browser-receipt receipt :candidate-report report
     :installation (merge @observed {:source-fingerprint (get-in prepared [:original :source-fingerprint])
                    :operation-summary (application/operation-summary (:operation-acquisition-assembly assembly))
                    :activation (if private? :not-performed :checked-before-request-admission)
                    :writer :matched-current-owned-generation :initializer :matched-durable-marker
                    :authority :none :certificate :not-issued})}
      inspect! (assoc :inspect-current-installation! #(inspect-installation! system check-installation!)))))

(defn start!
  "Start the selected Biff-owned Claim host using trusted deployment inputs."
  [options]
  (start-owned! options nil false))

(deftype ^:private PrivateInstallation [])
(def ^:private private-installations (java.util.WeakHashMap.))

(defn- observe-private! [running options inspect!]
  (let [system (:system running)
        worker (get system managed/handle-key)
        state (lifecycle/status worker)
        observed (inspect!)
        candidate (prepare-candidate! options)]
    (require! (and (= :waiting-for-activation (:status state))
                   (zero? (:cycles state)) (false? (:in-cycle? state))
                   (= 503 (:status ((:biff.ring/handler system)
                                    {:request-method :get :uri "/claim-assets/runtime.js"}))))
              :private-installation-not-fenced)
    (require! (= (:candidate-report running) (:report candidate)) :private-candidate-changed)
    (require! (= (:browser-receipt running) (:receipt candidate)) :private-artifact-changed)
    (require! (= observed (select-keys (:installation running) (keys observed)))
              :private-installation-changed)
    {:status :selected-private-installation-matched
     :candidate (:report candidate) :installation observed
     :worker-ref (str (lifecycle/lifecycle-reference worker))
     :activation :not-performed :release-authority :none
     :installation-eligibility :not-issued :certificate :not-issued}))

(declare read-private-installation! observe-active-private!)

(defn install-private!
  "Check the original Claim candidate and install the actual mapped owner
   without opening HTTP or worker admission. Only the exact returned owner
   can be inspected. Not a production release credential; caller must stop
   the exact returned owner. An optional expected report and receipt must
   match the candidate prepared before acquiring the writer or listener.
   The optional issuer check is captured by the host at acquisition and
   cannot be replaced by an activation caller."
  ([options] (install-private! options nil))
  ([options expected] (install-private! options expected nil))
  ([options expected qualify!]
    (require! (or (nil? qualify!) (fn? qualify!)) :invalid-activation-qualification)
    (let [owner-ref (atom nil)
          activation-check! (when qualify!
                              (fn [system]
                                (let [owner (some-> ^java.lang.ref.WeakReference @owner-ref .get)]
                                  (require! (and owner (identical? system (:system owner)))
                                            :unissued-private-installation)
                                  (read-private-installation! owner)
                                  (require! (true? (qualify!)) :activation-qualification-refused)
                                  (read-private-installation! owner)
                                  true)))
          running (start-owned! options (constantly nil) true expected activation-check!)
          token (PrivateInstallation.)
          inspect! (:inspect-current-installation! running)
          owner (assoc (dissoc running :inspect-current-installation!)
                       :private-installation-token token)]
      (try
        (observe-private! running options inspect!)
        (locking private-installations
          (.put private-installations token
                {:owner (java.lang.ref.WeakReference. owner)
                 :observe! #(observe-private! running options inspect!)
                 :observe-active! #(observe-active-private! running options inspect!)}))
        (reset! owner-ref (java.lang.ref.WeakReference. owner))
        owner
        (catch Throwable error
          (try (host/stop! (:system running))
               (catch Throwable cleanup
                 (let [failure (ex-info "Private installation cleanup is blocked."
                                        {:cleanup/stop! #(host/stop! (:system running))} error)]
                   (.addSuppressed failure cleanup)
                   (throw failure))))
          (throw error))))))

(defn read-private-installation!
  "Recheck the original installed and still-fenced owner. Copied maps and
   diagnostics are not accepted. Observations are discrete, not a credential."
  [owner]
  (let [token (:private-installation-token owner)
        entry (locking private-installations (.get private-installations token))]
    (require! (and entry (identical? owner (.get ^java.lang.ref.WeakReference (:owner entry))))
              :unissued-private-installation)
    ((:observe! entry))))

(defn activate-private-for-probe!
  "Activate only the original privately installed Claim owner, rechecking
   its source, artifact and physical bindings under the host's owner lock.
   For a trusted diagnostic on a dedicated store, not production release."
  [owner]
  (host/activate-private-for-probe! (:system owner)
    (fn [] (read-private-installation! owner) true)))

(defn probe-installation!
  "Opt-in, effectful installation probe. Inspect the exact installed host
   while request and worker admission are closed, then deliberately abort
   startup so the normal owner cleans it up. The lexical observer expires
   before cleanup. No running host or activation permission is returned;
   initialization may have durable effects on the supplied store."
  [options inspect!]
  (require! (fn? inspect!) :invalid-installation-probe)
  (let [result (volatile! nil)
        stop (ex-info "Claim installation probe complete." {})]
    (try
      (let [running (start-owned! options (fn [observe-current!]
                                           (vreset! result (inspect! observe-current!))
                                           (throw stop)) false)]
        (host/stop! (:system running))
        (require! false :installation-probe-not-stopped))
      (catch Throwable error
        ;; Cleanup failure is wrapped by the host; never mistake it for
        ;; the exact successful probe sentinel.
        (if (identical? stop error) @result (throw error))))))

(defn stop! [running] (host/stop! (:system running)))


(defn- await-activated-worker! [worker]
  (let [deadline (+ (System/nanoTime) 10000000000)]
    (loop []
      (let [{:keys [status cycles stop-requested?] :as observed} (lifecycle/status worker)]
        (cond
          (and (#{:running :idle} status) (pos? cycles) (false? stop-requested?)) observed
          (or (not (#{:starting :waiting-for-activation :running :idle} status))
              stop-requested? (>= (System/nanoTime) deadline))
          (require! false :activated-worker-not-observed)
          :else (do (Thread/sleep 10) (recur)))))))

(defn- require-active-static-assets!
  "Observe the complete installed static surface through the active listener."
  [^HttpClient client base expected]
  (require! (and (map? expected) (contains? expected "/claim-assets/runtime.js"))
            :invalid-static-asset-inventory)
  (into {} (for [[path wanted] expected
                 :let [response (.send client
                                       (-> (HttpRequest/newBuilder (URI/create (str base path)))
                                           (.timeout (Duration/ofSeconds 10)) .GET .build)
                                       (HttpResponse$BodyHandlers/ofByteArray))
                       actual (descriptor (.body response))
                       content-type (.orElse (.firstValue (.headers response) "content-type") "")]]
             (do
               (when-not (and (= 200 (.statusCode response))
                              (= "text/javascript; charset=utf-8" content-type)
                              (= wanted actual))
                 (throw (ex-info "Active Claim static asset differs from its installation."
                                 {:error/type ::invalid-boot :reason :activation-static-asset-mismatch
                                  :path path :expected wanted :actual actual
                                  :status (.statusCode response) :content-type content-type})))
               [path actual]))))

(defn- observe-active-private! [running options inspect!]
  (let [system (:system running)
        worker (get system managed/handle-key)]
    (require! (host/private-owner-active? system) :completion-owner-not-active)
    (await-activated-worker! worker)
    (let [candidate (prepare-candidate! options)
          observed (inspect!)
          assets (with-open [client (HttpClient/newHttpClient)]
                   (require-active-static-assets! client (get-in system [host/listener-key :base-url])
                                                  (:static-assets observed)))]
      (require! (and (= (:candidate-report running) (:report candidate))
                     (= (:browser-receipt running) (:receipt candidate))
                     (= observed (select-keys (:installation running) (keys observed)))
                     (= (:static-assets observed) assets)
                     (host/private-owner-active? system)) :active-private-installation-changed)
      {:candidate (:report candidate) :installation observed
       :activation {:worker-ref (str (lifecycle/lifecycle-reference worker))
                    :source-id (:source-id observed) :static-assets assets
                    :http-status 200 :completed-cycle? true}})))

(defn read-active-private-installation!
  "Observe the exact registered private owner after actual activation."
  [owner]
  (let [entry (locking private-installations (.get private-installations (:private-installation-token owner)))]
    (require! (and entry (identical? owner (.get ^java.lang.ref.WeakReference (:owner entry))))
              :unissued-private-installation)
    ((:observe-active! entry))))

(defn- probe-active!
  "Opt-in diagnostic on a dedicated store. Privately install the owner,
   recheck that exact fenced installation under the activation lock, and
   inspect its actual HTTP assets and completed worker cycle. The observer expires before
   owner cleanup; no running host or activation credential is returned.
   This starts a real worker and may leave durable initialization effects."
  [options inspect! completion-headers qualify!]
  (require! (fn? inspect!) :invalid-activation-probe)
  (let [fenced (atom nil)
        running (start-owned! options
                  (fn [observe!] (reset! fenced (observe!))) true)
        system (:system running)
        worker (get system managed/handle-key)
        installed @fenced
        active? (atom true)
        lock (Object.)]
    (try
      (require! (and installed
                     (= (:worker-ref installed) (str (lifecycle/lifecycle-reference worker)))
                     (= (:candidate-report installed) (:candidate-report running))
                     (= (:browser-receipt installed) (:browser-receipt running)))
                :activation-installation-mismatch)
      ;; Keep the original installation subject, but reacquire its evidence
      ;; at the actual private-owner activation boundary, not just at startup.
      (host/activate-private-for-probe!
       system
       (fn []
         (let [checking? (atom true)
               check-lock (Object.)
               observe! (fn []
                          (locking check-lock
                            (require! @checking? :installation-probe-expired)
                            (let [current (observe-private! running options (:inspect-current-installation! running))]
                              (require! (= (select-keys installed [:installation :worker-ref])
                                           (select-keys current [:installation :worker-ref]))
                                        :activation-installation-mismatch)
                              {:installation installed})))]
           (try
             (observe!)
             (when qualify!
               (require! (true? (qualify! observe!)) :release-probe-pre-traffic-refused))
             (observe!)
             true
             (finally (locking check-lock (reset! checking? false)))))))
      (await-activated-worker! worker)
      (with-open [client (HttpClient/newHttpClient)]
        (let [complete! (atom nil)
              observe! (fn []
                         (locking lock
                           (require! @active? :activation-probe-expired)
                           (let [current ((:inspect-current-installation! running))
                                 assets (require-active-static-assets!
                                         client (get-in system [host/listener-key :base-url])
                                         (get-in installed [:installation :static-assets]))
                                 actual (get assets "/claim-assets/runtime.js")
                                 state (lifecycle/status worker)]
                             (require! (and (= current (:installation installed))
                                            (= actual (get-in installed [:browser-receipt :artifact]))
                                            (= (:source-id current) (:source-id state))
                                            (#{:running :idle} (:status state))
                                            (pos? (:cycles state))
                                            (false? (:stop-requested? state)))
                                       :activation-observation-mismatch)
                             (cond-> {:installation installed
                              :activation {:id (:id installed) :worker-ref (:worker-ref installed)
                                           :source-id (:source-id current)
                                           :artifact actual :static-assets assets :http-status 200
                                           :completed-cycle? true}}
                               @complete! (assoc :completion (assoc (@complete!) :id (:id installed)))))))]
          (try
            (when completion-headers
              (when qualify!
                (require! (true? (qualify! observe!)) :release-probe-pre-completion-refused))
              (reset! complete! (completion/exercise! system completion-headers)))
            (inspect! observe!)
            (finally (locking lock (reset! active? false))))))
      (finally
        (try (stop! running)
             (catch Throwable error
               (throw (ex-info "Claim activation probe cleanup is blocked."
                               {:cleanup/stop! #(stop! running)} error))))))))


(defn probe-activation!
  ([options inspect!] (probe-active! options inspect! nil nil))
  ([options inspect! qualify!]
   (require! (fn? qualify!) :invalid-probe-qualification)
   (probe-active! options inspect! nil qualify!)))

(defn probe-completion!
  ([options headers inspect!] (probe-active! options inspect! headers nil))
  ([options headers inspect! qualify!]
   (require! (fn? qualify!) :invalid-probe-qualification)
   (probe-active! options inspect! headers qualify!)))
