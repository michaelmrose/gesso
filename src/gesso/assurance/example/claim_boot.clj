(ns gesso.assurance.example.claim-boot
  "Source-owned Claim assembly and canonical Biff startup. Trusted deployment
   inputs still own physical model execution and access policy."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-choreo :as choreo]
            [gesso.assurance.example.claim-view :as view]
            [gesso.http :as http]
            [gesso.live.acquisition-preflight :as acquisition]
            [gesso.live.application-preflight :as application]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.model :as live-model]
            [gesso.live.operation-acquisition-preflight :as operation-acquisition]
            [gesso.live.optimistic.capability :as capability]
            [gesso.live.optimistic.execution-preflight :as execution]
            [gesso.live.optimistic.preflight :as operation-preflight]
            [gesso.live.optimistic.route-preflight :as route]
            [gesso.live.optimistic.server :as server]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.initialization :as initialization]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.ui :as ui]
            [gesso.model.inductive-plan :as induction])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.security MessageDigest]
           [java.util HexFormat]))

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
    {:realization-options-var 'gesso.assurance.example.claim-browser/realization-options}))

(defn- projection! [ctx]
  (let [{:keys [basis rows]} (frontier/q-with-basis! ctx
                              ["SELECT r.status, a.helper FROM requests r LEFT JOIN request_assignments a ON r._id = a.request_id WHERE r._id = ?" "r1"])]
    {:basis basis :row (first rows)}))

(defn- read-view! [ctx may-claim? csrf-for]
  (let [{:keys [row] :as projection} (projection! ctx)
        eligible? (and (= :open (:status row)) (true? (may-claim? ctx)))]
    (assoc projection :may-claim? eligible? :open? (= :open (:status row))
           :csrf (when eligible? (csrf-for ctx))
           :anti-forgery-token (ui/anti-forgery-token ctx))))

(defn- render-fragment [source capabilities {:keys [id row anti-forgery-token] :as observed}]
  (let [ctx (ui/with-optimistic-operation-capabilities {:anti-forgery-token anti-forgery-token} capabilities)
        control (view/claim-control source ctx observed)]
    (cond-> [:section {:id id} [:span {:data-field "status"} (some-> (:status row) name)]
             [:span {:data-field "helper"} (or (:helper row) "unassigned")]]
      control (conj control))))

(defn- publication-profile [source]
  (let [contributions (mapcat :contributions (vals (:publication-derivations source)))
        subject-keys (into {} (map (juxt :topic :field)) contributions)
        entities (reduce (fn [m {:keys [target topic]}] (update m (second target) (fnil conj #{}) topic)) {} contributions)]
    {:subject-keys subject-keys :model-entity-topics entities :require-derived-model? true
     :operation-model-entities {:request/claim (set (keys entities))}}))

(defn prepare!
  "Prepare the selected application; no provider or listener is started."
  [{:keys [artifact-path executor principal-fn may-read? may-claim? csrf-for]}]
  (require! (and (string? artifact-path) (every? fn? [executor principal-fn may-read? may-claim? csrf-for])) :invalid-preparation-input)
  (let [source (model/model-source) original (requirements/describe! source) r (:requirements original)
        {:keys [fragment-route stream-route fragment scope target-id]} (:claim/reader r)
        op (:claim/operation r) derived (choreo/derive! source)
        browser (entrypoint/compile-browser-assembly! (browser-declaration))
        caps (capability/operation-capabilities (get-in browser [:plan-registry :plans]))
        operation (server/operation (merge (:direct-options (:source derived))
                                      {:execute! executor :published-change-topics (:claim/publication-topics r)}))
        operations (operation-preflight/require-operation-assembly!
                    {:name :example/claim-operations :browser-assembly browser
                     :operation-capabilities caps :server-operations {op operation}})
        routes (route/require-route-assembly!
                {:name :example/claim-routes :operation-assembly operations
                 :route-capabilities {op (route/route-capability
                                          {:operation op :method (get-in r [:claim/route :method])
                                           :path (get-in r [:claim/route :path]) :transports #{:htmx}})}})
        prepared-server (server/server {:principal-fn principal-fn :operations {op operation}})
        exec (execution/require-execution-assembly! {:name :example/claim-execution :route-assembly routes :server prepared-server})
        pub (publication-profile source)
        compiled (live-model/compile-live-app
                  {:response http/html-response
                   :scopes {fragment {:topic :example/request-list :id-key :request/location-id
                                      :authorized? (fn [ctx id] (and (= scope id) (true? (may-read? ctx))))}}
                   :graph (into {} (map (fn [[topic field]] [topic [{:scope fragment :id-key field}]])) (:subject-keys pub))
                   :fragments {fragment {:scope fragment :id-fn (constantly target-id)
                                         :query (fn [ctx _] (assoc (read-view! ctx may-claim? csrf-for) :id target-id))
                                         :render (partial render-fragment source caps) :swap :outerHTML}}})
        realization (acquisition/require-acquisition-realization!
                     {:name :example/claim-reader :live-app compiled :fragment fragment
                      :fragment-route (acquisition/fragment-route {:fragment fragment :path fragment-route})
                      :stream-route (acquisition/stream-route {:fragment fragment :path stream-route})})
        reads (acquisition/require-acquisition-assembly! {:name :example/claim-acquisition :live-app compiled :realizations {fragment realization}})
        backbone (operation-acquisition/require-operation-acquisition-assembly!
                   {:name :example/claim-backbone :execution-assembly exec :acquisition-assembly reads})
        report (requirements/compare-prepared! source exec)
        assembly (application/require-application-assembly!
                  {:name requirements/application-id :operation-acquisition-assembly backbone :browser-artifact-path artifact-path})]
    (require! (every? #{:matched-prepared} (map (:dispositions report) [:claim/operation :claim/roles :claim/route :claim/publication-topics]))
              :original-requirements-not-covered)
    {:source source :original original :assembly assembly :compiled compiled :capabilities caps
     :browser browser :publication pub :prepared-server prepared-server}))

(defn- descriptor [^bytes bytes]
  {:algorithm :sha-256 :digest (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") bytes))
   :size (alength bytes)})

(defn- shell [prepared may-read? may-claim? csrf-for artifact]
  (let [{:keys [source compiled capabilities]} prepared
        {:keys [page fragment scope target-id fragment-route stream-route acquisition-policies]} (get-in prepared [:original :requirements :claim/reader])
        assets {"/claim-assets/htmx.js" (slurp (io/resource "META-INF/resources/webjars/htmx.org/2.0.7/dist/htmx.min.js"))
                "/claim-assets/sse.js" (slurp (io/resource "META-INF/resources/webjars/htmx-ext-sse/2.2.4/dist/sse.js"))
                "/claim-assets/runtime.js" (String. ^bytes artifact StandardCharsets/UTF_8)}]
    (fn [ctx]
      (let [uri (:uri ctx)]
        (cond
          (and (= :get (:request-method ctx)) (contains? assets uri))
          {:status 200 :headers {"content-type" "text/javascript; charset=utf-8" "cache-control" "no-store"} :body (get assets uri)}
          (and (= :get (:request-method ctx)) (= page uri))
          (if (true? (may-read? ctx))
            (let [observed (assoc (read-view! ctx may-claim? csrf-for) :id target-id)
                  node (render-fragment source capabilities observed)
                  panel (live/model-fragment-panel compiled fragment scope
                          {:fragment-url (str fragment-route "?scope=" scope)
                           :stream-url (str stream-route "?scope=" scope)
                           :event "live-update"
                           :acquisition-policy (get acquisition-policies
                                                    (if (true? (may-claim? ctx)) :claim-capable :read-only))})]
              (assoc-in (http/html-response [:html [:head [:meta {:charset "utf-8"}] [:title "Claim example"] [:link {:rel "icon" :href "data:,"}]]
                                [:body (assoc panel 3 node) [:script {:src "/claim-assets/htmx.js"}]
                                 [:script {:src "/claim-assets/sse.js"}] (ui/live-script {:src "/claim-assets/runtime.js"})]])
                        [:headers "cache-control"] "no-store"))
            {:status 403 :headers {"cache-control" "no-store"} :body "Denied"})
          :else {:status 404 :headers {"content-type" "text/plain"} :body "Not found"})))))

(defn start!
  "Start the selected Biff-owned Claim host using a built artifact and trusted
   physical executor, mapped source, admission, seed and access callbacks.
   Return the exact running system and selected installation observations."
  [{:keys [mapped-source admission initializer authorize-request? may-read? may-claim? csrf-for
           source-id xtdb-config worker-options observe! artifact-path] :as options}]
  (require! (and (every? fn? [authorize-request? may-read? may-claim? csrf-for observe!])
                 (vector? initializer)) :invalid-host-input)
  (let [prepared (prepare! options) {:keys [source assembly browser publication]} prepared
        _ (require! (= (:catalog source) (get-in mapped-source [:inductive-source :catalog])) :mapped-catalog-mismatch)
        _ (require! (= (select-keys source [:target-map :publication-derivations])
                       (select-keys mapped-source [:target-map :publication-derivations])) :mapped-source-mismatch)
        _ (require! (= model/document-effects (:document-effects mapped-source)) :mapped-document-effects-mismatch)
        _ (require! (= (model/residual-assertion-derivations) (:residual-assertion-derivations mapped-source)) :mapped-residual-assertions-mismatch)
        _ (induction/require-current-mapped-admission! admission mapped-source)
        checked (induction/check-mapped-initialization! admission initializer)
        receipt (build/verify-generated-artifact! browser artifact-path)
        bytes (Files/readAllBytes (.toPath (io/file artifact-path)))
        _ (require! (= (:artifact receipt) (descriptor bytes)
                         (descriptor (.getBytes (String. bytes StandardCharsets/UTF_8) StandardCharsets/UTF_8))) :served-artifact-mismatch)
        scope (get-in prepared [:original :requirements :claim/reader :scope])
        resolve-id (fn [ctx _] (when (= (str "scope=" scope) (:query-string ctx)) scope))
        check-installation! (fn [system]
                              (let [node (:xtdb/connectable system) token (:gesso.live.outbox.host/mapped-policy-token system)]
                                (require! (and (identical? admission (:gesso.live.outbox.host/mapped-admission system))
                                               (identical? token (xtdb/current-submission-policy-token node))
                                               (= :open (:phase (xtdb/owned-submission-policy-state node token)))) :writer-installation-mismatch)
                                (require! (initialization/initialized? node source-id checked) :initializer-not-observed)
                                true))
        config {:pre-traffic-check! check-installation! :xtdb-config xtdb-config :source-id source-id :rules-context {} :live-options {}
                :worker-options worker-options :http-jdk {}
                :mapped-writer-policy {:admission admission :initializer initializer :observe! observe!}
                :assembled-publication publication
                :assembled-operations {:authorize-request? authorize-request?}
                :assembled-fragments {:resolve-id resolve-id}
                :assembled-sse {:resolve-id resolve-id :session-authorized? may-read? :sse-options {:keepalive-ms 50} :max-connections 6}}
        system (host/start! assembly (shell prepared may-read? may-claim? csrf-for bytes) config)]
    {:system system :assembly assembly :browser-receipt receipt
     :installation {:source-fingerprint (get-in prepared [:original :source-fingerprint])
                    :operation-summary (application/operation-summary (:operation-acquisition-assembly assembly))
                    :activation :checked-before-request-admission
                    :writer :matched-current-owned-generation :initializer :matched-durable-marker
                    :artifact (:artifact receipt) :authority :none :certificate :not-issued}}))

(defn stop! [running] (host/stop! (:system running)))
