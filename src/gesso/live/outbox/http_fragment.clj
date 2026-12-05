(ns gesso.live.outbox.http-fragment
  "Selected canonical authoritative fragment GET transport. The admitted
   assembly supplies the route, fragment, query, renderer and scope policy."
  (:require [clojure.string :as str]
            [gesso.live.application-preflight :as application]
            [gesso.live.core :as live]
            [gesso.live.outbox.http-route :as route]
            [gesso.live.outbox.managed-html :as managed-html]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http]))

(defn- reject! [reason data]
  (throw (ex-info "Canonical fragment transport not admitted."
                  (assoc data :error/type :gesso.live.outbox/invalid-http-fragment
                         :reason reason))))

(defn- selected-routes! [assembly]
  (let [acquisition (:operation-acquisition-assembly assembly)
        realizations (get-in acquisition [:acquisition-assembly :realizations])
        operations (get-in acquisition [:execution-assembly :route-assembly :routes])
        other-paths (concat (map :path (vals operations))
                            (map (comp :path :stream-route val) realizations))]
    (reduce (fn [selected [id {:keys [fragment-route fragment live-app]}]]
              (let [path (:path fragment-route)
                    parts (route/route-segments path)]
                (when-not (and parts (= :get (:method fragment-route))
                               (= :gesso.live.core/render-fragment-response
                                  (:boundary fragment-route)))
                  (reject! :unsupported-fragment-route {:fragment id}))
                (when (some #(route/templates-overlap? path %)
                            (concat (map :path selected) other-paths))
                  (reject! :ambiguous-fragment-route {:path path}))
                (conj selected {:path path :fragment fragment :live-app live-app
                                :transport-segments parts})))
            [] (sort-by (comp pr-str key) realizations))))

(defn- denied [status]
  {:status status :headers {"cache-control" "no-store"
                            "content-type" "text/plain; charset=utf-8"}
   :body "Fragment request not admitted."})

(defn- valid-id? [id]
  (or (and (string? id) (not (str/blank? id)))
      (keyword? id) (integer? id) (uuid? id)))

(defn- response-witness [basis fragment-id minimum]
  (try
    (progression-http/encode-response-witness
     {:version 1 :fragment-id fragment-id :basis basis :minimum minimum
      :advances (into [] (keep #(xtdb/progression-witness % basis))
                      (progression/required-bases minimum))})
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn wrap-handler
  "Own every method on the selected fragment routes. :resolve-id is a
   trusted (fn [request fragment-name] id-or-nil) mapping from the physical
   request to a scope instance (e.g. authenticated session or URI captures).
   It selects identity, not authority. The original compiled scope policy
   still authorizes every read with progression bound before query/render.
   After serialization, resolve and authorize the same scope again at a
   freshly selected read frontier before returning any protected bytes.
   This is a server handoff check, not atomic with later browser adoption.
   Use canonical checked HTML serialization rather than arbitrary response
   builders. No automatic request authentication or universal read coverage
   is implied. Other routes retain the existing trusted fallback."
  [assembly fallback options]
  (when-not (and (map? options) (= #{:resolve-id} (set (keys options)))
                 (fn? (:resolve-id options)))
    (reject! :invalid-fragment-options {}))
  (when-not (and (fn? fallback) (application/application-assembly? assembly))
    (reject! :invalid-fragment-assembly {}))
  (let [routes (selected-routes! assembly)
        resolve-id (:resolve-id options)]
    (fn [request]
      (if-let [selected (route/matching-route routes (:uri request))]
        (cond
          (not= :get (:request-method request)) (denied 405)
          (not (application/application-assembly? assembly))
          (reject! :stale-fragment-assembly {})
          :else
          (if-let [context (route/selected-read-context selected request)]
            (let [id (resolve-id context (:fragment selected))]
              (if-not (valid-id? id)
                (denied 400)
                (try
                  (let [{:keys [live-app fragment]} selected
                        {:keys [response basis]}
                        (frontier/observe-selected-projection
                         context #(live/render-fragment-response
                                   live-app context fragment id
                                   {:response managed-html/html-response}))]
                    ;; The initial query retains its admitted snapshot. Do not
                    ;; reuse that snapshot to decide whether disclosure is
                    ;; still permitted, or resolve a different scope for it.
                    (if-let [current (route/selected-read-context selected request)]
                      (if (and (= id (resolve-id current fragment))
                               (live/authorized-for-scope?
                                live-app current
                                (live/fragment-scope-name live-app fragment) id))
                        (let [response (assoc-in response [:headers "cache-control"] "no-store")]
                          (if basis
                            (if-let [wire (response-witness basis (live/fragment-dom-id live-app fragment id)
                                                            (progression-http/progression-from-request request))]
                              (assoc-in response [:headers progression-http/response-header-name] wire)
                              (denied 409))
                            response))
                        (denied 403))
                      (denied 403)))
                  (catch clojure.lang.ExceptionInfo e
                    (if (= :gesso.live/not-authorized (:error/type (ex-data e)))
                      (denied 403)
                      (throw e))))))
            (denied 400)))
        (fallback request)))))
