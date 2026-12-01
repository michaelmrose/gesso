(ns gesso.assurance.operational-acquisition-inventory
  "Selected Claim trusted HTTP acquisition samples, not browser or release evidence."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http]))

(defn- satisfies-basis? [basis requirement]
  (progression/satisfied-by? basis requirement
    (keep #(xtdb/progression-witness % basis) (progression/required-bases requirement))))

(defn- response-matches? [response path scope principal status]
  (= {:method "GET" :path path :query (str "scope=" scope)
      :principal principal :status status}
     (select-keys response [:method :path :query :principal :status])))

(defn- stream-requirement [reader commit {:keys [response payload subscriptions-before subscriptions-after]}]
  (try
    (let [requirement (progression/wire->requirement (:progression payload))]
      (when (and (response-matches? response (:stream-route reader) (:scope reader) "reader" 200)
                 (str/starts-with? (or (:content-type response) "") "text/event-stream;")
                 (= (:topic reader) (get-in payload [:invalidation :topic]))
                 (= (:scope reader) (get-in payload [:invalidation :id]))
                 (= (:progression payload) (get-in payload [:invalidation :progression]))
                 (= 0 subscriptions-before) (= 1 subscriptions-after)
                 (some? commit)
                 (every? #(satisfies-basis? % (progression/requirement commit))
                         (progression/required-bases requirement)))
        requirement))
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn- fragment-matches? [reader projection requirement commit {:keys [response reads replacement]}]
  (try
    (let [{:keys [minimum result]} (first reads)
          {:keys [basis rows]} result]
      (and (some? requirement)
           (response-matches? response (:fragment-route reader) (:scope reader) "reader" 200)
           (= "no-store" (:cache-control response))
           (= requirement (http/decode-request-progression (:progression-header response)))
           (= 1 (count reads)) (progression/covers? minimum requirement)
           (satisfies-basis? basis requirement) (satisfies-basis? basis (progression/requirement commit))
           (= [projection] rows)
           (= {:tag :section :attrs {:id (:target-id reader)}
               :content [{:tag :span :attrs {:data-field "status"} :content [(name (:status projection))]}
                         {:tag :span :attrs {:data-field "helper"} :content [(:helper projection)]}]}
              replacement)))
    (catch clojure.lang.ExceptionInfo _ false)))

(defn compare-acquisition!
  "Compare one trusted same-host reader sample. Missing or denied reads earn
   no positive route credit. No evidence of browser adoption is inferred."
  [{:keys [source-fingerprint settlement stream fragment] :as sample}]
  (when-not (map? sample)
    (throw (ex-info "Expected an acquisition sample map." {:error/type ::invalid-sample})))
  (let [{:keys [application-id requirements] fingerprint :source-fingerprint}
        (requirements/describe! (model/model-source))
        reader (:claim/reader requirements)
        commit (get-in settlement [:authoritative :basis])
        projection (get-in settlement [:authoritative :projection])
        bound? (and (= fingerprint source-fingerprint)
                    (= :confirmed (:resolution settlement))
                    (= :request/claimed (:outcome settlement))
                    (= {:status :claimed :helper "helper-1"} projection))
        requirement (when bound? (stream-requirement reader commit stream))
        stream-id [application-id :stream-route (:fragment reader)]
        fragment-id [application-id :fragment-route (:fragment reader)]
        required #{stream-id fragment-id}
        observed (cond-> #{} requirement (conj stream-id)
                   (and bound? (fragment-matches? reader projection requirement commit fragment)) (conj fragment-id))
        denied (cond-> #{}
                 (and bound? (response-matches? (:denied stream) (:stream-route reader) (:scope reader) "other" 403)
                      (= 0 (:subscriptions-before stream) (:subscriptions-after-denial stream))) (conj stream-id)
                 (and bound? (response-matches? (:denied fragment) (:fragment-route reader) (:scope reader) "other" 403)
                      (= "no-store" (get-in fragment [:denied :cache-control]))
                      (= "Fragment request not admitted." (get-in fragment [:denied :body]))
                      (= [] (:denied-reads fragment))) (conj fragment-id))]
    {:scope :selected-claim-acquisition-observation-comparison :source-fingerprint fingerprint
     :required-dispatch required :observed-dispatch observed :unobserved-dispatch (set/difference required observed)
     :observed-denials denied :unobserved-denials (set/difference required denied)
     :observer-premise :trusted-same-host-sample :browser-adoption :not-observed
     :generation-correspondence :not-established :physical-refinement :not-established
     :authority :none :certificate :not-issued}))
