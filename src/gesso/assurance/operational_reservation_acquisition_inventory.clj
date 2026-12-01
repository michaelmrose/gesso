(ns gesso.assurance.operational-reservation-acquisition-inventory
  "Selected trusted Reservation reader observations, not browser adoption."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-transition :as transition]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http]))

(defn- satisfies-basis? [basis requirement]
  (and (some? basis) (some? requirement)
       (progression/satisfied-by? basis requirement
         (keep #(xtdb/progression-witness % basis) (progression/required-bases requirement)))))

(defn- response? [row path slot principal status]
  (= {:method "GET" :path path :query (str "scope=" slot) :principal principal :status status}
     (select-keys row [:method :path :query :principal :status])))

(defn- observe-publication [surface slot graph closure {:keys [operation before settlement payload fragment reads]}]
  (try
    (let [basis (get-in settlement [:authoritative :basis])
          state (get-in settlement [:authoritative :projection])
          requirement (progression/wire->requirement (:progression payload))
          {:keys [minimum result]} (first reads)]
      (when (and (= :confirmed (:resolution settlement)) (= operation (:outcome settlement))
                 (= :matched-abstract-transition
                    (:status (transition/require-transition! graph closure operation before {} state)))
                 (= {:topic (:publication-topic surface) :id slot}
                    (select-keys (:invalidation payload) [:topic :id]))
                 (= (:progression payload) (get-in payload [:invalidation :progression]))
                 (seq (progression/required-bases requirement)) (some? basis)
                 (every? #(satisfies-basis? % (progression/requirement basis))
                         (progression/required-bases requirement)))
        {:stream true
         :fragment (and (response? fragment (:fragment-route surface) slot :reader 200)
                        (= "no-store" (:cache-control fragment))
                        (= requirement (http/decode-request-progression (:progression-header fragment)))
                        (= 1 (count reads)) (progression/covers? minimum requirement)
                        (satisfies-basis? (:basis result) requirement)
                        (satisfies-basis? (:basis result) (progression/requirement basis))
                        (= state (:state result))
                        (= {:tag :section :attrs {:id (reservation/target-id slot)}
                            :content [{:tag :span :attrs nil :content [(name (:slot/status state))]}]}
                           (:replacement fragment)))}))
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn compare-acquisition!
  "Require distinct source operations, a reader stream and per-operation
   progression-aware GETs. Caller supplies trusted serial same-host samples."
  [{:keys [source-fingerprint slot stream denied-stream denied-fragment denied-reads
           subscriptions-before subscriptions-after-denial subscriptions-after publications] :as sample}]
  (when-not (map? sample)
    (throw (ex-info "Expected Reservation acquisition sample." {:error/type ::invalid-sample})))
  (let [{:keys [surface catalog operation-ids application-id] fingerprint :source-fingerprint} (reservation/describe!)
        graph (dependency/build-application-dependency-graph! catalog)
        closure (dependency/check-application-dependencies! catalog graph)
        bound? (and (= fingerprint source-fingerprint) (string? slot))
        connected? (and bound? (response? stream (:stream-route surface) slot :reader 200)
                        (str/starts-with? (or (:content-type stream) "") "text/event-stream;")
                        (= 0 subscriptions-before) (= 1 subscriptions-after))
        groups (group-by :operation publications)
        matches (if connected?
                  (into {} (keep (fn [[op rows]]
                                   (when (and (operation-ids op) (= 1 (count rows)))
                                     [op (observe-publication surface slot graph closure (first rows))]))) groups) {})
        streams (into #{} (keep (fn [[op row]] (when (:stream row) op))) matches)
        fragments (into #{} (keep (fn [[op row]] (when (:fragment row) op))) matches)
        stream-id [application-id :stream-route (:fragment surface)]
        fragment-id [application-id :fragment-route (:fragment surface)]
        required #{stream-id fragment-id}
        observed (cond-> #{} (= operation-ids streams) (conj stream-id)
                             (= operation-ids fragments) (conj fragment-id))
        denied (cond-> #{}
                 (and bound? (response? denied-stream (:stream-route surface) slot :anonymous 403)
                      (= 0 subscriptions-before subscriptions-after-denial)) (conj stream-id)
                 (and bound? (response? denied-fragment (:fragment-route surface) slot :anonymous 403)
                      (= "no-store" (:cache-control denied-fragment))
                      (= "Fragment request not admitted." (:body denied-fragment))
                      (= [] denied-reads)) (conj fragment-id))]
    {:scope :selected-reservation-acquisition-observation-comparison :source-fingerprint fingerprint
     :required-operations operation-ids :observed-publications streams :observed-fragment-operations fragments
     :missing-publications (set/difference operation-ids streams)
     :missing-fragment-operations (set/difference operation-ids fragments)
     :required-dispatch required :observed-dispatch observed :unobserved-dispatch (set/difference required observed)
     :observed-denials denied :unobserved-denials (set/difference required denied)
     :observer-premise :trusted-same-host-sample :browser-adoption :not-observed
     :generation-correspondence :not-established :physical-refinement :not-established
     :authority :none :certificate :not-issued}))
