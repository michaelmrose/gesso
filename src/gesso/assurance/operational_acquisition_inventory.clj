(ns gesso.assurance.operational-acquisition-inventory
  "Selected Claim trusted HTTP acquisition samples, not browser or release evidence."
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.set :as set]
            [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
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

(defn- advisory-matches? [reader requirement commit prior advisory]
  (try
    (let [{:keys [initial-reads fragment-reads effects inflight queued-refresh? queued-requirements]} advisory
          {:keys [basis rows]} (first initial-reads)]
      (and (some? requirement)
           (= 1 (count initial-reads)) (= [{:status :open}] rows)
           (xtdb/basis-advances? basis commit)
           (= (reader-observation/expected-fragment (:target-id reader) "open" "unassigned") prior)
           (= [] fragment-reads effects) (nil? inflight) (false? queued-refresh?)
           (= #{requirement} queued-requirements)))
    (catch clojure.lang.ExceptionInfo _ false)))

(defn- refresh-coordination-matches? [requirement {:keys [bound without-swap adopted finished] :as coordination}]
  (let [inflight (:inflight bound)
        idle {:inflight nil :queued-refresh? false :queued-advisory? false :queued-requirements #{}}]
    (and (= #{:bound :without-swap :adopted :finished} (set (keys coordination)))
         (pos-int? (:generation inflight))
         (= "reader-refresh" (:request-id inflight))
         (= (assoc idle :inflight {:generation (:generation inflight)
                                   :request-id (:request-id inflight)
                                   :requirements #{requirement}
                                   :authoritative nil :adopted? false :advisory? false}) bound)
         (= (assoc idle :queued-requirements #{requirement}) without-swap)
         (= (assoc-in bound [:inflight :adopted?] true) adopted)
         (= idle finished))))

(defn- fragment-matches? [reader projection requirement commit prior-basis {:keys [response reads replacement coordination]}]
  (try
    (let [{:keys [minimum result]} (first reads)
          {:keys [basis rows]} result]
      (and (some? requirement)
           (response-matches? response (:fragment-route reader) (:scope reader) "reader" 200)
           (= "no-store" (:cache-control response))
           (= requirement (http/decode-request-progression (:progression-header response)))
           (= 1 (count reads)) (progression/covers? minimum requirement)
           (xtdb/basis-advances? prior-basis basis)
           (satisfies-basis? basis requirement) (satisfies-basis? basis (progression/requirement commit))
           (refresh-coordination-matches? requirement coordination)
           (= [projection] rows)
           (= (reader-observation/expected-fragment (:target-id reader) (name (:status projection)) (:helper projection))
              replacement)))
    (catch clojure.lang.ExceptionInfo _ false)))

(defn compare-acquisition!
  "Compare one trusted same-host reader sample. Missing or denied reads earn
   no positive route credit. No evidence of browser adoption is inferred."
  [{:keys [source-fingerprint settlement stream fragment advisory] :as sample}]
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
                   (and bound? (advisory-matches? reader requirement commit (:prior fragment) advisory)
                        (fragment-matches? reader projection requirement commit (get-in advisory [:initial-reads 0 :basis]) fragment)) (conj fragment-id))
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

(defn required-reconnect-report []
  {:scope :selected-claim-interrupted-reader-acquisition
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :worker-acknowledgment :matched-retained-receipt
   :interest-retirement :observed :authorized-reconnect :observed
   :headerless-reacquisition :observed :revoked-reader-refusal :observed
   :additional-dispatch :not-observed
   :browser-adoption :not-observed :observer-premise :trusted-same-host-sample
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare-reconnect!
  "Match acknowledged dispatch, interrupted reader interest and authorized
   HTTP reacquisition, without inferring physical browser adoption."
  [{:keys [source-fingerprint settlement stream reconnect]}]
  (let [{:keys [requirements] fingerprint :source-fingerprint}
        (requirements/describe! (model/model-source))
        reader (:claim/reader requirements)
        commit (get-in settlement [:authoritative :basis])
        projection (get-in settlement [:authoritative :projection])
        requirement (when commit (stream-requirement reader commit stream))
        {:keys [worker-counts dispatches outbox-before outbox-after interests denied-stream reopened-stream fragment
                revoked dispatch-stats]} reconnect
        connected {:subscription-count 1 :active-consumer-count 1 :indexed-scope-count 1}
        retired {:subscription-count 0 :active-consumer-count 0 :indexed-scope-count 0}
        {:keys [minimum result]} (first (:reads fragment))]
    (when-not
     (and (= fingerprint source-fingerprint)
          (= :confirmed (:resolution settlement)) (= :request/claimed (:outcome settlement))
          (= {:status :claimed :helper "helper-1"} projection)
          (some? requirement)
          (= [connected retired retired connected retired] interests)
          (vector? dispatches) (seq dispatches)
          (= [(count dispatches) (count dispatches)] worker-counts)
          (set? outbox-before) (= outbox-before outbox-after)
          (= (count dispatches) (count outbox-before))
          (= (set (map :intent-id dispatches)) (set (map :xt/id outbox-before)))
          (= (count dispatches) (count (set (map :receipt-id dispatches))))
          (= #{:request :request-assignment} (set (map :gesso.live.outbox/topic outbox-before)))
          (every? (fn [{:keys [intent-id lease-id receipt-id worker-id status progression]}]
                    (let [row (some #(when (= intent-id (:xt/id %)) %) outbox-before)]
                      (and (= :dispatch-accepted status (:gesso.live.outbox/status row))
                           (uuid? intent-id) (uuid? lease-id) (uuid? receipt-id)
                           (= lease-id (:gesso.live.outbox/lease-id row))
                           (= receipt-id (:gesso.live.outbox/dispatch-receipt-id row))
                           (= worker-id (:gesso.live.outbox/lease-owner row))
                           (= :gesso.live/synchronous-source (:gesso.live.outbox/dispatch-adapter row))
                           (= (identity/raw-value (:command-id settlement)) (:gesso.live.outbox/command-id row))
                           (= :request/claim (:gesso.live.outbox/operation row))
                           (= (:scope reader) (:gesso.live.outbox/subject-id row))
                           (= :gesso.live/refresh (:gesso.live.outbox/purpose row))
                           (some? progression)))) dispatches)
          ;; A client may discard the connection after the first frame. Both
          ;; source dispatches remain part of the provider-side oracle.
          (progression/covers? (apply progression/compose (map :progression dispatches)) requirement)
          (response-matches? denied-stream (:stream-route reader) (:scope reader) "other" 403)
          (response-matches? (:stream revoked) (:stream-route reader) (:scope reader) "reader" 403)
          (response-matches? (:fragment revoked) (:fragment-route reader) (:scope reader) "reader" 403)
          (nil? (get-in revoked [:fragment :progression-header]))
          (= "no-store" (get-in revoked [:fragment :cache-control]))
          (= "Fragment request not admitted." (get-in revoked [:fragment :body]))
          (= [] (:reads revoked)) (= retired (:interest revoked))
          (vector? dispatch-stats) (= 2 (count dispatch-stats))
          (let [[before after] dispatch-stats]
            (and (= #{:fanout-count :attempted-count :accepted-count} (set (keys before)))
                 (every? #(and (integer? %) (not (neg? %))) (vals before))
                 (pos? (:attempted-count before)) (= before after)))
          (response-matches? reopened-stream (:stream-route reader) (:scope reader) "reader" 200)
          (str/starts-with? (or (:content-type reopened-stream) "") "text/event-stream;")
          (nil? (:progression-header reopened-stream))
          (response-matches? (:response fragment) (:fragment-route reader) (:scope reader) "reader" 200)
          (nil? (get-in fragment [:response :progression-header]))
          (= "no-store" (get-in fragment [:response :cache-control]))
          (= 1 (count (:reads fragment))) (some? minimum)
          ;; Headerless HTTP still selects a trusted server read frontier.
          (satisfies-basis? (:basis result) minimum)
          (every? #(satisfies-basis? (:basis result) (:progression %)) dispatches)
          (satisfies-basis? (:basis result) requirement)
          (satisfies-basis? (:basis result) (progression/requirement commit))
          (= [projection] (:rows result))
          (= (reader-observation/expected-fragment (:target-id reader) "claimed" "helper-1") (:replacement fragment))
          (response-matches? (:denied fragment) (:fragment-route reader) (:scope reader) "other" 403)
          (= "no-store" (get-in fragment [:denied :cache-control]))
          (= "Fragment request not admitted." (get-in fragment [:denied :body]))
          (= [] (:denied-reads fragment)))
      (throw (ex-info "Selected interrupted reader acquisition incomplete or mismatched."
                      {:error/type ::invalid-reconnect-observation})))
    (required-reconnect-report)))

(defn required-interrupted-publication-report []
  {:scope :selected-claim-disconnect-before-publication
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :interest-retirement :observed :publication-without-reader :observed
   :authorized-reconnect :observed :headerless-reacquisition :observed
   :browser-adoption :not-observed :observer-premise :trusted-same-host-sample
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn interrupted-publication-cut?
  "Require source fanout during a fully retired interest interval, not a
   pending delivery or a delivery to a replacement subscription."
  [publication]
  (let [keys #{:subscription-count :active-consumer-count :indexed-scope-count
               :pending-count :fanout-count :attempted-count :accepted-count}
        [before after] publication]
    (and (vector? publication) (= 2 (count publication))
         (every? #(and (= keys (set (clojure.core/keys %)))
                       (every? nat-int? (vals %))
                       (every? zero? (map % [:subscription-count :active-consumer-count
                                             :indexed-scope-count :pending-count]))) publication)
         (< (:fanout-count before) (:fanout-count after))
         (= (:attempted-count before) (:attempted-count after))
         (< (:accepted-count before) (:accepted-count after)))))

(defn compare-interrupted-publication!
  "Match one selected disconnect-before-publication and reacquisition history.
   The replacement is observed HTML plus portable coordination, not a DOM."
  [{:keys [source-fingerprint settlement initial interruption publication dispatches
           denied-stream denied-interest reopened-stream reopened-interest retired fragment]}]
  (let [{:keys [requirements] fingerprint :source-fingerprint}
        (requirements/describe! (model/model-source))
        reader (:claim/reader requirements)
        commit (get-in settlement [:authoritative :basis])
        projection (get-in settlement [:authoritative :projection])
        connected {:subscription-count 1 :active-consumer-count 1 :indexed-scope-count 1}
        empty-interest (zipmap (keys connected) (repeat 0))
        {:keys [minimum result]} (first (:reads fragment))
        {:keys [bound without-swap adopted finished]} (:coordination fragment)
        inflight (:inflight bound)
        idle {:inflight nil :queued-refresh? false :queued-advisory? false :queued-requirements #{}}
        stream? #(and (response-matches? % (:stream-route reader) (:scope reader) "reader" 200)
                      (str/starts-with? (or (:content-type %) "") "text/event-stream;")
                      (nil? (:progression-header %)))]
    (when-not
     (try
       (and (= fingerprint source-fingerprint)
            (= :confirmed (:resolution settlement)) (= :request/claimed (:outcome settlement))
            (= {:status :claimed :helper "helper-1"} projection)
            (= [{:status :open}] (:rows initial)) (xtdb/basis-advances? (:basis initial) commit)
            (stream? (:original-stream interruption)) (stream? reopened-stream)
            (= connected (:connected interruption) reopened-interest)
            (= empty-interest (:retired interruption) denied-interest retired)
            (interrupted-publication-cut? publication)
            (vector? dispatches) (seq dispatches)
            (every? #(and (= :dispatch-accepted (:status %)) (some? (:progression %))
                          (every? (fn [basis] (satisfies-basis? basis (progression/requirement commit)))
                                  (progression/required-bases (:progression %)))
                          (every? (fn [basis] (xtdb/basis-advances? (:basis initial) basis))
                                  (progression/required-bases (:progression %)))
                          (satisfies-basis? (:basis result) (:progression %))) dispatches)
            (response-matches? denied-stream (:stream-route reader) (:scope reader) "other" 403)
            (response-matches? (:response fragment) (:fragment-route reader) (:scope reader) "reader" 200)
            (nil? (get-in fragment [:response :progression-header]))
            (= "no-store" (get-in fragment [:response :cache-control]))
            (= 1 (count (:reads fragment))) (some? minimum)
            (satisfies-basis? (:basis result) minimum)
            (satisfies-basis? (:basis result) (progression/requirement commit))
            (xtdb/basis-advances? (:basis initial) (:basis result))
            (= [projection] (:rows result))
            (= (reader-observation/expected-fragment (:target-id reader) "open" "unassigned") (:prior fragment))
            (= (reader-observation/expected-fragment (:target-id reader) "claimed" "helper-1") (:replacement fragment))
            (response-matches? (:denied fragment) (:fragment-route reader) (:scope reader) "other" 403)
            (= [] (:denied-reads fragment))
            (= #{:bound :without-swap :adopted :finished} (set (keys (:coordination fragment))))
            (pos-int? (:generation inflight))
            (= (assoc idle :inflight {:generation (:generation inflight) :request-id "reader-refresh"
                                     :requirements #{} :authoritative nil :adopted? false :advisory? true}) bound)
            (= (assoc idle :queued-advisory? true) without-swap)
            (= (assoc-in bound [:inflight :adopted?] true) adopted)
            (= idle finished))
       (catch Exception _ false))
      (throw (ex-info "Selected publication during reader disconnection incomplete or mismatched."
                      {:error/type ::invalid-interrupted-publication})))
    (required-interrupted-publication-report)))
