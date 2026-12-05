(ns gesso.assurance.claim-reader-ordering-fixture
  "Physical Claim reads with explicitly modeled response/adoption scheduling.
   Neither retained HTTP bodies nor adapter events establish actual DOM changes."
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.xml :as xml]
            [gesso.live.browser.adapter :as adapter]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.outbox.read-frontier :as frontier]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as progression-http])
  (:import [java.io ByteArrayInputStream]
           [java.net.http HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]))

(def ^:private id "request-list-l1")
(def ^:private refresh {:event :fragment/refresh-requested :fragment-id id})

(defn- parse [^String text]
  (xml/parse (ByteArrayInputStream. (.getBytes text StandardCharsets/UTF_8))))

(defn- replacement [status helper]
  (reader-observation/expected-fragment id status helper))

(defn- start-read! [client request state path request-id expected-requirements]
  (let [[started effects] (adapter/step state refresh)
        [kind {:keys [fragment-id request-generation requirements]}] (first effects)
        correlation {:fragment-id id :request-generation request-generation :request-id request-id}
        [bound bind-effects] (adapter/step started (assoc correlation :event :htmx/before-request))
        minimum (apply progression/compose requirements)
        header (progression-http/encode-request-progression minimum)
        observations (atom [])
        original frontier/q-with-basis!
        response (with-redefs [frontier/q-with-basis!
                               (fn [ctx query]
                                 (let [result (original ctx query)]
                                   (when (= "/fragments/request-list" (:uri ctx))
                                     (swap! observations conj {:minimum (live/progression ctx) :result result}))
                                   result))]
                   (.send client (.build (cond-> (request path "reader")
                                          header (.header progression-http/request-header-name header)))
                          (HttpResponse$BodyHandlers/ofString)))
        [{observed :minimum {:keys [basis rows]} :result}] @observations]
    (is (= [:fragment/refresh] (mapv first effects)))
    (is (= :fragment/refresh kind))
    (is (= id fragment-id))
    (is (= expected-requirements requirements))
    (is (= minimum (progression-http/decode-request-progression header)))
    (is (= [:htmx/allow-request] (mapv first bind-effects)))
    (is (= 200 (.statusCode response)))
    (is (= 1 (count @observations)))
    (is (some? basis))
    (let [wire (.orElse (.firstValue (.headers response) progression-http/response-header-name) nil)
          witness (progression-http/decode-response-witness wire)]
      (is (progression-http/response-witness-matches? witness id minimum))
      (is (= basis (:basis witness)))
      (is (= (set (:advances witness))
             (set (keep #(xtdb/progression-witness % basis)
                        (progression/required-bases minimum))))))
    (when minimum
      (is (progression/covers? observed minimum))
      (is (progression/satisfied-by? basis minimum
                                    (keep #(xtdb/progression-witness % basis)
                                          (progression/required-bases minimum)))))
    {:bound bound :correlation correlation :basis basis :rows rows
     :body (parse (.body response))}))

(defn prepare!
  "Read the open board before Claim, retaining the response without adoption."
  [client request reader]
  (let [html (.body reader)
        root (-> (re-find #"<div\b[^>]*data-gesso-live-fragment=\"request-list-l1\"[^>]*>" html)
                 (str/replace #">$" "/>") parse :attrs)
        path (:hx-get root)
        initial (progression-http/decode-initial-document id (:data-gesso-live-initial-progression root))
        initial-response (.send client (.build (.header (request path "reader")
                                                        progression-http/request-header-name
                                                        (progression-http/encode-request-progression initial)))
                                (HttpResponse$BodyHandlers/ofString))
        initial-witness (progression-http/decode-response-witness
                         (.orElse (.firstValue (.headers initial-response) progression-http/response-header-name) nil))
        old (start-read! client request (adapter/initial-state) path "older-read" #{})]
    (is (= 200 (.statusCode initial-response)))
    (is (progression-http/response-witness-matches? initial-witness id initial))
    (is (progression/satisfied-by? (:basis initial-witness) initial (:advances initial-witness)))
    (is (= "/fragments/request-list?scope=l1" path))
    (is (= "#request-list-l1" (:hx-target root)))
    (is (str/starts-with? (:hx-swap root) "outerHTML"))
    (is (= "explicit-refresh" (:data-gesso-live-acquisition-policy root)))
    (is (str/includes? html "data-gesso-live-refresh=\"request-list-l1\""))
    (is (= (replacement "open" "unassigned") (:body old)))
    (assoc old :path path)))

(defn check!
  "Replay the observed canonical notice and model late lifecycle delivery.
   Basis comparisons are test-oracle observations, not fabricated browser metadata."
  [client request old requirement]
  (let [notice {:event :live/advisory-observed :fragment-id id :requirement requirement}
        [queued first-effects] (adapter/step (:bound old) notice)
        [duplicate duplicate-effects] (adapter/step queued notice)
        [busy busy-effects] (adapter/step duplicate refresh)
        [idle terminal-effects] (adapter/step busy (assoc (:correlation old) :event :htmx/after-request))
        current (start-read! client request idle (:path old) "covering-read" #{requirement})
        [same repeated-effects] (adapter/step (:bound current) notice)
        [unchanged stale-effects] (adapter/step same (assoc (:correlation old) :event :htmx/before-swap))
        [admitted swap-effects] (adapter/step unchanged (assoc (:correlation current) :event :htmx/before-swap))
        [adopted restore-effects] (adapter/step admitted (assoc (:correlation current) :event :htmx/after-swap))
        [still-adopted stale-terminal] (adapter/step adopted (assoc (:correlation old) :event :htmx/after-request))
        [finished finish-effects] (adapter/step still-adopted (assoc (:correlation current) :event :htmx/after-request))
        slot (second (first restore-effects))
        ;; A second explicit activation remains possible after the first swap.
        ;; Retain the first restore slot to exercise its retirement ordering.
        next-read (start-read! client request finished (:path old) "successive-read" #{})
        [next-admitted next-swap] (adapter/step (:bound next-read) (assoc (:correlation next-read) :event :htmx/before-swap))
        [no-old-restore late-restore] (adapter/step next-admitted
                                                  {:event :continuity/completed :slot-id (:slot-id slot)
                                                   :slot-generation (:slot-generation slot)})
        [next-adopted next-restore] (adapter/step no-old-restore (assoc (:correlation next-read) :event :htmx/after-swap))
        [settled settled-effects] (adapter/step next-adopted (assoc (:correlation next-read) :event :htmx/after-request))]
    (is (empty? (concat first-effects duplicate-effects terminal-effects repeated-effects finish-effects settled-effects)))
    (is (= queued duplicate busy))
    (is (= :fragment-busy (get-in busy-effects [0 1 :reason])))
    (is (= #{requirement} (get-in idle [:fragments id :queued-requirements])))
    (is (nil? (get-in idle [:fragments id :inflight])))
    (is (not (progression/satisfied-by? (:basis old) requirement)))
    (is (neg? (xtdb/compare-bases (:basis old) (:basis current))))
    (is (= same (:bound current) unchanged))
    (is (= [:htmx/cancel-swap] (mapv first stale-effects)))
    (is (= :stale-request-generation (get-in stale-effects [0 1 :reason])))
    (is (= [:continuity/capture :htmx/allow-swap] (mapv first swap-effects)))
    (is (= [:continuity/restore] (mapv first restore-effects)))
    (is (= adopted still-adopted))
    (is (= :stale-after-request (get-in stale-terminal [0 1 :reason])))
    (is (= (replacement "claimed" "helper-1") (:body current) (:body next-read)))
    (is (= [{:status :claimed :helper "helper-1"}] (:rows current) (:rows next-read)))
    (is (not (pos? (xtdb/compare-bases (:basis current) (:basis next-read)))))
    (is (empty? (get-in finished [:fragments id :queued-requirements])))
    (is (= [:continuity/release :continuity/capture :htmx/allow-swap] (mapv first next-swap)))
    (is (= (:slot-id slot) (get-in next-swap [0 1 :slot-id])))
    (is (= next-admitted no-old-restore))
    (is (= :stale-continuity-completion (get-in late-restore [0 1 :reason])))
    (is (= [:continuity/restore] (mapv first next-restore)))
    (is (nil? (get-in settled [:fragments id :inflight])))
    (is (empty? (get-in settled [:fragments id :queued-requirements])))
    (is (false? (get-in settled [:fragments id :queued-advisory?])))))
