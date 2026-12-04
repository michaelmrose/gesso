(ns gesso.assurance.operational-reservation-browser-inventory
  "Selected browser lifecycle and same-host retained writer observations."
  (:require [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.operational-reservation-writer-inventory :as writers]
            [gesso.choreo.identity :as identity]
            [clojure.set :as set]
            [gesso.live.browser.build :as build]
            [gesso.live.outbox :as outbox]))

(defn required-report []
  {:scope :selected-reservation-browser-lifecycle-v3
   :source-fingerprint (:source-fingerprint (reservation/describe!))
   :host :chromium :compilation :fresh-advanced
   :operations [:slot/reserve :slot/release]
   :retained-versions :matched :reader-write :refused :reader-adoption :observed
   :reader-scope :observed :originating-intents :matched
   :observer-premise :trusted-local-build-and-browser
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn- snapshot [status operation]
  {:status status :targets 1
   :controls (if operation [(get-in (reservation/describe!) [:routes operation :path])] []) :active 0})

(defn- expected-page-assets []
  (zipmap ["/reservation-assets/htmx.js" "/reservation-assets/sse.js" "/reservation-assets/runtime.js"]
          (repeat [{:status 200 :matches? true}])))

(defn- command-matches? [operation command]
  (and (= operation (:operation command)) (= {:slot-id "s1"} (:arguments command))
       (some? (:observed-basis command)) (identity/command-id? (:command-id command))
       (identity/execution-id? (:execution-id command))))

(defn- transition-matches? [operation status next-operation row observed]
  (let [{:keys [command action settlement]} observed]
    (and (command-matches? operation command)
         (= {:operation operation :plan-key operation :arguments {:slot-id "s1"}
             :target-id "reservation-slot-s1" :observed-basis (:observed-basis command)} action)
         (= (:command-id command) (:command-id settlement))
         (= (:execution-id command) (:execution-id settlement))
         (= :confirmed (:resolution settlement)) (= operation (:outcome settlement))
         (= (physical/physical->abstract row) (get-in settlement [:authoritative :projection]))
         (= {:http-status 200 :posts 1 :responses 1 :csrf-matches? true
             :writer (snapshot status next-operation) :reader (snapshot status nil)}
            (dissoc observed :command :action :settlement)))))

(defn- reader-scope-matches? [facts]
  (let [{:keys [fragment-route stream-route]} (:surface (reservation/describe!))]
    (= {:allowed {:path fragment-route :query "scope=s1" :status 200 :cache-control "no-store"
                  :fragment {:tag :section :attrs {:id (reservation/target-id "s1")}
                             :content [{:tag :span :attrs nil :content ["reserved"]}]}}
        :denied [{:path fragment-route :query "scope=other" :status 403 :body "Fragment request not admitted."}
                 {:path stream-route :query "scope=other" :status 403 :body "Forbidden"}]
        :foreign-events [[:authorize fragment-route "other" :actor/reader false]
                         [:authorize stream-route "other" :actor/reader false]]
        :subscriptions [2 2] :before (snapshot "reserved" nil) :after (snapshot "reserved" nil)} facts)))

(defn- originating-intents-match? [cuts samples]
  (try
    (and (vector? samples) (= 2 (count samples))
         (every? true?
                 (map (fn [op before after sample]
                        (let [id (get-in sample [:intents 0 :xt/id])]
                          (and (= op (:path sample)) (= :committed (:commit-status sample))
                               (= (:row before) (:before sample)) (= (:row after) (:after sample))
                               (uuid? id) (= #{id} (set/difference (:intents after) (:intents before)))
                               (= (:intents sample)
                                  (:intents (outbox/prepare!
                                             {:intent-ids [id] :source-id physical/outbox-source-id
                                              :operation op :purpose :gesso.live/refresh}
                                             [{:topic (:publication-topic reservation/surface)
                                               :id "s1" :change/kind :updated}]))))))
                      [:slot/reserve :slot/release] [(nth cuts 0) (nth cuts 2)]
                      [(nth cuts 1) (nth cuts 3)] samples)))
    (catch Exception _ false)))

(defn compare! [built verified {:keys [passed? receipt pages subscriptions cuts transitions denied admissions writer-report reader-scope writer-samples] :as facts}]
  (let [initial (physical/initial-document "s1")
        reserved (assoc initial :status "reserved" :claims 1 :revision 1 :updated-at "v1494-revision-1")
        released (assoc initial :revision 2 :updated-at "v1494-revision-2")
        [before after-reserve after-denial after-release] cuts
        [reserve release] transitions
        required (conj (:operation-ids (reservation/describe!)) writers/bootstrap)
        ids (map :command-id [(:command reserve) (:command denied) (:command release)])
        executions (map :execution-id [(:command reserve) (:command denied) (:command release)])]
    (when-not (and (true? passed?) (build/receipt? built) (= built verified receipt)
                   (= #{:passed? :receipt :pages :subscriptions :cuts :transitions :denied :admissions :writer-report :reader-scope :writer-samples} (set (keys facts)))
                   (= [{:role :writer :status 200 :assets (expected-page-assets) :snapshot (snapshot "available" :slot/reserve)}
                       {:role :reader :status 200 :assets (expected-page-assets) :snapshot (snapshot "available" nil)}] pages)
                   (= 2 subscriptions) (= 4 (count cuts)) (= 2 (count transitions))
                   (= [initial reserved reserved released] (mapv :row cuts))
                   (= [[] [:slot/reserve] [:slot/reserve] [:slot/reserve :slot/release]] (mapv :calls cuts))
                   (every? #(= [] (:refusals %)) cuts)
                   (every? (comp seq :history) cuts)
                   (every? (comp map? :history) cuts)
                   (= after-reserve after-denial)
                   (reader-scope-matches? reader-scope)
                   (originating-intents-match? cuts writer-samples)
                   (every? set? (map :intents cuts))
                   (= [0 1 1 2] (mapv (comp count :intents) cuts))
                   (set/subset? (:intents after-reserve) (:intents after-release))
                   (transition-matches? :slot/reserve "reserved" :slot/release reserved reserve)
                   (transition-matches? :slot/release "available" :slot/reserve released release)
                   (command-matches? :slot/release (:command denied))
                   (= {:operation :slot/release :plan-key :slot/release :arguments {:slot-id "s1"}
                       :target-id "reservation-slot-s1" :observed-basis (get-in denied [:command :observed-basis])} (:action denied))
                   (= {:status 403 :body "Command request not admitted." :cache-control "no-store"
                       :reader (snapshot "reserved" nil)} (dissoc denied :command :action))
                   (= 3 (count (set ids)) (count (set executions)))
                   (= (mapv (fn [principal observation]
                              (let [c (:command observation)]
                                {:principal principal :command c
                                 :path (get-in (reservation/describe!) [:routes (:operation c) :path])}))
                            [:actor/writer :actor/reader :actor/writer] [reserve denied release]) admissions)
                   (= writers/inventory-scope (:scope writer-report))
                   (= (:source-fingerprint (required-report)) (:source-fingerprint writer-report))
                   (= required (:required-writers writer-report) (:observed-writers writer-report))
                   (= #{} (:missing-writers writer-report) (:unmatched-sample-indices writer-report))
                   (= :observed (:retained-snapshot writer-report)) (= 0 (:unmatched-version-times writer-report)
                        (:unmatched-version-rows writer-report) (:missing-version-rows writer-report)))
      (throw (ex-info "Selected Reservation browser lifecycle incomplete or mismatched."
                      {:error/type ::invalid-observation})))
    (assoc (required-report) :artifact (:artifact built))))
