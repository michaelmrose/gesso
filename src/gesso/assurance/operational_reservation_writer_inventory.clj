(ns gesso.assurance.operational-reservation-writer-inventory
  "Selected Reservation writer/retained row agreement; not log replay or authority."
  (:require [clojure.set :as set]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-transition :as transition]
            [gesso.assurance.operational-installation-inventory :as installation]
            [gesso.assurance.proof.application-dependency :as dependency]
            [gesso.assurance.proof.typed-presence-semantics :as typed]
            [gesso.live.outbox :as outbox]
            [xtdb.api :as xt])
  (:import [java.time Instant ZonedDateTime]))

(def bootstrap :initializer/bootstrap)

(defn- instant [x]
  (cond (instance? Instant x) x
        (instance? ZonedDateTime x) (.toInstant ^ZonedDateTime x)))

(defn- slot-at [q id valid-time system-time]
  (q ["SELECT *, _system_from FROM gesso_v1494_reservation_slots FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?"
      valid-time system-time id]))

(defn- rule-holds? [types state {:keys [readers expression]}]
  (let [reader-types (select-keys types readers)
        bindings (select-keys state readers)]
    (true? (:value (typed/require-original-result!
                    expression reader-types bindings
                    (typed/evaluate-expression! expression reader-types bindings))))))

(defn- matched? [q original graph closure slot {:keys [path tx-id system-time before after intents commit-status]}]
  (try
    (let [{:keys [catalog operation-ids surface]} original
          types (get-in catalog [:operations 0 :construction :state-types])
          t (instant system-time)]
      (when (and (integer? tx-id) (<= 0 tx-id) t (= :committed commit-status)
                 (or (= bootstrap path) (contains? operation-ids path)))
        (let [ledger (q ["SELECT _id, committed, system_time FROM xt.txs WHERE _id = ?" tx-id])
              pre (slot-at q slot t (.minusNanos ^Instant t 1000))
              post (slot-at q slot t t)
              state (physical/physical->abstract after)]
          (and (= 1 (count ledger) (count post))
               (= tx-id (:xt/id (first ledger)))
               (true? (:committed (first ledger)))
               (= t (instant (:system-time (first ledger))) (instant (:xt/system-from (first post))))
               (= after (dissoc (first post) :xt/system-from))
               (= slot (:xt/id after))
               (every? #(rule-holds? types state %) (vals (:invariants catalog)))
               (if (= bootstrap path)
                 (and (nil? before) (empty? pre) (= [] intents)
                      (= (physical/initial-document slot) after)
                      (rule-holds? types state (:initial-condition catalog)))
                 (and (= 1 (count pre)) (= before (dissoc (first pre) :xt/system-from))
                      (= :matched-abstract-transition
                         (:status (transition/require-transition! graph closure path
                                    (physical/physical->abstract before) {} state)))
                      (= after (-> before (assoc :status (:status after) :claims (:claims after)
                                               :updated-at (str "v1494-revision-" (inc (:revision before))))
                                         (update :revision inc)))
                      (= 1 (count intents))
                      (let [intent (first intents) id (:xt/id intent)
                            expected (when (uuid? id)
                                       (:intents (outbox/prepare!
                                                  {:intent-ids [id] :source-id physical/outbox-source-id
                                                   :operation path :purpose :gesso.live/refresh}
                                                  [{:topic (:publication-topic surface) :id slot :change/kind :updated}])))
                            rows (when expected
                                   (q ["SELECT *, _system_from FROM gesso_live_outbox FOR VALID_TIME AS OF ? FOR SYSTEM_TIME AS OF ? WHERE _id = ?" t t id]))]
                        (and (= expected intents) (= 1 (count rows))
                             (= t (instant (:xt/system-from (first rows))))
                             (= intent (dissoc (first rows) :xt/system-from))))))))))
    (catch clojure.lang.ExceptionInfo _ false)))

(defn observe!
  "Join trusted serial same-host writer samples to one pinned provider snapshot.
   Inspect all retained domain row version times, not just the latest row.
   No inference about transaction-internal prestate, SQL/log completeness,
   authenticated execution, or exclusion of other writers is made."
  [system assembly delegate slot samples]
  (when-not (and (string? slot) (vector? samples) (every? map? samples))
    (throw (ex-info "Invalid Reservation writer samples." {:error/type ::invalid-samples})))
  (let [{:keys [catalog source-fingerprint operation-ids] :as original} (reservation/describe!)
        required (conj operation-ids bootstrap)
        installed (installation/observe-reservation! system assembly delegate)
        node (:xtdb/connectable system)
        token (when (= :selected-installation-matched (:status installed))
                (let [rows (xt/q node "SHOW SNAPSHOT_TOKEN")]
                  (when (= 1 (count rows)) (:snapshot-token (first rows)))))
        clock (Instant/now)
        q #(xt/q node % {:snapshot-token token :current-time clock})
        graph (dependency/build-application-dependency-graph! catalog)
        closure (dependency/check-application-dependencies! catalog graph)
        counts (frequencies (map :tx-id samples))
        matches (if (and (string? token) (seq token))
                  (mapv #(and (= 1 (get counts (:tx-id %)))
                              (matched? q original graph closure slot %)) samples)
                  (mapv (constantly false) samples))
        history (when (and (string? token) (seq token))
                  (q "SELECT _system_from FROM gesso_v1494_reservation_slots FOR VALID_TIME ALL FOR SYSTEM_TIME ALL"))
        stable? (and (some? history) (= installed (installation/observe-reservation! system assembly delegate)))
        accepted (if stable? (into [] (keep-indexed #(when %2 (nth samples %1))) matches) [])
        observed (set (map :path accepted))
        times (set (map (comp instant :system-time) accepted))]
    {:scope :selected-reservation-retained-writer-inventory
     :source-fingerprint source-fingerprint :required-writers required :observed-writers observed
     :missing-writers (set/difference required observed)
     :unmatched-sample-indices (if stable? (into #{} (keep-indexed #(when-not %2 %1)) matches)
                                  (set (range (count samples))))
     :retained-snapshot (if stable? :observed :unavailable)
     :unmatched-version-times (if stable? (count (set/difference (set (map (comp instant :xt/system-from) history)) times)) nil)
     :observer-premise :trusted-same-host-sample :complete-writer-coverage :not-established
     :generation-correspondence :not-established :physical-refinement :not-established
     :authority :none :certificate :not-issued}))
