(ns gesso.assurance.operational-concurrent-recovery
  "Selected interrupted Claim with overlapping read-only recovery and worker writes.
   The supplied cuts remain trusted local observations, not proof or authority."
  (:require [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]))

(defn required-report []
  {:scope :selected-claim-concurrent-recovery
   :source-fingerprint (:source-fingerprint (requirements/describe! (model/model-source)))
   :overlap :observed :original-command :preserved :business-writes :unchanged
   :retained-intents :matched :worker-acknowledgments :matched
   :observer-premise :trusted-installed-fixture
   :qualification :not-performed :authority :none :certificate :not-issued})

(def ^:private status-key :gesso.live.outbox/status)
(def ^:private maintenance-keys
  #{:gesso.live.outbox/lease-id :gesso.live.outbox/lease-owner
    :gesso.live.outbox/lease-until :gesso.live.outbox/dispatch-receipt-id
    :gesso.live.outbox/dispatch-adapter})

(defn- stable [row]
  (apply dissoc row status-key maintenance-keys))

(defn- worker-put [{:keys [ops committed]}]
  (let [[op table row :as put] (peek ops)]
    (when (and (true? committed) (vector? ops) (= 3 (count put))
               (= :put-docs op) (= :gesso_live_outbox table) (map? row)
               (seq (pop ops))
               (every? #(and (vector? %) (string? (first %))
                             (str/starts-with? (first %) "ASSERT ")) (pop ops)))
      row)))

(defn- history-matches? [pending terminal history results]
  (let [by-id (into {} (map (juxt :xt/id identity)) pending)
        final (into {} (map (juxt :xt/id identity)) terminal)
        writes (mapv worker-put history)
        by-intent (group-by :xt/id writes)
        result-by-id (into {} (map (juxt :intent-id identity)) results)]
    (and (= 2 (count pending) (count by-id) (count terminal) (count final)
            (count results) (count result-by-id))
         (= (set (keys by-id)) (set (keys final)) (set (keys by-intent)) (set (keys result-by-id)))
         (every? uuid? (keys by-id))
         (= 2 (count (set (map :receipt-id results))))
         (= #{:request :request-assignment} (set (map :gesso.live.outbox/topic pending)))
         (every? #(= "l1" (:gesso.live.outbox/subject-id %)) pending)
         (vector? history) (every? some? writes)
         (every? integer? (map :tx-id history)) (apply < (map :tx-id history))
         (every?
          (fn [[id row]]
            (let [end (final id) result (result-by-id id) transitions (by-intent id)
                  lease (first transitions) ack (last transitions)]
              (and (= :pending (status-key row))
                   (= [:leased :dispatch-accepted] (mapv status-key transitions))
                   (= :dispatch-accepted (status-key end) (:status result))
                   (every? #(= (stable row) (stable %)) (conj transitions end))
                   (uuid? (:lease-id result)) (uuid? (:receipt-id result))
                   (string? (:worker-id result)) (not (str/blank? (:worker-id result)))
                   (= (:lease-id result) (get lease :gesso.live.outbox/lease-id)
                      (get ack :gesso.live.outbox/lease-id) (get end :gesso.live.outbox/lease-id))
                   (= (:worker-id result) (get lease :gesso.live.outbox/lease-owner)
                      (get ack :gesso.live.outbox/lease-owner) (get end :gesso.live.outbox/lease-owner))
                   (= (:receipt-id result) (get ack :gesso.live.outbox/dispatch-receipt-id)
                      (get end :gesso.live.outbox/dispatch-receipt-id))))) by-id))))

(defn compare! [{:keys [source-fingerprint original attempt settlement overlap
                        before after pending origin-intents terminal history-prefix? history results invocations]}]
  (let [required (required-report)]
    (when-not
     (try
       (and (= (:source-fingerprint required) source-fingerprint)
            (identity/command-id? (:command-id original))
            (identity/execution-id? (:execution-id original))
            (identity/execution-id? (:execution-id attempt))
            (= (dissoc original :execution-id) (dissoc attempt :execution-id))
            (not= (:execution-id original) (:execution-id attempt))
            (= :request/claim (:operation original)) (= {:request-id "r1"} (:arguments original))
            (= (select-keys attempt [:command-id :execution-id]) (select-keys settlement [:command-id :execution-id]))
            (= :already-incorporated (:resolution settlement)) (= :request/claimed (:outcome settlement))
            (= {:status :claimed :helper "helper-1"} (get-in settlement [:authoritative :projection]))
            (= {:worker-held? true :recovery-held? true :response-pending-after-worker? true} overlap)
            (= 1 invocations) (= before after) (true? history-prefix?)
            (= 1 (count (:requests before)) (count (:request_assignments before))
                 (count (:gesso_commands before)))
            (= {:status :claimed :revision 1 :xt/id "r1"}
               (select-keys (first (:requests before)) [:status :revision :xt/id]))
            (= {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"}
               (select-keys (first (:request_assignments before)) [:xt/id :request-id :helper]))
            (= (resolution/command-record
                (assoc (select-keys original [:command-id :operation :arguments])
                       :principal (identity/principal "helper-1"))
                {:outcome :request/claimed :helper "helper-1"} "t1")
               (dissoc (first (:gesso_commands before)) :xt/system-from))
            (= 2 (count origin-intents)) (= (set origin-intents) (set pending))
            (every? #(and (= (identity/raw-value (:command-id original)) (:gesso.live.outbox/command-id %))
                          (= :request/claim (:gesso.live.outbox/operation %))) pending)
            (history-matches? pending terminal history results))
       (catch Exception _ false))
      (throw (ex-info "Concurrent recovery observation incomplete or mismatched."
                      {:error/type ::invalid-observation})))
    required))
