(ns gesso.assurance.reference-configured-recovery-inventory-test
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.assumption :as assumption]
            [gesso.assurance.reference-configured-recovery-inventory :as configured]
            [gesso.assurance.reference-command-authority :as authority]
            [gesso.assurance.reference-command-attribution-argument :as attribution]
            [gesso.assurance.reference-mapped-observed-recovery :as recovery]
            [gesso.choreo.identity :as identity]
            [gesso.live.outbox.command-authority-owner :as owner]
            [gesso.assurance.reference-recovery-inventory :as historical]
            [gesso.assurance.reference-storage-identity :as storage]))

(defn- descriptions [family n]
  (mapv (fn [i]
          (let [id (keyword (name family) (str "premise-" i))]
            (assumption/describe-assumption
             {:id id :subject {:kind :runtime :id :fixture/subject :interface {:family family}}
              :scope {:kind :runtime :id :fixture/scope} :proposition [id]
              :parameters {} :semantic-context {} :origin :environment
              :implementation-boundary :fixture/boundary
              :dependencies (if (zero? i) #{} #{(keyword (name family) (str "premise-" (dec i)))})})))
        (range n)))

(defn- family [name n adopted?]
  (let [ds (descriptions name n) fps (set (map :premise-fingerprint ds))]
    (merge {:obligations ds :premises (into {} (map (juxt #(get-in % [:assumption :id]) identity)) ds)
            :open-premise-fingerprints fps :proof-discharge :not-performed}
           (if adopted?
             {:trusted-assumptions fps :deployment-adoption :configured-local-host :premise-acceptance :explicit-declaration-only}
             {:premise-acceptance :not-performed}))))

(defn- fixture [& [command-builder worker-builder]]
  ;; Structural fixture only. The installed-host regression exercises the
  ;; actual issued, source-relative declarations and observations.
  (let [cut {:payload-binding-profile storage/cut-profile :record-offsets [0 1 2]
             :transaction-ids [1 2] :processed-message-id 2 :payload-fingerprint (apply str (repeat 64 "a"))}
        scope {:comparison-id :fixture/comparison :identity-policy :fixture/policy
               :origin-boundary :fixture/origin :acquisition-boundary :fixture/acquisition
               :identity-boundary :fixture/identity :publication-source-id "source"
               :origin-observation-ref "origin" :retained-acquisition-ref "acquired"
               :relation :authorized-historical-lineage :historical-cut cut}
        stored (assoc (storage/describe-deployment-acceptance scope
                              {:deployment-id :fixture/deployment :identity-policy :fixture/policy
                               :acceptance :trust-open-premises
                               :premises (mapv :assumption (:obligations (storage/describe-obligations scope)))})
                      :status :conditional :judgment-scope scope :proof-discharge :not-performed)
        command (if command-builder (command-builder cut) (family :command 1 false))
        worker-entry (when worker-builder (worker-builder cut))
        worker (if worker-entry (#'recovery/worker-authentication-premises worker-entry) (family :worker 1 false))
        stored (assoc stored :command-authentication-premises command
                            :worker-authentication-premises worker
                            :original-recovery (:original-recovery worker-entry))
        register {:fixture/operation #{:fixture/original}}
        abstract {:fingerprint "abstract" :declared-operation-ids (set (keys register))
                  :classification {:open {:assumptions #{} :assumption-classes {} :certificate-premises #{}}
                                   :certificate {:open-premises #{}}
                                   :original-obligations {:status :all-original-obligations-remain-open :by-operation register}}}
        original (historical/describe-inventory abstract stored command
                                                worker (family :physical 1 false))
        writer (family :writer-isolation 5 true) provider (family :provider-trust 8 true)
        general #{:writer-condition :provider-condition :other-condition}
        history-conditions #{:history-condition}
        binding {:status :conditional-original-clm-r2-binding :abstract-report-fingerprint "abstract"
                 :original-open-obligation-ids-by-operation register :remaining-conditions general}]
    [{:status :conditional-configured-implementation-argument :original-clm-r2-binding binding
      :remaining-conditions general :writer-isolation writer :provider-trust provider
      :trusted-assumptions-by-contract {:writer-isolation (:trusted-assumptions writer) :provider-trust (:trusted-assumptions provider)}
      :condition-links-by-contract {:writer-isolation #{:writer-condition} :provider-trust {:provider-condition #{:provider-trust/premise-0}}}
      :condition-link-semantics :related-not-entailing :proof-discharge :not-performed}
     {:status :conditional-physical-source-envelope-recovery :general-argument {:general-conditions general}
      :remaining-conditions (conj general :physical-condition) :proof-discharge :not-performed}
     {:status :conditional-configured-selected-writer-history :historical-cut cut
      :remaining-conditions history-conditions :proof-discharge :not-performed}
     {:status :conditional :historical-judgment stored :original-clm-r2-binding binding :historical-cut cut
      :obligation-inventory original :general-remaining-conditions general
      :selected-remaining-conditions history-conditions :proof-discharge :not-performed}
     (assoc stored :deployment-adoption :configured-local-host)]))

(deftest preserves-distinct-open-families-and-conditions
  (let [[c p h r _ :as args] (fixture)
        result (apply configured/compose! args)
        all (:all-described-open-premise-fingerprints result)
        adopted (:deployment-declared-premise-fingerprints result)
        unaccepted (:unaccepted-premise-fingerprints result)
        index (:premises-by-fingerprint result)
        order (zipmap (:dependency-order result) (range))]
    (is (= :conditional-configured-obligation-inventory (:status result)))
    (is (= 19 (count all) (count order)))
    (is (= 16 (count adopted)))
    (is (= 3 (count unaccepted)))
    (is (empty? (set/intersection adopted unaccepted)))
    (is (= (:obligation-inventory r) (:original-historical-inventory result)))
    (is (= (set/union (:remaining-conditions p) (:remaining-conditions h)) (:remaining-conditions result)))
    (is (= (:remaining-conditions c) (:remaining-general-conditions result)))
    (is (= :not-derived (get-in result [:storage-relevance :general-condition-links])))
    (is (every? (fn [[fp row]] (every? #(< (order %) (order fp)) (:dependency-fingerprints row))) index))
    (is (every? #(= :open (:discharge-state %)) (vals index)))
    (is (= :not-performed (:proof-discharge result)))))

(deftest mismatched-premises-and-conditions-reject
  (let [[c p h r a :as args] (fixture)]
    (doseq [bad [(assoc args 0 (assoc-in c [:writer-isolation :obligations 0 :discharge-state] :discharged))
                 (assoc args 0 (assoc-in c [:provider-trust :premises :provider-trust/premise-0 :premise-fingerprint] "forged"))
                 (assoc args 0 (assoc-in c [:condition-links-by-contract :provider-trust :provider-condition] #{:foreign/premise}))
                 (assoc args 0 (assoc-in c [:condition-links-by-contract :writer-isolation] #{:unrelated}))
                 (assoc args 1 (update p :remaining-conditions disj :writer-condition))
                 (assoc args 2 (assoc h :remaining-conditions #{}))
                 (assoc args 3 (assoc r :historical-cut {}))
                 (assoc args 4 (assoc a :trusted-assumptions #{}))
                 (assoc args 3 (assoc-in r [:obligation-inventory :premises-by-fingerprint
                                          (first (get-in r [:obligation-inventory :premise-families :command]))
                                          :dependency-fingerprints] #{"missing"}))]]
      (is (thrown? clojure.lang.ExceptionInfo (apply configured/compose! bad))))
    (with-redefs [assumption/describe-assumption (constantly {})]
      (is (thrown? clojure.lang.ExceptionInfo (apply configured/compose! args))))))

(defn- worker-entry [cut acknowledged?]
  (let [intent (random-uuid) lifecycle (random-uuid)
        selected (cond-> [{:tx-id 2 :intent-id intent :maintenance :lease-acquisition}]
                   acknowledged? (conj {:tx-id 3 :intent-id intent :maintenance :dispatch-acknowledgment}))
        observed (mapv #(assoc % :committed? true :system-time (java.time.Instant/parse "2026-11-26T20:00:00Z")
                               :worker-origin {:source-id "source" :worker-id "worker" :lifecycle-ref lifecycle
                                               :cycle-number 1 :maintenance (:maintenance %)
                                               :origin :scheduled-local-cycle :authentication :not-established
                                               :call-chain :matched-scheduled-maintenance}) selected)
        receipt {:intent-id intent :lease-id (random-uuid) :worker-id "worker" :receipt-id (random-uuid)
                 :adapter :gesso.live/synchronous-source :result :accepted :evidence :matched-local-delivery-handoff}
        acceptance (merge (select-keys receipt [:intent-id :lease-id :worker-id :receipt-id])
                          {:source-id "source" :source-instance-id (random-uuid) :count 1
                           :statuses [:queued] :evidence :matched-synchronous-source-return})
        observed (cond-> observed acknowledged? (assoc-in [1 :local-dispatch-receipt] receipt)
                                  acknowledged? (assoc-in [1 :local-source-acceptance] acceptance))]
    {:scope {:publication-source-id "source" :historical-cut cut}
     :command-observation-ref "original"
     :judgment-subject {:catalog-id :fixture/claim}
     :original-recovery {:selected-tx-ids [1 4 5] :selected-commitments [:committed :aborted :committed]
                         :intervening-maintenance selected
                         :worker-observation-provenance :matched-local-issued-host-capture
                         :worker-correspondence {:selected-maintenance observed
                                                 :worker-lineage-correspondence :matched-issued-managed-lineage
                                                 :maintenance-correspondence :matched-issued-worker-retained-transactions
                                                 :retained-payload-fingerprint (:payload-fingerprint cut)
                                                 :dispatch-receipt-correspondence (if acknowledged? :matched-local-handoff-retained-acknowledgments :not-applicable)
                                                 :source-acceptance-correspondence (if acknowledged? :matched-local-source-return-retained-acknowledgments :not-applicable)}}}))

(defn- check-worker-extensions! [command-builder]
  (doseq [acknowledged? [false true]]
    (let [[_ _ _ refined _ :as args] (fixture command-builder #(worker-entry % acknowledged?))
          base (apply configured/compose! args)
          historical (:historical-judgment refined)
          worker (:worker-authentication-premises historical)
          correspondence (get-in historical [:original-recovery :worker-correspondence])
          selected (:selected-maintenance correspondence)
          member (select-keys (:worker-origin (first selected)) [:lifecycle-ref :source-id :worker-id])
          binding {:owner-ref "owner" :root member :current-generation member :lineage [member]}
          returns (vec (keep :local-source-acceptance selected))
          description (recovery/describe-worker-authority-subject worker correspondence (:scope worker))
          qualified (cond-> (assoc description :configured-authority :matched-current-local-worker-installation
                                               :installation-binding binding)
                      acknowledged? (assoc :source-installation-binding
                                           {:owner-ref "owner" :source-id "source" :source-instance-id (:source-instance-id (first returns))
                                            :dispatch-target :gesso.live/synchronous-source :correspondence :matched-installed-synchronous-source
                                            :maintenance-attribution (mapv #(dissoc % :committed?) selected)
                                            :acknowledgments returns :durable-delivery :not-established :browser-receipt :not-established}))
          declaration {:deployment-id :fixture/owner :acceptance :trust-open-premises
                       :premise-ids #{:reference-worker-authority/worker-identity :reference-worker-authority/source-acceptance}}
          adopted (assoc qualified :status :conditional-configured-worker-authority
                                   :deployment-adoption :configured-local-host :premise-acceptance :explicit-declaration-only
                                   :trusted-assumptions (:open-premise-fingerprints description) :deployment-acceptance declaration)
          command (get historical :command-authentication-premises)
          base (if command-builder
                 (let [binding (get-in command [:selected-command-origins 0 :http-route :authority-binding])
                       policy (:policy binding)
                       d (authority/describe! command policy)
                       q (#'owner/match-contract! binding (assoc d :subject-provenance :matched-original-issued-cut))
                       s (assoc (authority/select! command policy (mapv :assumption (:obligations d)))
                                :subject-provenance :matched-original-issued-cut)
                       a (#'owner/adopt-selected! q {:acceptance :trust-open-premises
                                                    :premise-ids #{:reference-command-authority/request-gate :reference-command-authority/principal-session}} s)]
                   (configured/extend-command-authority! base refined a))
                 base)
          joined (configured/extend-worker-authority! base refined adopted)
          fps (:trusted-assumptions adopted)
          original (:original-historical-inventory base)]
      (let [argument (:conditional-worker-attribution joined)
            conclusions (:conditional-conclusion argument)
            original-by-id (into {} (map (juxt #(get-in % [:assumption :id]) :premise-fingerprint)) (:obligations worker))
            adopted-by-id (into {} (map (juxt #(get-in % [:assumption :id]) :premise-fingerprint)) (:obligations adopted))
            identity-fp (original-by-id :reference-worker/worker-identity)
            maintenance-fp (original-by-id :reference-worker/maintenance-attribution)
            dispatch-fp (original-by-id :reference-worker/dispatch-acceptance)
            worker-trust (adopted-by-id :reference-worker-authority/worker-identity)]
        (is (= :conditional-selected-worker-attribution-v1 (:profile argument)))
        (is (= :conditional-selected-worker-attribution-support (:status argument)))
        (is (= (:scope worker) (:scope argument)))
        (is (= (:open-premise-fingerprints worker) (:original-open-premise-fingerprints argument)))
        (is (= fps (:trusted-assumptions argument)))
        (is (= (get-in worker [:scope :observed-maintenance]) (:selected-maintenance argument)))
        (is (= #{worker-trust} (get-in conclusions [:worker-identity :conditional-on])
               (get-in conclusions [:maintenance-attribution :conditional-on])))
        (is (= #{identity-fp maintenance-fp} (get-in conclusions [:maintenance-attribution :original-premise-fingerprints])))
        (is (= #{maintenance-fp} (get-in conclusions [:maintenance-attribution :remaining-implementation-premise-fingerprints])))
        (is (= :conditional-not-entailment-checker (:support-semantics argument)))
        (is (= :not-performed (:proof-discharge argument)))
        (is (= :not-established (:worker-authentication argument) (:durable-delivery argument)
               (:browser-receipt argument) (:universal-refinement argument)))
        (if acknowledged?
          (do (is (= fps (get-in conclusions [:source-acceptance :conditional-on])))
              (is (= #{maintenance-fp dispatch-fp} (get-in conclusions [:source-acceptance :remaining-implementation-premise-fingerprints])))
              (is (= (:open-premise-fingerprints worker) (get-in conclusions [:source-acceptance :original-premise-fingerprints])))
              (is (= [[:queued]] (mapv :statuses (:selected-source-returns argument))))
              (is (= :not-established (:dispatch-authentication argument)))
              (is (thrown? clojure.lang.ExceptionInfo
                           (configured/extend-worker-authority!
                            base (assoc-in refined [:historical-judgment :original-recovery :worker-correspondence
                                                   :selected-maintenance 1 :local-source-acceptance :statuses] [:emitted]) adopted))))
          (do (is (not (contains? conclusions :source-acceptance)))
              (is (empty? (:selected-source-returns argument)))
              (is (= :not-applicable (:dispatch-authentication argument)))))
        (is (thrown? clojure.lang.ExceptionInfo
                     (configured/extend-worker-authority!
                      base (assoc-in refined [:historical-judgment :worker-authentication-premises :obligations 1 :premise-fingerprint] "forged") adopted)))
        (is (thrown? clojure.lang.ExceptionInfo
                     (configured/extend-worker-authority!
                      (assoc-in base [:premises-by-fingerprint maintenance-fp :dependency-fingerprints] #{}) refined adopted))))
      (is (= configured/worker-authority-profile (:profile joined)))
      (is (= (+ (if command-builder 18 16) (if acknowledged? 2 1))
             (count (:deployment-declared-premise-fingerprints joined))))
      (is (= fps (get-in joined [:adopted-by-contract :worker-authority]) (get-in joined [:premise-families :worker-authority])))
      (is (= (:scope adopted) (get-in joined [:adoption-scopes :worker-authority])))
      (is (= (if acknowledged? :acknowledged :maintenance-only) (get-in joined [:worker-authority-relevance :history-kind])))
      (is (= (:open-premise-fingerprints worker) (get-in joined [:worker-authority-relevance :original-worker-premises])))
      (is (every? (:unaccepted-premise-fingerprints joined) (:open-premise-fingerprints worker)))
      (is (= (:unaccepted-premise-fingerprints base) (:unaccepted-premise-fingerprints joined)))
      (is (= :not-derived (get-in joined [:worker-authority-relevance :general-condition-links])))
      (is (= original (:original-historical-inventory joined)))
      (is (= (:remaining-conditions base) (:remaining-conditions joined)))
      (is (= (:remaining-general-conditions base) (:remaining-general-conditions joined)))
      (is (= (:conditional-command-attribution base) (:conditional-command-attribution joined)))
      (is (= (:premises-by-fingerprint base) (select-keys (:premises-by-fingerprint joined) (keys (:premises-by-fingerprint base)))))
      (is (= (:all-described-open-premise-fingerprints joined) (set (:dependency-order joined))))
      (is (every? #(= :open (:discharge-state %)) (vals (:premises-by-fingerprint joined))))
      (is (= :not-performed (:proof-discharge joined)))
      (doseq [bad (cond-> [qualified (assoc adopted :trusted-assumptions #{})
                           (assoc adopted :proof-discharge :performed)
                           (assoc-in adopted [:scope :worker-subject :recovery-cut-ref] "other")
                           (assoc-in adopted [:deployment-acceptance :premise-ids] #{})
                           (assoc-in adopted [:installation-binding :lineage 0 :worker-id] "foreign")
                           (assoc-in adopted [:obligations 0 :discharge-state] :discharged)]
                    acknowledged? (conj (assoc-in adopted [:source-installation-binding :owner-ref] "foreign")
                                        (assoc-in adopted [:source-installation-binding :acknowledgments] [])
                                        (assoc-in adopted [:source-installation-binding :maintenance-attribution] [])))]
        (is (thrown? clojure.lang.ExceptionInfo (configured/extend-worker-authority! base refined bad))))
      (is (thrown? clojure.lang.ExceptionInfo (configured/extend-worker-authority! joined refined adopted)))
      (is (thrown? clojure.lang.ExceptionInfo (configured/extend-worker-authority! base (assoc refined :historical-cut {}) adopted)))
      (with-redefs [recovery/describe-worker-authority-subject (constantly description)]
        (is (thrown? clojure.lang.ExceptionInfo (configured/extend-worker-authority! base refined adopted)))))))

(deftest worker-authority-extends-legacy-sixteen-premises
  (check-worker-extensions! nil))

(deftest command-authority-extension-retains-original-obligations
  (let [policy {:deployment-id :fixture/host :request-gate-policy :fixture/gate
                :principal-session-policy :fixture/session}
        binding {:installation-ref (str (random-uuid)) :policy policy}
        route {:route-id :fixture/claim :path "/claim" :uri "/claim" :method :post
               :operation :fixture/claim :required-transport :htmx :path-arguments {}
               :request-gate :locally-accepted :evidence :matched-canonical-htmx-handoff
               :authority-binding binding}
        command-builder (fn [cut]
                          (#'recovery/command-authentication-premises
                           {:scope {:publication-source-id "source" :historical-cut cut}
                            :judgment-subject {:catalog-id :fixture/claim}
                            :command-observation-ref "original"
                            :original-recovery
                            {:selected-tx-ids [1 2 3] :selected-commitments [:committed :aborted :committed]
                             :command-origin-correspondence :matched-issued-command-bindings
                             :abort-recovery-execution :same-observed-execution
                             :selected-command-origins
                             (mapv (fn [tx id] {:principal (identity/principal "helper")
                                               :command-id (identity/command-id id)
                                               :execution-id (identity/execution-id id)
                                               :operation :fixture/claim :selected-tx-id tx
                                               :origin :registered-server-invocation
                                               :authentication :conditional-on-trusted-principal-resolver
                                               :http-route route}) [1 2 3] ["a" "b" "b"])}}))
        [_ _ _ refined _ :as args] (fixture command-builder)
        base (apply configured/compose! args)
        command (get-in refined [:historical-judgment :command-authentication-premises])
        description (authority/describe! command policy)
        qualified (#'owner/match-contract! binding (assoc description :subject-provenance :matched-original-issued-cut))
        selected (assoc (authority/select! command policy (mapv :assumption (:obligations description)))
                        :subject-provenance :matched-original-issued-cut)
        declaration {:acceptance :trust-open-premises
                     :premise-ids #{:reference-command-authority/request-gate :reference-command-authority/principal-session}}
        adopted (#'owner/adopt-selected! qualified declaration selected)
        joined (configured/extend-command-authority! base refined adopted)
        fps (:trusted-assumptions adopted)]
    (check-worker-extensions! command-builder)
    (let [argument (:conditional-command-attribution joined)
          by-id (into {} (map (fn [p] [(get-in p [:assumption :id]) (:premise-fingerprint p)]))
                      (:obligations adopted))
          gate (by-id :reference-command-authority/request-gate)
          session (by-id :reference-command-authority/principal-session)]
      (let [resource io/resource
            paths ["gesso/live/outbox/http_operation.clj"
                   "gesso/live/outbox/model_publication.clj"
                   "gesso/live/optimistic/resolved_operation.clj"
                   "gesso/assurance/reference_mapped_submission.clj"]]
        (is (every? (:reviewed-sources argument) paths))
        (doseq [path paths]
          (with-redefs [io/resource (fn [name & more]
                                     (apply resource (if (= path name) "gesso/live/outbox/http_route.clj" name) more))]
            (let [reason (try (attribution/derive! command adopted) nil
                              (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))]
              (is (= :unreviewed-command-attribution-source reason))))))
      (is (= attribution/profile (:profile argument)))
      (is (= :conditional-selected-command-attribution-support (:status argument)))
      (is (= (:scope command) (:scope argument)))
      (is (= binding (:installation-binding argument)))
      (is (= fps (:trusted-assumptions argument)))
      (is (= (:open-premise-fingerprints command) (:original-open-premise-fingerprints argument)))
      (is (= [1 2 3] (mapv #(get-in % [:origin :selected-tx-id]) (:selected-associations argument))))
      (is (= [:committed :aborted :committed] (mapv :commitment (:selected-associations argument))))
      (is (= [:matched-returned-transaction-key :observed-order-and-retained-payload-not-receipt
              :matched-returned-transaction-key] (mapv :association (:selected-associations argument))))
      (is (= :same-observed-execution (:abort-recovery-execution argument)))
      (is (= #{gate} (get-in argument [:conditional-conclusion :request-gate :conditional-on])))
      (is (= #{session} (get-in argument [:conditional-conclusion :principal-resolution :conditional-on])))
      (is (= fps (get-in argument [:conditional-conclusion :command-attribution :conditional-on])))
      (is (= (:remaining-implementation-conditions argument)
             (get-in argument [:conditional-conclusion :command-attribution :remaining-conditions])))
      (is (contains? (:remaining-implementation-conditions argument) :faithful-aborted-call-ordering-association))
      (is (= :not-established (:command-authentication argument) (:aborted-receipt-identity argument)
             (:universal-refinement argument)))
      (is (= :not-performed (:proof-discharge argument)))
      (is (= :conditional-not-entailment-checker (:support-semantics argument)))
      (doseq [bad [(assoc-in command [:scope :selected-tx-ids] [1 3 2])
                   (assoc-in command [:scope :selected-commitments] [:committed :committed :committed])
                   (assoc-in command [:selected-command-origins 1 :principal] (identity/principal "other"))
                   (assoc-in command [:scope :selected-command-origins 1 :execution-id :gesso.choreo.identity/value] [:uuid "other"])
                   (assoc command :abort-recovery-execution :distinct-observed-executions)
                   (assoc-in command [:obligations 0 :premise-fingerprint] "forged")]]
        (is (thrown? clojure.lang.ExceptionInfo (attribution/derive! bad adopted))))
      (is (thrown? clojure.lang.ExceptionInfo (attribution/derive! command qualified)))
      (with-redefs [attribution/derive! (constantly argument)]
        (is (thrown? clojure.lang.ExceptionInfo (configured/extend-command-authority! base refined adopted)))))
    (is (= configured/command-authority-profile (:profile joined)))
    (is (= 18 (count (:deployment-declared-premise-fingerprints joined))))
    (is (= 22 (count (:all-described-open-premise-fingerprints joined)) (count (:dependency-order joined))))
    (is (= (:unaccepted-premise-fingerprints base) (:unaccepted-premise-fingerprints joined)))
    (is (= fps (get-in joined [:adopted-by-contract :command-authority])
           (get-in joined [:premise-families :command-authority])))
    (is (= (:scope adopted) (get-in joined [:adoption-scopes :command-authority])))
    (is (= (:open-premise-fingerprints command) (get-in joined [:command-authority-relevance :original-command-premises])))
    (is (= :not-derived (get-in joined [:command-authority-relevance :general-condition-links])))
    (is (= (select-keys base [:original-historical-inventory :remaining-general-conditions :remaining-conditions
                             :general-condition-links :original-open-obligations :proof-discharge :cross-family-implications])
           (select-keys joined [:original-historical-inventory :remaining-general-conditions :remaining-conditions
                               :general-condition-links :original-open-obligations :proof-discharge :cross-family-implications])))
    (is (= (:premises-by-fingerprint base) (select-keys (:premises-by-fingerprint joined) (keys (:premises-by-fingerprint base)))))
    (is (every? #(= :open (:discharge-state %)) (vals (:premises-by-fingerprint joined))))
    (is (= base (owner/extend-inventory! {} nil base refined)))
    (doseq [bad [qualified (assoc adopted :trusted-assumptions #{})
                 (assoc adopted :proof-discharge :performed)
                 (assoc adopted :subject-provenance :supplied)
                 (assoc-in adopted [:installation-binding :installation-ref] (str (random-uuid)))
                 (assoc-in adopted [:deployment-acceptance :premise-ids] #{})
                 (assoc-in adopted [:scope :command-subject :command-observation-ref] "other")
                 (assoc-in adopted [:obligations 0 :discharge-state] :discharged)]]
      (is (thrown? clojure.lang.ExceptionInfo (configured/extend-command-authority! base refined bad))))
    (doseq [bad [(assoc refined :historical-cut {})
                 (assoc-in refined [:historical-judgment :command-authentication-premises :scope :command-observation-ref] "other")
                 (assoc-in refined [:historical-judgment :command-authentication-premises :open-premise-fingerprints] #{})]]
      (is (thrown? clojure.lang.ExceptionInfo (configured/extend-command-authority! base bad adopted))))
    (is (thrown? clojure.lang.ExceptionInfo (configured/extend-command-authority! joined refined adopted)))
    (with-redefs [authority/describe! (constantly description)]
      (is (thrown? clojure.lang.ExceptionInfo (configured/extend-command-authority! base refined adopted))))))
