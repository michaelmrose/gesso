(ns gesso.assurance.operational-installation-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-installation-inventory :as inventory]
            [gesso.assurance.operational-writer-ingress :as ingress]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]
            [gesso.live.application-preflight.fixture :as temp]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.core :as live]
            [gesso.live.progression :as progression]
            [gesso.live.source :as source]
            [gesso.live.outbox.model-publication :as publication]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.host-probe :as host-probe]
            [xtdb.node :as xtn]))

(deftest actual-claim-owner-inventory-and-omission
  (let [start host/start! sampled (atom nil) omitted (atom nil)]
    (with-redefs [host/start!
                  (fn [assembly delegate config & startup-checks]
                    (let [admission (get-in config [:mapped-writer-policy :admission])
                          observe (fn [system] (inventory/observe-claim! system assembly delegate admission))]
                      (when (nil? @omitted)
                        ;; An actual host with no fragment wrapper, not a modified report.
                        ;; Use the ordinary host path on a separate volatile store:
                        ;; this isolates the installed check from the earlier Claim guard.
                        (let [result (try
                                       (start assembly delegate
                                              (-> config
                                                  (dissoc :assembled-fragments)
                                                  (assoc :xtdb-config {}
                                                         :pre-traffic-check!
                                                         (fn [system]
                                                           (inventory/require-claim! system assembly delegate admission)
                                                           true))))
                                       (catch clojure.lang.ExceptionInfo e e))]
                          (when (map? result) (host/stop! result))
                          (is (= ::inventory/incomplete-installation (:error/type (ex-data result))))
                          (reset! omitted (:report (ex-data result)))))
                      (host-probe/start-observed! start assembly delegate config startup-checks
                                    (fn [system check!]
                                      (let [report (observe system)]
                                        (reset! sampled {:system system :assembly assembly :delegate delegate :admission admission})
                                        (is (= :selected-installation-matched (:status report)))
                                        (is (= 3 (count (:observed-routes report))))
                                        (is (= 7 (count (:observed-targets report))))
                                        (is (= :current-mapped (:writer-generation report)))
                                        (is (= :not-observed (:physical-dispatch report)))
                                        (is (= :none (:authority report)))
                                        (let [writers (:writer-ingress report)]
                                          (is (= :current (:owner writers)))
                                          (is (= :current-mapped (:adapter-policy writers)))
                                          (is (= :mapped-initializer (:bootstrap writers)))
                                          (is (= #{:request/claim} (:operation-executors writers)))
                                          (is (= :present (:raw-owner-connectable writers)))
                                          (is (= :present (:principal-callback writers) (:delegate-callback writers)))
                                          (is (every? (:explicit-config-callbacks writers)
                                                      [[:pre-traffic-check!] [:mapped-writer-policy :observe!]
                                                       [:assembled-operations :authorize-request?]
                                                       [:assembled-fragments :resolve-id]
                                                       [:assembled-sse :session-authorized?]]))
                                          (is (= :not-established (:complete-writer-coverage writers)))
                                          (is (= :none (:authority writers))))
                                        (let [strict (ingress/compare-config-callbacks! system assembly delegate config)
                                              scoped (inventory/require-claim-config-callbacks! system assembly delegate config)]
                                          (is (= :matched (:status strict)))
                                          (is (empty? (:mismatched strict)))
                                          (is (= :matched (:status scoped)))
                                          (is (empty? (:excluded-paths scoped)))
                                          (is (contains? (:observed scoped) [:pre-traffic-check!]))
                                          (is (= :not-established (:callback-body-exclusion scoped))))
                                        (is (= :unobserved (:host (observe (with-meta system {:copy true})))))
                                        (is (= :unobserved (:writer-generation
                                                           (inventory/observe-claim! system assembly delegate (constantly nil))))))
                                      (check! system)))))]
      (fixture/check-source-owned-claim-startup-with-recorded-artifact!))
    (is (= :matched (:host @omitted)))
    (is (= :current-mapped (:writer-generation @omitted)))
    (is (= :incomplete-or-mismatched (:status @omitted)))
    (is (= #{[:example/two-helper-claim :fragment-route :request-list]} (:missing @omitted)))
    (is (= 2 (count (:observed-routes @omitted))))
    (let [{:keys [system assembly delegate admission]} @sampled
          retired (inventory/observe-claim! system assembly delegate admission)]
      (is (= :unobserved (:host retired)))
      (is (= :unobserved (:writer-generation retired)))
      (is (= 3 (count (:missing retired))))
      (is (empty? (:observed-targets retired)))
      (is (= :not-established (:complete-writer-coverage retired)))
      (is (= :unobserved (get-in retired [:writer-ingress :owner])))
      (is (= #{} (get-in retired [:writer-ingress :explicit-config-callbacks])))
      (is (= #{} (get-in retired [:writer-ingress :operation-executors])))
      (is (= :unobserved (get-in retired [:writer-ingress :raw-owner-connectable]))))))

(deftest reviewed-ingress-retains-lifecycle-and-bypass-duties
  (let [entries (ingress/reviewed-entry-points)]
    (is (= #{:model-plan :adapter :manifest :mapped-initializer :reservation-bootstrap
             :reservation-operation :lease :acknowledgment :owner-lifecycle :history-callbacks
             :raw-provider :alternate-jdbc :biff-provider :mediated-diagnostic :diagnostic-provider :external-storage}
           (set (keys entries))))
    (is (= {:sources '[gesso.model.resolution-observation/execute-physical!]
            :phase :any :duty :mediate}
           (:mediated-diagnostic entries)))
    (is (not (some #{'gesso.model.resolution-observation/execute-physical!}
                   (get-in entries [:diagnostic-provider :sources]))))
    (doseq [id [:raw-provider :alternate-jdbc :biff-provider :diagnostic-provider]]
      (is (= :exclude-unmediated-access (get-in entries [id :duty]))))
    (doseq [[id {:keys [sources]}] entries source sources]
      (is (if (namespace source)
            (let [n (symbol (namespace source))]
              (require n)
              (var? (ns-resolve n (symbol (name source)))))
            (class? (Class/forName (str source)))) [id source]))))

(deftest selected-claim-refuses-extra-startup-config-callback
  (let [start host/start! starts (atom 0) calls (atom 0)
        foreign (fn [] (swap! calls inc))
        error (with-redefs [host/start!
                            (fn [assembly delegate config & startup-checks]
                              ;; The fixture first exercises a deliberately wrong
                              ;; source; change only the subsequent valid startup.
                              (apply start assembly delegate
                                     (cond-> config
                                       (= 2 (swap! starts inc))
                                       (assoc-in [:rules-context :foreign-callback] foreign)) startup-checks))]
                (try (fixture/check-source-owned-claim-startup-with-recorded-artifact!)
                     nil
                     (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (is (= 2 @starts))
    (is (= ::inventory/config-callback-mismatch (:error/type error)))
    (is (= #{[:rules-context :foreign-callback]} (get-in error [:report :unexpected])))
    (is (= :not-acquired (get-in error [:report :owner])))
    (is (= :pre-acquisition (get-in error [:report :phase])))
    (is (empty? (get-in error [:report :excluded-paths])))
    (is (= :not-established (get-in error [:report :callback-body-exclusion])))
    (is (zero? @calls))))

(deftest selected-claim-refuses-history-callbacks-before-acquisition
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]]
         (let [start @host-var
               start-node xtn/start-node
               acquired (atom 0)
               calls (atom [])
               history {:key (byte-array 32) :deployment-id "foreign-history"
                        :max-steps 1 :load! (fn [] (swap! calls conj :load) nil)
                        :save! (fn [_] (swap! calls conj :save) nil)}
               error (with-redefs-fn
                       {host-var (fn [assembly delegate config & startup-checks]
                                   (apply start assembly delegate
                                          (assoc config :history-audit history) startup-checks))
                        #'xtn/start-node (fn [& args]
                                           (swap! acquired inc)
                                           (apply start-node args))}
                       (fn []
                         (try
                           (let [running (entry options)]
                             (boot/stop! running)
                             nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
           (is (= ::inventory/config-callback-mismatch (:error/type error)))
           (is (= :pre-acquisition (get-in error [:report :phase])))
           (is (= :not-acquired (get-in error [:report :owner])))
           (is (= #{[:history-audit :load!] [:history-audit :save!]}
                  (get-in error [:report :unexpected])))
           (is (zero? @acquired))
           (is (empty? @calls)))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))


(deftest startup-config-comparison-does-not-invoke-or-hide-callbacks
  (let [calls (atom 0)
        original (fn [& _] (swap! calls inc))
        foreign (fn [& _] (swap! calls inc))
        expected {:assembled-publication {:subject-keys {:topic :id}}
                  :rules-context {:nested [original]}
                  :private-activation-check! original
                  :pre-traffic-check! original}
        compare! #(ingress/compare-claim-startup-config! expected %)]
    (is (= :matched (:status (compare! expected))))
    (is (= #{[:pre-traffic-check!]}
           (:mismatched (compare! (assoc expected :pre-traffic-check! foreign)))))
    (is (= #{[:pre-traffic-check!]}
           (:missing (compare! (dissoc expected :pre-traffic-check!)))))
    (is (= #{[:rules-context :nested 0]}
           (:missing (compare! (assoc-in expected [:rules-context :nested] [])))))
    (is (= #{[:private-activation-check!]}
           (:mismatched (compare! (assoc expected :private-activation-check! foreign)))))
    (let [report (compare! (assoc-in expected [:live-options :rules] [foreign]))]
      (is (= :incomplete-or-mismatched (:status report)))
      (is (= #{[:live-options :rules 0]} (:unexpected report))))
    (is (= :incomplete-or-mismatched (:status (compare! (dissoc expected :assembled-publication)))))
    (is (= :incomplete-or-mismatched (:status (compare! nil))))
    (is (zero? @calls)))
  (doseq [start [host/start! host/install-private!]
          check! [nil (constantly false) (constantly :truthy)]]
    (is (= :pre-acquisition-check-not-accepted
           (try (start nil nil {} check!) nil
                (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))))

(deftest selected-claim-binds-original-pre-traffic-verifier
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]
               mutation [:replace :remove]]
         (let [start @host-var
               start-node xtn/start-node
               acquired (atom 0)
               calls (atom 0)
               error (with-redefs-fn
                       {host-var (fn [assembly delegate config & startup-checks]
                                   (apply start assembly delegate
                                          (case mutation
                                            :replace (assoc config :pre-traffic-check!
                                                            (fn [_] (swap! calls inc) true))
                                            :remove (dissoc config :pre-traffic-check!))
                                          startup-checks))
                        #'xtn/start-node (fn [& args]
                                           (swap! acquired inc)
                                           (apply start-node args))}
                       (fn []
                         (try
                           (let [running (entry options)]
                             (boot/stop! running)
                             nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
           (is (= ::inventory/config-callback-mismatch (:error/type error)))
           (is (= :pre-acquisition (get-in error [:report :phase])))
           (is (= #{[:pre-traffic-check!]}
                  (get-in error [:report (if (= mutation :replace) :mismatched :missing)])))
           (is (zero? @acquired))
           (is (zero? @calls)))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest selected-claim-refuses-substituted-provider-config-before-acquisition
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (is (seq (:xtdb-config options)))
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]]
         (let [start @host-var
               start-node xtn/start-node
               acquired (atom 0)
               returned? (atom false)
               error (with-redefs-fn
                       {host-var (fn [assembly delegate config & startup-checks]
                                   ;; A valid volatile provider, not a malformed config.
                                   (apply start assembly delegate (assoc config :xtdb-config {}) startup-checks))
                        #'xtn/start-node (fn [& args]
                                           (swap! acquired inc)
                                           (apply start-node args))}
                       (fn []
                         (try
                           (let [running (entry options)]
                             (reset! returned? true)
                             (boot/stop! running)
                             nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
           (is (= ::inventory/provider-config-mismatch (:error/type error)))
           (is (= :pre-acquisition (get-in error [:report :phase])))
           (is (= :incomplete-or-mismatched (get-in error [:report :status])))
           (is (zero? @acquired))
           (is (false? @returned?)))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest selected-provider-config-comparison-requires-matching-maps
  (let [original {:log [:local {:path "/declared/log"}]
                  :storage [:local {:path "/declared/storage"}]}
        check #(inventory/require-claim-provider-config! %1 %2 :pre-acquisition)]
    (is (= :matched (:status (check original (into {} original)))))
    (is (= :matched (:status (check {} {}))))
    (doseq [[expected actual] [[original nil] [nil nil] [original {}]
                               [original (assoc-in original [:storage 1 :path] "/other/storage")]]]
      (let [error (try (check expected actual) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= ::inventory/provider-config-mismatch (:error/type error)))
        (is (= {:scope :selected-claim-provider-config :phase :pre-acquisition
                :status :incomplete-or-mismatched
                :physical-provider-correspondence :not-established
                :authority :none :certificate :not-issued}
               (:report error)))))))

(deftest selected-claim-refuses-substituted-source-before-durable-writes
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]]
         (temp/with-temp-dir
          (fn [dir]
            (let [store {:log [:local {:path (temp/child-path dir "log")}]
                         :storage [:local {:path (temp/child-path dir "storage")}]}
                  start @host-var
                  start-node xtn/start-node
                  acquired (atom 0)
                  foreign (str (:source-id options) "-substituted")
                  error (with-redefs-fn
                          {host-var (fn [assembly delegate config & startup-checks]
                                      (apply start assembly delegate
                                             (assoc config :source-id foreign) startup-checks))
                           #'xtn/start-node (fn [& args]
                                            (swap! acquired inc)
                                            (apply start-node args))}
                          (fn []
                            (try
                              (let [running (entry (assoc options :xtdb-config store))]
                                (boot/stop! running)
                                nil)
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
              (is (= ::inventory/source-config-mismatch
                     (:error/type error)))
              (is (= :pre-acquisition (get-in error [:report :phase])))
              (is (zero? @acquired))
              ;; Reopen the exact persistent store independently of the host.
              ;; A fresh store refused before acquisition must not even have
              ;; the owned schema. XTDB 2.2.1 rejects queries of absent tables.
              ;; Query the actual catalog, not a caught missing-table error.
              (with-open [node (start-node store)]
                (let [tables (set (map :table-name
                                       (xtdb/q-from node "SELECT table_name FROM information_schema.tables WHERE table_schema = 'public'")))]
                  (doseq [table ["gesso_publication_manifests" "gesso_initializations" "requests"]]
                    (is (not (contains? tables table)) table)))
                ;; Include aborted submissions: no application transaction
                ;; should have reached this freshly reopened store at all.
                (is (empty? (xtdb/q-from node "SELECT _id FROM xt.txs")))))))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest selected-source-id-comparison-rejects-missing-or-foreign-identities
  (is (true? (inventory/require-claim-source-id! "declared" "declared")))
  (doseq [[expected actual] [["declared" "foreign"] ["declared" nil]
                             [nil nil] ["" ""] ["  " "  "] [1 1]]]
    (let [error (try (inventory/require-claim-source-id! expected actual) nil
                     (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= ::inventory/source-config-mismatch (:error/type error)))
      (is (= {:scope :selected-claim-source-id :phase :pre-acquisition
              :owner :not-acquired :status :incomplete-or-mismatched
              :authority :none :certificate :not-issued}
             (:report error))))))

(deftest selected-claim-refuses-remaining-startup-config-substitutions
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]
               [field change] [[:worker-options #(assoc-in % [:worker-options :worker-id] "substituted-worker")]
                               [:live-options #(assoc-in % [:live-options :source-options] {})]
                               [:http-jdk #(dissoc % :http-jdk)]
                               [:stop-timeout-ms #(assoc % :stop-timeout-ms 9000)]]]
         (let [start @host-var start-node xtn/start-node
               acquired (atom 0)
               error (with-redefs-fn
                       {host-var (fn [assembly delegate config & startup-checks]
                                   (apply start assembly delegate (change config) startup-checks))
                        #'xtn/start-node (fn [& args]
                                          (swap! acquired inc)
                                          (apply start-node args))}
                       (fn []
                         (try
                           (let [running (entry (assoc options :xtdb-config {}))]
                             (boot/stop! running) nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
           (is (= ::inventory/deployment-config-mismatch (:error/type error)) field)
           (is (= :pre-acquisition (get-in error [:report :phase])) field)
           (is (contains? (get-in error [:report :different-fields]) field) field)
           (is (zero? @acquired) field))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest selected-deployment-config-compares-whole-map
  (let [original {:assembled-publication {:subject-keys {:topic :id}}
                  :live-options {} :worker-options {:worker-id "declared"}
                  :http-jdk {:port 0} :rules-context {}}
        check #(inventory/require-claim-deployment-config! original %1 %2)
        installed (assoc-in original [:live-options :rules] [])]
    (is (= :matched (:status (check original :pre-acquisition))))
    (is (= :matched (:status (check installed :installed-config))))
    (is (= :excluded (:generated-publication-rules (check installed :installed-config))))
    (doseq [[actual phase field] [[installed :pre-acquisition :live-options]
                                  [(assoc installed :stop-timeout-ms nil) :installed-config :stop-timeout-ms]
                                  [(dissoc original :http-jdk) :pre-acquisition :http-jdk]
                                  [(assoc-in installed [:worker-options :worker-id] "foreign") :installed-config :worker-options]
                                  [(assoc-in installed [:live-options :source-options] {}) :installed-config :live-options]
                                  [nil :pre-acquisition :http-jdk]]]
      (let [error (try (check actual phase) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= ::inventory/deployment-config-mismatch (:error/type error)))
        (is (contains? (get-in error [:report :different-fields]) field))))))

(deftest selected-claim-refuses-substituted-acquisition-bindings
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (doseq [[entry host-var] [[boot/start! #'host/start!]
                                [boot/install-private! #'host/install-private!]]
               target [:assembly :delegate :both]]
         (let [start @host-var start-node xtn/start-node
               acquired (atom 0) calls (atom 0)
               error (with-redefs-fn
                       {host-var (fn [assembly delegate config & startup-checks]
                                   (let [copied (with-meta assembly {:substituted true})
                                         wrapper (fn [request]
                                                   (swap! calls inc)
                                                   (delegate request))]
                                     (is (= assembly copied))
                                     (is (not (identical? assembly copied)))
                                     (apply start
                                            (if (#{:assembly :both} target) copied assembly)
                                            (if (#{:delegate :both} target) wrapper delegate)
                                            config startup-checks)))
                        #'xtn/start-node (fn [& args]
                                          (swap! acquired inc)
                                          (apply start-node args))}
                       (fn []
                         (try
                           (let [running (entry (assoc options :xtdb-config {}))]
                             (boot/stop! running) nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
           (is (= ::inventory/acquisition-binding-mismatch (:error/type error)) target)
           (is (= :pre-acquisition (get-in error [:report :phase])) target)
           (is (= (case target :assembly #{:assembly} :delegate #{:delegate} :both #{:assembly :delegate})
                  (get-in error [:report :mismatched])) target)
           (is (zero? @acquired) target)
           (is (zero? @calls) target))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest pre-acquisition-check-receives-exact-inputs
  (let [assembly {:assembly :selected}
        delegate (fn [_] {:status 200})
        config {:source-id "selected"}]
    (is (true? (inventory/require-claim-acquisition-bindings! assembly delegate assembly delegate)))
    (doseq [start [host/start! host/install-private!]]
      (let [seen (atom nil)
            error (try (start assembly delegate config
                              (fn [a d c] (reset! seen [a d c]) false))
                       nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :pre-acquisition-check-not-accepted (:reason error)))
        (is (every? true? (map identical? [assembly delegate config] @seen)))))))

(deftest selected-claim-rejects-incorrect-effective-publication-rules
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (let [create live/create profile! publication/profile!]
         (doseq [[entry seam substitute expected]
                 [[boot/start! #'live/create
                   (fn [opts] (create (assoc opts :rules []))) :effective-rules]
                  [boot/install-private! #'publication/profile!
                   (fn [assembly opts]
                     (assoc (profile! assembly opts) :rules
                            [{:when (fn [_ _] true)
                              :expand (fn [_ change] (select-keys change [:topic :id]))}]))
                   :known-expansion]
                  [boot/start! #'live/create
                   (fn [opts] (create (assoc opts :source-options {:max-active-consumers 1})))
                   :effective-source]
                  [boot/install-private! #'live/create
                   (fn [opts] (assoc-in (create opts) [:source :max-pending-puts-per-consumer] 1))
                   :effective-source]]]
           (let [calls (atom 0) returned? (atom false)
                 error (with-redefs-fn
                         {seam (fn [& args]
                                 (swap! calls inc)
                                 (apply substitute args))}
                         (fn []
                           (try
                             (let [running (entry (assoc options :xtdb-config {}))]
                               (reset! returned? true)
                               (boot/stop! running) nil)
                             (catch clojure.lang.ExceptionInfo e (ex-data e)))))]
             (is (pos? @calls))
             (is (= ::inventory/publication-rule-mismatch (:error/type error)))
             (is (= expected (get-in error [:report :failure])))
             (is (false? @returned?))))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest selected-claim-refuses-substituted-worker-inputs
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (let [start lifecycle/start-managed!]
         (doseq [[entry field] [[boot/install-private! :live-runtime]
                                [boot/start! :rules-context]
                                [boot/install-private! :lease-millis]
                                [boot/install-private! :max-items]
                                [boot/install-private! :poll-ms]]]
           (let [calls (atom 0) returned? (atom false)
                 error (with-redefs [lifecycle/start-managed!
                                     (fn [node runtime ctx source opts lineage]
                                       (swap! calls inc)
                                       (start node
                                              (if (= field :live-runtime)
                                                (with-meta runtime {:substituted true}) runtime)
                                              (if (= field :rules-context)
                                                (assoc ctx :foreign-context true) ctx)
                                              source (case field
                                                       :lease-millis (assoc opts :lease-millis 12345)
                                                       :max-items (assoc opts :max-items 3)
                                                       :poll-ms (assoc opts :poll-ms 1234)
                                                       opts) lineage))]
                         (try
                           (let [running (entry (assoc options :xtdb-config {}))]
                             (reset! returned? true)
                             (boot/stop! running) nil)
                           (catch clojure.lang.ExceptionInfo e (ex-data e))))]
             (is (= 1 @calls))
             (is (= ::inventory/worker-binding-mismatch (:error/type error)))
             (is (= #{(if (#{:lease-millis :max-items :poll-ms} field) :worker-options field)}
                    (get-in error [:report :mismatched])))
             (is (false? @returned?))))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))


(deftest selected-claim-scheduled-publication-preserves-progression
  ;; Keep the original scheduler, cycle, acquisition, delivery and provider.
  ;; Observe completed cycles before later empty polls replace :last-cycle.
  (let [sample (atom nil)
        installed-source (atom nil)
        active-interest (atom nil)
        boot! @#'fixture/check-source-owned-boot!
        advisory! @#'fixture/check-reader-advisory!
        opts {:worker-id "assembled-recovery" :poll-ms 5000
              :max-items 1 :lease-millis 45000}]
    (binding [fixture/*source-owned-claim-advisory* :refresh
              fixture/*source-owned-claim-acquisition-observer*
              (fn [observation]
                (reset! sample observation)
                (reset! active-interest
                        {:scopes (set (vals (into {} (:subscription-keys @installed-source))))
                         :stats (source/stats @installed-source)}))]
      (with-redefs-fn
        {#'fixture/check-source-owned-boot!
         (fn [options & args] (apply boot! (assoc options :worker-options opts) args))
         #'fixture/check-reader-advisory!
         (fn [client request get! reader initial system worker & args]
           (let [state (:state worker) cycles (atom [])
                 src (get-in system [:gesso.live/system :source])
                 before (source/stats src)]
             (reset! installed-source src)
             (add-watch state ::completed-cycles
                        (fn [_ _ before after]
                          (when (and (> (:cycles after) (:cycles before))
                                     (pos? (get-in after [:last-cycle :dispatch-accepted])))
                            (swap! cycles conj after))))
             (try
               (let [result (apply advisory! client request get! reader initial system worker args)
                     done (#'fixture/await-worker-state! worker #(>= (:total-dispatch-accepted %) 2))
                     rows (xtdb/q-from (:xtdb/connectable system) "SELECT * FROM gesso_live_outbox")
                     observed @cycles
                     items (mapv #(-> % :last-cycle :results first) observed)
                     by-id (into {} (map (juxt :xt/id identity)) rows)
                     wire (get-in @sample [:stream :payload :progression])
                     requirement (progression/wire->requirement wire)]
                 (is (= opts (:options worker)))
                 (is (= #{{:topic :example/request-list :id "l1"}} (:scopes @active-interest)))
                 (is (= 1 (get-in @active-interest [:stats :subscription-count])))
                 (is (= 0 (get-in @active-interest [:stats :broadcast-tap-count])))
                 (is (= (:id src) (get-in @active-interest [:stats :id])))
                 (is (= #{[:request "l1"] [:request-assignment "l1"]}
                        (set (map (juxt :gesso.live.outbox/topic :gesso.live.outbox/subject-id) rows))))
                 (let [after (source/stats src)]
                   (is (= 2 (- (:accepted-count after) (:accepted-count before))))
                   (is (= 2 (- (:fanout-count after) (:fanout-count before))))
                   (is (= 0 (- (:total-error-count after) (:total-error-count before))))
                   (is (<= 1 (- (:attempted-count after) (:attempted-count before)) 2)))
                 (is (= 2 (:total-dispatch-accepted done) (count rows) (count items)))
                 (is (every? #(= 1 (get-in % [:last-cycle :processed])) observed))
                 (is (= (set (keys by-id)) (set (map :intent-id items))))
                 (is (apply < (map :cycles observed)))
                 (is (some #(progression/covers? requirement (:progression %)) items))
                 (doseq [item items
                         :let [row (get by-id (:intent-id item))]]
                   (is (= :dispatch-accepted (:gesso.live.outbox/status row)))
                   (is (= (:worker-id opts) (:worker-id item) (:gesso.live.outbox/lease-owner row)))
                   (is (= (:lease-id item) (:gesso.live.outbox/lease-id row)))
                   (is (= (:receipt-id item) (:gesso.live.outbox/dispatch-receipt-id row)))
                   (is (= :gesso.live/synchronous-source (:gesso.live.outbox/dispatch-adapter row)))
                   (is (some? (:progression item))))
                 result)
               (finally (remove-watch state ::completed-cycles)))))}
        fixture/check-source-owned-claim-startup-with-recorded-artifact!))))

(deftest selected-claim-refuses-foreign-settlement-projectors-before-acquisition
  (with-redefs-fn
    {#'fixture/check-source-owned-boot!
     (fn [options & _]
       (let [calls (atom 0)
             original (:executor options)
             projector (publication/registered-projector original)
             foreign (publication/build-executor
                      {:operation :request/claim :submission-mode! (constantly :reconcile)
                       :construct! (fn [& _] (throw (AssertionError. "Unexpected construction")))
                       :may-disclose? (constantly true)
                       :project! (fn [i r] (projector i r))})]
         (is (fn? projector))
         (with-redefs [host/start! (fn [& _] (swap! calls inc) (throw (AssertionError. "Unexpected acquisition")))
                       host/install-private! (fn [& _] (swap! calls inc) (throw (AssertionError. "Unexpected acquisition")))]
           (doseq [[entry executor] [[boot/start! foreign]
                                     [boot/install-private! (fn [i] (original i))]]]
             (let [error (try (entry (assoc options :executor executor)) nil
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))]
               (is (= ::boot/invalid-boot (:error/type error)))
               (is (= :settlement-projector-mismatch (:reason error)))))
           (is (zero? @calls)))))}
    fixture/check-source-owned-claim-startup-with-recorded-artifact!))
