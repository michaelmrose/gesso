(ns gesso.assurance.example.reservation-submission-policy-test
  "Selected real-node adapter admission, not writer exclusion or host release."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.reference-writer-code :as writer-code]
            [gesso.assurance.operational-reservation-initializer :as initializer]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.outbox.schema :as schema]
            [xtdb.node :as xtn])
  (:import [java.time Instant]))

(defn- start-prepared-node! []
  (let [node (xtn/start-node {})]
    (try
      ;; Match the host's private preparation boundary, before policy
      ;; registration or any guarded initialization. No seed documents.
      (schema/ensure-owned-schema! node
        {physical/table ["_id" "revision" "created_at" "updated_at"
                         "status" "claims" "audit_tag"]})
      node
      (catch Throwable e
        (.close node)
        (throw e)))))

(defn- refusal [f]
  (try (f) :unexpected-success
       (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- frontier [node]
  (:latest-submitted-msg-ids (xtdb/status node)))

(defn- refused-before-api! [node f]
  (let [before (frontier node)
        observed (xtdb/capture-tx-api-calls! f)]
    (is (= :threw (:outcome observed)))
    (is (= :submission-policy-refused (:reason (ex-data (:error observed)))))
    (is (= [] (:events observed)))
    (is (= before (frontier node)))))

(defn- with-altered-submission! [alter f]
  (let [execute xtdb/execute-tx-from!]
    (with-redefs [xtdb/execute-tx-from!
                  (fn [ctx ops & [opts]]
                    (let [[changed changed-opts] (alter ops opts)]
                      (is (not= [ops opts] [changed changed-opts]))
                      (execute ctx changed changed-opts)))]
      (f))))

(defn- row [node slot]
  (first (xtdb/q node ["SELECT * FROM gesso_v1494_reservation_slots WHERE _id = ?" slot])))

(defn- intents [node]
  (xtdb/q node ["SELECT * FROM gesso_live_outbox"]))

(defn- retained-cut [node]
  (mapv #(set (xtdb/q node %))
        ["SELECT *, _valid_from, _valid_to, _system_from, _system_to FROM gesso_v1494_reservation_slots FOR VALID_TIME ALL FOR SYSTEM_TIME ALL"
         "SELECT *, _valid_from, _valid_to, _system_from, _system_to FROM gesso_live_outbox FOR VALID_TIME ALL FOR SYSTEM_TIME ALL"]))

(deftest selected-reservation-footprint-refuses-altered-submission
  (let [node (start-prepared-node!)
        slot "selected-slot"
        policy (physical/selected-submission-policy! node slot)
        owner (xtdb/register-owned-submission-policy! node policy)
        handle (xtdb/adapter-connectable! node)
        ctx {:biff.xtdb/node node :xtdb/connectable handle}
        extra [:put-docs physical/table (physical/initial-document "extra-slot")]
        seed #(physical/initialize-slot! ctx slot)
        reserve #(physical/execute-slot! ctx slot :slot/reserve :durable-outbox)
        release #(physical/execute-slot! ctx slot :slot/release :durable-outbox)]
    (try
      (testing "Only the exact selected registered generation is observed"
        (let [token (xtdb/current-submission-policy-token node)]
          (is (physical/selected-policy-generation-matches? node slot token false))
          (is (not (physical/selected-policy-generation-matches? node slot token true)))
          (is (not (physical/selected-policy-generation-matches? node "other" token false)))
          (is (not (physical/selected-policy-generation-matches? node slot (Object.) false)))
          (physical/selected-submission-policy! node "other")
          (is (physical/selected-policy-generation-matches? node slot token false))))
      (testing "No copied transaction, foreign slot or altered bootstrap reaches the API"
        (refused-before-api! node #(xtdb/execute-tx! handle [extra]))
        (refused-before-api! node #(physical/initialize-slot! ctx "foreign-slot"))
        (refused-before-api! node #(with-altered-submission! (fn [ops opts] [(conj ops extra) opts]) seed))
        (refused-before-api! node #(with-altered-submission! (fn [ops opts] [(subvec ops 1) opts]) seed))
        (is (= :committed (:commit/status (seed))))
        (is (= (physical/initial-document slot) (row node slot)))
        (is (nil? (row node "extra-slot")))
        (is (nil? (row node "foreign-slot"))))
      (testing "Exact domain, guard, outbox and options at the actual adapter boundary"
        (let [before (row node slot) cut (retained-cut node)]
          (doseq [alter [(fn [ops opts] [(conj ops extra) opts])
                         (fn [ops opts] [(subvec ops 1) opts])
                         (fn [ops opts] [(pop ops) opts])
                         (fn [ops opts] [(conj ops [:put-docs :foreign_table {:xt/id "foreign"}]) opts])
                         (fn [ops opts] [(assoc-in ops [(- (count ops) 2) 1]
                                                   {:into physical/table :valid-from (Instant/parse "2000-01-01T00:00:00Z")}) opts])
                         (fn [ops opts] [(update ops (dec (count ops)) conj
                                                (assoc (get-in ops [(dec (count ops)) 2]) :xt/id (random-uuid))) opts])
                         (fn [ops opts] [(assoc-in ops [(dec (count ops)) 2 :gesso.live.outbox/subject-id] "foreign-slot") opts])
                         (fn [ops _] [ops {:metadata {:outside true}}])]]
            (refused-before-api! node #(with-altered-submission! alter reserve)))
          (is (= before (row node slot)))
          (is (= cut (retained-cut node)))
          (is (empty? (xtdb/q node "SELECT table_name FROM information_schema.tables WHERE table_schema = 'public' AND table_name = 'foreign_table'")))
          (is (nil? (row node "extra-slot")))
          (is (empty? (intents node))))
        ;; A conveyed binding is not authority on another thread.
        (let [execute xtdb/execute-tx-from!]
          (refused-before-api! node
            #(with-redefs [xtdb/execute-tx-from!
                           (fn [context ops & [opts]]
                             (let [attempt @(future (try {:result (execute context ops opts)}
                                                        (catch Throwable e {:error e})))]
                               (if-let [error (:error attempt)] (throw error) (:result attempt))))]
               (reserve))))
        (is (= :committed (:commit/status (reserve))))
        (is (= ["reserved" 1 1] ((juxt :status :claims :revision) (row node slot))))
        (is (= 1 (count (intents node))))
        (let [execute xtdb/execute-tx-from! duplicate (atom nil) captured (atom nil)
              receipt (with-redefs [xtdb/execute-tx-from!
                                    (fn [context ops & [opts]]
                                      (reset! captured ops)
                                      (let [result (execute context ops opts)]
                                        (reset! duplicate (refusal #(execute context ops opts)))
                                        result))]
                        (release))]
          (is (= :committed (:commit/status receipt)))
          (is (= :submission-policy-refused @duplicate))
          (refused-before-api! node #(xtdb/execute-tx! handle @captured)))
        (is (= ["available" 0 2] ((juxt :status :claims :revision) (row node slot))))
        (is (= #{:slot/reserve :slot/release} (set (map :gesso.live.outbox/operation (intents node)))))
        (is (= 2 (count (intents node))))
        (is (every? #(= :pending (:gesso.live.outbox/status %)) (intents node))))
      (testing "The direct path remains usable under the same selected owner"
        (is (= :committed (:commit/status (physical/execute-slot! ctx slot :slot/reserve :direct))))
        (is (= 3 (:revision (row node slot))))
        (is (= 2 (count (intents node)))))
      (finally
        (is (= {:phase :fenced :in-flight 0} ((:fence-and-await! owner) 5000)))
        (.close node)
        ((:release! owner))))
    (is (= :owned-submission-retired (refusal #(xtdb/execute-tx! node [extra]))))))

(deftest selected-reservation-refuses-equal-but-differently-typed-footprint
  (let [node (start-prepared-node!)
        slot "typed-footprint"
        owner (xtdb/register-owned-submission-policy! node (physical/selected-submission-policy! node slot))
        ctx {:biff.xtdb/node node :xtdb/connectable (xtdb/adapter-connectable! node)}
        execute xtdb/execute-tx-from!
        seed #(physical/initialize-slot! ctx slot)]
    (try
      (let [before (frontier node)
            observed (xtdb/capture-tx-api-calls!
                      #(with-redefs [xtdb/execute-tx-from!
                                     (fn [context ops & [opts]]
                                       (let [original (get-in ops [1 2 :revision])
                                             changed (assoc-in ops [1 2 :revision] (int original))]
                                         (is (= ops changed))
                                         (is (not= (class original) (class (get-in changed [1 2 :revision]))))
                                         (execute context changed opts)))]
                         (seed)))]
        (is (= :threw (:outcome observed)))
        (is (= :submission-policy-refused (:reason (ex-data (:error observed)))))
        (is (= [] (:events observed)))
        (is (= before (frontier node)))
        (is (nil? (row node slot)))
        (is (= [#{} #{}] (retained-cut node))))
      (is (= :committed (:commit/status (seed))))
      (let [cut (retained-cut node)
            reserve #(physical/execute-slot! ctx slot :slot/reserve :durable-outbox)]
        (doseq [alter [(fn [ops] (update-in ops [(- (count ops) 2) 2 :revision] int))
                       (fn [ops] (update ops 0 #(apply list %)))]]
          (refused-before-api! node
            #(with-redefs [xtdb/execute-tx-from!
                           (fn [context ops & [opts]]
                             (let [changed (alter ops)]
                               (is (= ops changed))
                               (is (not (identical? ops changed)))
                               (execute context changed opts)))]
               (reserve))))
        (is (= cut (retained-cut node)))
        (is (= :committed (:commit/status (reserve))))
        (is (= ["reserved" 1 1] ((juxt :status :claims :revision) (row node slot))))
        (is (= 1 (count (intents node)))))
      (finally
        (is (= {:phase :fenced :in-flight 0} ((:fence-and-await! owner) 5000)))
        (.close node)
        ((:release! owner))))))

(deftest selected-manifest-refuses-inexact-establishment
  (let [node (start-prepared-node!)
        descriptor (reservation/publication-descriptor)
        infrastructure {:source-id physical/outbox-source-id
                        :managed-lineage (lifecycle/new-managed-lineage)
                        :descriptor descriptor}
        policy (physical/selected-submission-policy! node "selected-slot" infrastructure)
        owner (xtdb/register-owned-submission-policy! node policy)
        ops [["ASSERT 0 = (SELECT COUNT(*) FROM gesso_publication_manifests WHERE _id = ?)" physical/outbox-source-id]
             ["ASSERT 0 = (SELECT COUNT(*) FROM gesso_live_outbox WHERE gesso$live$outbox$source_id = ?)" physical/outbox-source-id]
             [:put-docs :gesso_publication_manifests {:xt/id physical/outbox-source-id :profile-version 1 :descriptor descriptor}]]]
    (try
      (let [token (xtdb/current-submission-policy-token node)
            selected #(physical/require-selected-policy-code! node "selected-slot" token)
            observed (selected)
            cp (System/getProperty "java.class.path")]
        (is (= :selected-in-process-writer-code-v2 (:profile observed)))
        (is (= :not-established (:writer-exclusion observed) (:loaded-code-attestation observed)))
        (is (= :reservation-writer-code-not-selected
               (refusal #(physical/require-selected-policy-code! node "other" token))))
        (is (= :reservation-writer-code-not-selected
               (refusal #(physical/require-selected-policy-code! node "selected-slot" (Object.)))))
        (try
          (System/setProperty "java.class.path" (str cp java.io.File/pathSeparator (first (str/split cp (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator))))))
          (is (= :writer-code-boundary-changed (refusal selected)))
          (finally (System/setProperty "java.class.path" cp)))
        (with-redefs [writer-code/observe! (constantly observed)]
          (is (= :reservation-writer-code-observer-replaced (refusal selected))))
        (doseq [v [#'xtdb/execute-tx! #'xtdb/submit-tx!
                   #'xtdb/execute-tx-from! #'xtdb/submit-tx-from!
                   #'xtdb/execute-tx-task #'xtdb/submit-tx-task]]
          (with-redefs-fn {v (fn [& _] (throw (AssertionError. "Observer invoked substituted writer")))}
            #(is (= :writer-code-root-replaced (refusal selected)) (str v))))
        (is (= observed (selected))))
      (is (= :unsupported-reservation-host-infrastructure
             (refusal #(physical/selected-submission-policy! node "selected-slot"
                         (assoc infrastructure :descriptor "foreign")))))
      (doseq [bad [[1] (subvec ops 1) (assoc-in ops [2 2 :descriptor] "foreign")
                   (assoc-in ops [2 2 :xt/id] "foreign")
                   (assoc-in ops [2 2 :extra] true)]]
        (refused-before-api! node #(xtdb/execute-tx! node bad)))
      (is (= [] (xtdb/q node "SELECT * FROM gesso_publication_manifests")))
      (is (nil? (manifest/require-compatible! node physical/outbox-source-id descriptor)))
      (is (= [{:xt/id physical/outbox-source-id :profile-version 1 :descriptor descriptor}]
             (xtdb/q node "SELECT * FROM gesso_publication_manifests")))
      (refused-before-api! node #(xtdb/execute-tx! node ops))
      (finally
        (is (= {:phase :fenced :in-flight 0} ((:fence-and-await! owner) 5000)))
        (.close node)
        ((:release! owner))))))

(deftest retained-seed-must-have-original-guarded-envelope
  (with-open [node (start-prepared-node!)]
    (let [slot "selected-slot"
          descriptor (reservation/publication-descriptor)
          infrastructure {:source-id physical/outbox-source-id
                          :managed-lineage (lifecycle/new-managed-lineage)
                          :descriptor descriptor}
          seed (physical/initial-document slot)]
      (manifest/require-compatible! node physical/outbox-source-id descriptor)
      ;; The exact seed row alone is insufficient: its original assertion
      ;; must also be present in the physical retained transaction.
      (xtdb/execute-tx! node [[:put-docs physical/table seed]])
      (is (= seed (row node slot)))
      (let [before (frontier node)
            cut (retained-cut node)
            capture (xtdb/capture-tx-api-calls!
                     #(physical/selected-submission-policy! node slot infrastructure))]
        (is (= :threw (:outcome capture)))
        (is (= :reservation-retained-root-mismatch (:reason (ex-data (:error capture)))))
        (is (empty? (:events capture)))
        (is (= before (frontier node)))
        (is (= cut (retained-cut node)))
        (is (nil? (xtdb/current-submission-policy-token node)))))))

(defn- check-retained-revision-rollback! []
  ;; Keep this history independent of the malformed current-row cases.
  (with-open [node (start-prepared-node!)]
    (let [slot "selected-slot"
          descriptor (reservation/publication-descriptor)
          infrastructure {:source-id physical/outbox-source-id
                          :managed-lineage (lifecycle/new-managed-lineage)
                          :descriptor descriptor}
          ctx {:biff.xtdb/node node :xtdb/connectable node}
          prepare! #(physical/selected-submission-policy! node slot infrastructure)
          seed (physical/initial-document slot)]
      (manifest/require-compatible! node physical/outbox-source-id descriptor)
      (is (= :committed (:commit/status (physical/initialize-slot! ctx slot))))
      (doseq [op [:slot/reserve :slot/release]]
        (is (= :committed (:commit/status (physical/execute-slot! ctx slot op :direct)))))
      (is (= 2 (:revision (row node slot))))
      (is (fn? (prepare!)))
      ;; Both rows are individually plausible. The second even restores
      ;; the revision expected from the total number of slot writes.
      (doseq [replacement [seed (assoc seed :revision 4 :updated-at "v1494-revision-4")]]
        (xtdb/execute-tx! node [[:put-docs physical/table replacement]])
        (is (= replacement (row node slot)))
        (let [before (frontier node)
              cut (retained-cut node)
              capture (xtdb/capture-tx-api-calls! prepare!)]
          (is (= :threw (:outcome capture)))
          (is (= :reservation-retained-root-mismatch (:reason (ex-data (:error capture)))))
          (is (empty? (:events capture)))
          (is (= before (frontier node)))
          (is (= cut (retained-cut node)))
          (is (nil? (xtdb/current-submission-policy-token node))))))))

(deftest retained-bootstrap-must-have-valid-current-slot
  (check-retained-revision-rollback!)
  (with-open [node (start-prepared-node!)]
    (let [slot "selected-slot"
          descriptor (reservation/publication-descriptor)
          infrastructure {:source-id physical/outbox-source-id
                          :managed-lineage (lifecycle/new-managed-lineage)
                          :descriptor descriptor}
          seed (physical/initial-document slot)
          ctx {:biff.xtdb/node node :xtdb/connectable node}
          prepare! #(physical/selected-submission-policy! node slot infrastructure)]
      (manifest/require-compatible! node physical/outbox-source-id descriptor)
      (let [establishment (manifest/check-retained-establishment! node physical/outbox-source-id descriptor)
            result (physical/initialize-slot! ctx slot)
            {:keys [tx-id system-time]} (xtdb/tx-consistency (:tx-result result))
            expected (initializer/required-bootstrap slot)
            checked (xtdb/check-initialization-envelope! node tx-id expected)]
        (is (= :committed (:commit/status result)))
        (is (= (initializer/required-seed slot) seed (row node slot)))
        (is (= :matched (:status checked)))
        (is (= tx-id (:tx-id checked)))
        (is (= 2 (:operation-count checked)))
        (is (true? (:committed? checked)))
        (is (< (:manifest-tx-id establishment) tx-id))
        (is (= (select-keys establishment [:manifest-envelope :manifest-tx-id])
               (manifest/require-initialization-root! node physical/outbox-source-id establishment
                                                      {:initialization-tx-id tx-id :system-time system-time})))
        (let [before (frontier node) cut (retained-cut node)]
          (is (fn? (prepare!)))
          (is (= before (frontier node)))
          (is (= cut (retained-cut node)))))
      ;; Valid non-seed successors produced by the original operations still
      ;; pass the acquisition check. Observe these before any foreign writes.
      (is (= :committed (:commit/status (physical/execute-slot! ctx slot :slot/reserve :direct))))
      (is (= ["reserved" 1 1] ((juxt :status :claims :revision) (row node slot))))
      (is (fn? (prepare!)))
      (is (= :committed (:commit/status (physical/execute-slot! ctx slot :slot/release :direct))))
      (is (= ["available" 0 2] ((juxt :status :claims :revision) (row node slot))))
      (is (fn? (prepare!)))
      (doseq [bad [(assoc seed :status "reserved" :claims 0)
                   (assoc seed :revision -1)
                   (assoc seed :created-at "foreign")
                   (assoc seed :audit-tag "changed")
                   (assoc seed :unexpected "foreign")
                   (assoc seed :status "reserved" :claims 1)
                   (assoc seed :revision 2 :updated-at "foreign")]]
        (xtdb/execute-tx! node [[:put-docs physical/table bad]])
        (let [before (frontier node)
              cut (retained-cut node)
              capture (xtdb/capture-tx-api-calls! prepare!)]
          (is (= :threw (:outcome capture)) (pr-str bad))
          (is (= :reservation-retained-root-mismatch (:reason (ex-data (:error capture)))))
          (is (empty? (:events capture)))
          (is (= before (frontier node)))
          (is (= cut (retained-cut node)))
          (is (nil? (xtdb/current-submission-policy-token node))))))))
