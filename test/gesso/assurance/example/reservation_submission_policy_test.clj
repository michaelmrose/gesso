(ns gesso.assurance.example.reservation-submission-policy-test
  "Selected real-node adapter admission, not writer exclusion or host release."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [gesso.assurance.example.physical-single-node-proving :as physical]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.reference-writer-code :as writer-code]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox :as outbox]
            [gesso.live.outbox.lifecycle :as lifecycle]
            [gesso.live.outbox.publication-manifest :as manifest]
            [xtdb.node :as xtn]))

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

(deftest selected-reservation-footprint-refuses-altered-submission
  (let [node (xtn/start-node {})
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
        (let [before (row node slot)]
          (doseq [alter [(fn [ops opts] [(conj ops extra) opts])
                         (fn [ops opts] [(subvec ops 1) opts])
                         (fn [ops opts] [(pop ops) opts])
                         (fn [ops opts] [(assoc-in ops [(dec (count ops)) 2 :gesso.live.outbox/subject-id] "foreign-slot") opts])
                         (fn [ops _] [ops {:metadata {:outside true}}])]]
            (refused-before-api! node #(with-altered-submission! alter reserve)))
          (is (= before (row node slot)))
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

(deftest selected-manifest-refuses-inexact-establishment
  (let [node (xtn/start-node {})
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
        (is (= :selected-in-process-writer-code-v1 (:profile observed)))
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
        (with-redefs [xtdb/execute-tx! (fn [& _] (throw (ex-info "unexpected" {})))]
          (is (= :writer-code-root-replaced (refusal selected))))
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
