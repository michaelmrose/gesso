(ns gesso.assurance.operational-writer-inventory-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-writer-inventory :as inventory]
            [gesso.assurance.reference-source-coverage :as coverage]
            [gesso.assurance.reference-mapped-host-recovery-test :as fixture]
            [gesso.live.outbox.host :as host]))

(def a1 :fixture.claim.helper-1/accept)
(def a2 :fixture.claim.helper-2/accept)
(def r1 :fixture.claim.helper-1/refuse)
(def r2 :fixture.claim.helper-2/refuse)
(def writers #{a1 a2 r1 r2})
(def readers #{:fixture.claim.helper-1/replay-accepted :fixture.claim.helper-1/replay-rejected
               :fixture.claim.helper-2/replay-accepted :fixture.claim.helper-2/replay-rejected})

(defn- check-altered-observation! [observe args]
  ;; Mutate a real retained sample at the observer seam, not provider state.
  (let [sample (coverage/observe-local-processed-retained-clocked-inputs! (get (first args) :xtdb/connectable))
        evidence? (fn [[op table]] (and (= :put-docs op) (= :gesso_transition_evidence table)))
        tx (first (filter #(some evidence? (:ops %)) (mapv :transaction (:clocked-replay-inputs sample))))
        tx-id (:tx-id tx)
        change (fn [f] (update sample :clocked-replay-inputs
                                #(mapv (fn [row] (if (= tx-id (get-in row [:transaction :tx-id])) (update-in row [:transaction :ops] f) row)) %)))
        without (change #(filterv (complement evidence?) %))
        wrong (change #(mapv (fn [op] (if (evidence? op) (assoc-in op [2 :mapping-fingerprint] "wrong") op)) %))]
    (is (= :observed (:status sample)))
    (is (some? tx-id))
    (doseq [altered [without wrong]]
      (with-redefs [coverage/observe-local-processed-retained-clocked-inputs! (constantly altered)]
        (let [report (observe args)]
          (is (= #{tx-id} (:unmatched-transactions report)))
          (is (= #{r2} (:committed-alternatives report)))
          (is (= #{a1 a2 r1} (:missing-committed-alternatives report))))))
    (with-redefs [coverage/observe-local-processed-retained-clocked-inputs!
                  (constantly (assoc sample :processed-retained-clocked-inputs-profile :obsolete))]
      (is (= :unavailable (:retained-cut (observe args)))))
    (let [calls (atom 0)]
      (with-redefs [coverage/observe-local-processed-retained-clocked-inputs!
                    (fn [_] (if (= 1 (swap! calls inc)) sample without))]
        (let [report (observe args)]
          (is (= :unavailable (:retained-cut report)))
          (is (= writers (:missing-committed-alternatives report)))
          (is (empty? (:transactions report))))))))

(deftest installed-race-retained-writer-deficits
  (let [start host/start! stop boot/stop! owner (atom nil) initial (atom nil) final (atom nil)
        observe (fn [[system assembly delegate admission]]
                  (inventory/observe-claim! system assembly delegate admission))]
    (binding [fixture/*source-owned-claim-compete* :http]
      (with-redefs [host/start! (fn [assembly delegate config & startup-checks]
                                 (let [system (apply start assembly delegate config startup-checks)
                                       args [system assembly delegate (get-in config [:mapped-writer-policy :admission])]]
                                   (try
                                     (reset! owner args)
                                     (reset! initial (observe args))
                                     system
                                     (catch Throwable e (host/stop! system) (throw e)))))
                    boot/stop! (fn [running]
                                 (try
                                   (when (identical? (:system running) (first @owner))
                                     (reset! final (observe @owner))
                                     (check-altered-observation! observe @owner)
                                     (let [foreign (observe (assoc @owner 3 (constantly nil)))]
                                       (is (= writers (:missing-committed-alternatives foreign)))
                                       (is (empty? (:installed-alternatives foreign)))))
                                   (finally (stop running))))]
        (fixture/check-source-owned-claim-startup-with-recorded-artifact!)))
    (is (= :observed (:retained-cut @initial)))
    (is (= writers (:missing-committed-alternatives @initial)))
    (is (empty? (:transactions @initial)))
    (is (= :observed (:retained-cut @final)))
    (is (= writers (:required-writers @final)))
    (is (= (into writers readers) (:installed-alternatives @final)))
    (is (= [a1 a2 r2] (mapv :alternative (:transactions @final))))
    (is (= [true false true] (mapv :committed (:transactions @final))))
    (is (= #{a1 r2} (:committed-alternatives @final)))
    (is (= #{a2} (:aborted-alternatives @final)))
    (is (= #{a2 r1} (:missing-committed-alternatives @final)))
    (is (= readers (:unobserved-read-only @final)))
    (is (= 3 (count (:unobserved-dispatch @final))))
    (is (empty? (:unmatched-transactions @final)))
    (is (= :not-established (:generation-correspondence @final)))
    (is (= :none (:authority @final)))
    (is (= :not-issued (:certificate @final)))
    (let [retired (observe @owner)]
      (is (= :unavailable (:retained-cut retired)))
      (is (= writers (:missing-committed-alternatives retired)))
      (is (= (into writers readers) (:missing-installed-alternatives retired))))))
