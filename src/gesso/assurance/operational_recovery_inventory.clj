(ns gesso.assurance.operational-recovery-inventory
  "Selected Claim recovery observations, not storage identity or release authority."
  (:require [clojure.set :as set]
            [gesso.assurance.example.claim-command-observation :as command]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.choreo.identity :as identity]
            [gesso.model.command-resolution :as resolution]))

(def job-id :operational-job/claim-recovery)
(def required-scenarios #{:response-loss :restart :conflicting-replay :revoked-recovery})

;; Distinct local connectables, not durable identity or lineage proof.
(def required-store-observations
  {:response-loss 2 :restart-origin 1 :restart-reopened 2 :restart-copy 2
   :conflicting-replay 9 :revoked-recovery 9 :concurrent-recovery 2})

(defn store-reference [binding role opening-id]
  [(:run-fingerprint binding) role opening-id])

(defn required-origin [binding opened]
  {:run-fingerprint (:run-fingerprint binding)
   :opened opened
   :stores (into {} (map (fn [[role n]]
                           [role (vec (repeat n (get opened role)))]))
                 required-store-observations)})

(defn- opening-matches? [binding role reference]
  (and (vector? reference) (= 3 (count reference))
       (= (store-reference binding role (peek reference)) reference)
       (string? (peek reference))
       (re-matches #"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}" (peek reference))))

(defn origin-diagnostics [binding offered]
  (let [opened (if (map? (:opened offered)) (:opened offered) {})
        stores (if (map? (:stores offered)) (:stores offered) {})
        expected (required-origin binding opened)
        required (set (keys required-store-observations))
        present (set/intersection (set (keys opened)) (set (keys stores)))
        opening-ids (frequencies (map #(when (vector? %) (peek %)) (vals opened)))
        invalid-openings (into #{} (remove (fn [role]
                                             (let [reference (get opened role)]
                                               (and (opening-matches? binding role reference)
                                                    (= 1 (get opening-ids (peek reference)))))))
                               (set/intersection required (set (keys opened))))
        mismatched (into #{} (remove #(= (get-in expected [:stores %]) (get stores %)))
                         (set/intersection required present))
        run-matches? (and (string? (:run-fingerprint binding))
                          (= (:run-fingerprint expected) (:run-fingerprint offered)))]
    {:status (if (and run-matches? (empty? invalid-openings)
                      (= required (set (keys opened))) (= expected offered))
               :matched-local-store-observations :incomplete-or-mismatched)
     :run-matches? (boolean run-matches?)
     :missing-store-roles (set/difference required present)
     :unexpected-store-roles (set/difference (set/union (set (keys opened)) (set (keys stores))) required)
     :invalid-opening-roles invalid-openings :mismatched-store-roles mismatched
     :storage-identity :not-established}))

(defn- original [] (requirements/describe! (model/model-source)))

(defn- record [helper id branch time]
  (resolution/command-record
   {:command-id (identity/command-id id) :principal (identity/principal helper)
    :operation :request/claim :arguments {:request-id "r1"}}
   (get-in (model/outcome-declarations) [(model/alternative-id helper branch) :outcome]) time))

(defn- restart-matches? [binding {:keys [source-fingerprint journals transactions attempts] :as facts}]
  (let [winner (record "helper-1" "claim-1" :accept "t1")
        loser (record "helper-2" "claim-2" :refuse "t2")
        expected (vec (for [store ["original" "copy"]
                            [r status] [[winner :already-incorporated] [loser :rejected]]
                            :let [b (:gesso.command/binding r)
                                  e (identity/execution-id (str "reopened-" store "-" (resolution/record-id b)))]]
                        {:store store :requested b :execution-id e
                         :settlement {:command-id (:command-id b) :execution-id e
                                      :resolution status :outcome (get-in r [:gesso.command/outcome :outcome])}
                         :projection {:status :claimed :helper "helper-1"}
                         :records [r] :history-status :observed :same-history? true
                         :same-rows? true :same-policy-events? true
                         :calls 0 :claims 0 :events 0 :construction-count 2 :recovery-count 1}))]
    (and (= #{:source-fingerprint :journals :transactions :attempts} (set (keys facts)))
         (= (:source-fingerprint binding) source-fingerprint)
         (= #{winner loser} journals)
         (vector? transactions) (= 9 (count transactions))
         (every? #(and (map? %) (= #{:tx-id :committed :journals} (set (keys %)))
                       (integer? (:tx-id %))) transactions)
         (apply < (map :tx-id transactions))
         (= [true true true true true true true false true] (mapv :committed transactions))
         (= [[] [] [winner] [] [] [] [] [(record "helper-2" "claim-2" :accept "t1")] [loser]]
            (mapv :journals transactions))
         (vector? attempts) (= expected attempts))))

(defn required-report []
  {:scope :selected-claim-commit-recovery
   :source-fingerprint (:source-fingerprint (original))
   :required-scenarios required-scenarios :observed-scenarios required-scenarios
   :missing-scenarios #{} :mismatched-scenarios #{} :unexpected-scenarios #{}
   :required-store-observations required-store-observations
   :observer-premise :trusted-installed-fixtures
   :qualification :not-performed :authority :none :certificate :not-issued})

(defn compare! [samples]
  (when-not (map? samples)
    (throw (ex-info "Expected scenario-indexed recovery observations." {:error/type ::invalid-samples})))
  (let [binding (original)
        present (set (keys samples))
        matchers {:response-loss command/recovery-matches?
                  :restart restart-matches?
                  :conflicting-replay command/conflict-matches?
                  :revoked-recovery command/revoked-matches?}
        observed (into #{} (keep (fn [[id matches?]]
                                   (when (and (contains? samples id) (map? (samples id)) (matches? binding (samples id))) id))) matchers)]
    (assoc (required-report)
           :observed-scenarios observed
           :missing-scenarios (set/difference required-scenarios present)
           :mismatched-scenarios (set/difference (set/intersection required-scenarios present) observed)
           :unexpected-scenarios (set/difference present required-scenarios))))
