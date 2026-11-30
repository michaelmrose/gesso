(ns gesso.assurance.example.shared-admission-boundary-test
  "Exercise the same source-bound admission/graph/interface consumers checked
   by the opt-in Typed Clojure gate, with both original application catalogs.
   Same-class crossed handles require runtime identity checks, not typing."
  (:require [clojure.test :refer [deftest is testing]]
            [gesso.assurance.admission :as admission]
            [gesso.assurance.example.claim-model :as claim]
            [gesso.assurance.example.single-node-proving :as reservation]
            [gesso.assurance.proof.application-dependency :as application]
            [gesso.assurance.proof.operation-interface :as interface]))

(defn- prepare [catalog]
  (let [graph (application/build-application-dependency-graph! catalog)
        closure (application/check-application-dependencies! catalog graph)]
    {:catalog catalog :graph graph :closure closure
     :interfaces (interface/derive-operation-interfaces! catalog graph closure)}))

(defn- operation-node [graph operation]
  (let [matches (filter #(and (= :declared-abstract-operation (get-in % [:subject :interface :role]))
                              (= operation (get-in % [:subject :interface :operation-id])))
                        (:nodes graph))]
    (when-not (= 1 (count matches))
      (throw (ex-info "Expected original operation source node" {:operation operation})))
    (first matches)))

(defn- cross-handle [graph node handle]
  (update graph :nodes
          (fn [nodes]
            (mapv #(if (= (:id node) (:id %)) (assoc % :subject-handle handle) %) nodes))))

(defn- rejection [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- assert-current! [{:keys [catalog graph closure interfaces]}]
  (is (identical? closure (application/require-current-application-dependencies! closure catalog graph)))
  (is (= interfaces (interface/require-current-operation-interfaces! interfaces catalog graph closure)))
  (is (= (:declared-operation-ids catalog) (set (keys (:interfaces interfaces)))))
  (is (= :none (:authority interfaces)))
  (is (= :not-issued (:certificate interfaces))))

(deftest crossed-live-operation-handles-reject-in-the-shared-entry
  (let [c (prepare (claim/catalog))
        r (prepare (reservation/reservation-catalog))
        claim-node (operation-node (:graph c) (claim/alternative-id "helper-1" :accept))
        release-node (operation-node (:graph r) :slot/release)
        reserve-node (operation-node (:graph r) :slot/reserve)]
    (doseq [app [c r]] (assert-current! app))
    (doseq [[label app target foreign]
            [[:claim-to-release r release-node claim-node]
             [:release-to-claim c claim-node release-node]
             [:reserve-to-release r release-node reserve-node]]]
      (testing (name label)
        (let [{:keys [catalog graph closure interfaces]} app
              handle (:subject-handle foreign)
              crossed (cross-handle graph target handle)]
          ;; The foreign handle is genuine, registered and the same nominal
          ;; type. Only the identity binding differs; all graph content and
          ;; source/edge coordinates remain unchanged.
          (is (admission/admitted? handle))
          (is (= (class (:subject-handle target)) (class handle)))
          (is (identical? handle (admission/require-admitted-subject! handle (:subject foreign))))
          (is (not= graph crossed))
          (is (= (mapv #(dissoc % :subject-handle) (:nodes graph))
                 (mapv #(dissoc % :subject-handle) (:nodes crossed))))
          (doseq [attempt [#(admission/require-admitted-subject! handle (:subject target))
                           #(application/check-application-dependencies! catalog crossed)
                           #(application/require-current-application-dependencies! closure catalog crossed)
                           #(interface/derive-operation-interfaces! catalog crossed closure)
                           #(interface/require-current-operation-interfaces! interfaces catalog crossed closure)]]
            (is (= {:error/type :gesso.assurance.admission/invalid-admission :reason :wrong-subject}
                   (select-keys (rejection attempt) [:error/type :reason]))))
          (assert-current! app))))))
