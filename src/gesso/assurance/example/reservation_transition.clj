(ns gesso.assurance.example.reservation-transition
  "Source-bound abstract Reservation transition screening. No physical
   executor, runtime authorization, or proof authority is issued."
  (:require [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.proof.operation-interface :as interface]
            [gesso.assurance.proof.transition :as abstract]
            [gesso.assurance.proof.independent-transition-semantics :as independent]
            [gesso.assurance.transition :as construction]))

(defn require-transition!
  "Require the current structural source closure and a matching typed witness
   for the selected original Reservation operation. The pre/post maps are
   caller observations, not authenticated database state."
  [graph closure operation before inputs after]
  (let [{:keys [catalog application-id source-fingerprint]} (reservation/describe!)
        interfaces (interface/derive-operation-interfaces! catalog graph closure)
        contract (get-in interfaces [:interfaces operation])
        source (:construction (first (filter #(= operation (:id %)) (:operations catalog))))]
    (when-not (and contract source)
      (throw (ex-info "Operation is outside the Reservation catalog."
                      {:error/type ::unknown-operation :operation operation})))
    (let [built (construction/build-guarded-replacement! source)
          transition (:transition built)
          observed (abstract/require-original-observation!
                    (:subject-fingerprint built) (:transition-fingerprint built)
                    before inputs after
                    (abstract/observe-transition! transition before inputs after))
          other (independent/require-original-observation!
                 transition before inputs after
                 (independent/observe-transition! transition before inputs after))
          checks [:guard-holds? :assignments-hold? :frame-holds? :matches?]]
      (when-not (and (= (:transition-fingerprint contract)
                       (:transition-fingerprint built) (:transition-fingerprint observed))
                     (= (:subject-fingerprint contract)
                        (:subject-fingerprint built) (:subject-fingerprint observed))
                     (= (select-keys observed checks) (select-keys other checks))
                     (true? (:matches? observed)))
        (throw (ex-info "Reservation witness does not match the original typed transition."
                        {:error/type ::transition-mismatch :operation operation
                         :observed (select-keys observed checks)
                         :independent (select-keys other checks)})))
      {:application-id application-id :application-fingerprint source-fingerprint
       :operation operation :contract contract :observation observed
       :status :matched-abstract-transition :authority :none
       :certificate :not-issued :admission :not-admitted})))
