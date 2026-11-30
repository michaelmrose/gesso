(ns gesso.assurance.example.claim-view
  "The selected Claim affordance, derived from the public application source.
   The caller supplies a server-authorized view and its observed read basis;
   rendering is not authority to execute a command."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.ui :as ui]))

(defn claim-control
  "Return the declared optimistic HTMX control only for an eligible open
   view with a CSRF token. ctx carries the prepared operation capabilities.
   The request gate must independently authorize the resulting submission."
  [model ctx {:keys [may-claim? open? basis csrf]}]
  (when (and (true? may-claim?) (true? open?)
             (string? csrf) (not (str/blank? csrf)))
    (let [r (:requirements (requirements/describe! model))
          {:keys [id operation arguments target-id]} (:claim/browser-control r)
          {:keys [method path transport] route-operation :operation} (:claim/route r)]
      (when-not (and (= :post method) (= :htmx transport)
                     (= operation (:claim/operation r))
                     (or (nil? route-operation) (= operation route-operation)))
        (throw (ex-info "Claim control does not match its declared operation and reader."
                        {:error/type ::invalid-control :operation operation})))
      (let [declared (get-in r [:claim/reader :target-id])]
        (when-not (= declared target-id)
          (throw (ex-info (str "Claim must update " (pr-str declared)
                               ", not " (pr-str target-id)
                               ". Correct the Claim control target to match its reader.")
                          {:error/type ::invalid-control :reason :wrong-target
                           :operation (:claim/operation r)
                           :declared-target declared :observed-target target-id
                           :source-path [:control :target-id]
                           :refusing-boundary :boundary/claim-view}))))
      (ui/post-button ctx
                      {:to path :label "Claim" :swap "none" :choreo/op operation
                       :optimistic-binding {:arguments arguments :observed-basis basis
                                            :target-id target-id}
                       :button-attrs {:id id
                                      :hx-headers (json/write-str {"x-gesso-proving-csrf" csrf})}}))))
