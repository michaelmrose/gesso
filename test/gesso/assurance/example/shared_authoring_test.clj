(ns gesso.assurance.example.shared-authoring-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.model :as model]))

(deftest both-original-applications-use-the-same-authoring-entry
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           execute (fn [_] (swap! calls conj :executed))
           c-input {:executor execute :principal-fn (constantly fixture/trusted-principal)
                    :may-read? #(= :claim (:policy %)) :may-claim? (constantly false)
                    :csrf-for (constantly "claim-token")}
           r-input {:executors {:slot/reserve execute :slot/release execute}
                    :principal-fn (constantly fixture/trusted-principal)
                    :authorized? (fn [ctx id] (and (= :reservation (:policy ctx)) (= "s1" id)))
                    :query (fn [_ id] {:id id}) :render (fn [{:keys [id]}] [:section {:id id}])}
           c (claim/prepare-backbone! c-input)
           r (reservation/prepare-backbone! r-input)
           c-path (fixture/child-path dir "claim.js")
           r-path (fixture/child-path dir "reservation.js")]
       (fixture/record-artifact! (:backbone c) c-path)
       (fixture/record-artifact! (:backbone r) r-path)
       (let [c (claim/prepare! (assoc c-input :artifact-path c-path))
             r (reservation/prepare! (assoc r-input :artifact-path r-path))]
         (doseq [[app id ops] [[c requirements/application-id #{:request/claim}]
                               [r reservation/application-id #{:slot/reserve :slot/release}]]]
           (is (application/application-assembly? (:assembly app)))
           (is (= id (get-in app [:assembly :name]) (get-in app [:original :application-id])))
           (is (= ops (set (keys (get-in app [:prepared-server :operations])))))
           (is (= :none (get-in app [:original :authority])))
           (is (= :not-issued (get-in app [:original :certificate]))))
         (is (not= (get-in c [:original :source-fingerprint]) (get-in r [:original :source-fingerprint])))
         (is (= "request-list-l1" (model/fragment-dom-id (:compiled c) :request-list "l1")))
         (is (= "reservation-slot-s1" (model/fragment-dom-id (:compiled r) :reservation-slot "s1")))
         (is (true? (model/authorized-for-scope? (:compiled c) {:policy :claim} :request-list "l1")))
         (is (false? (model/authorized-for-scope? (:compiled c) {:policy :reservation} :request-list "l1")))
         (is (true? (model/authorized-for-scope? (:compiled r) {:policy :reservation} :reservation-slot "s1")))
         (is (false? (model/authorized-for-scope? (:compiled r) {:policy :claim} :reservation-slot "s1")))
         (is (thrown? clojure.lang.ExceptionInfo (claim/prepare! (assoc c-input :artifact-path r-path))))
         (is (thrown? clojure.lang.ExceptionInfo (reservation/prepare! (assoc r-input :artifact-path c-path))))
         (is (empty? @calls)))))))

(deftest shared-entry-rejects-incomplete-inventory-before-callbacks
  (let [calls (atom 0)
        bad {:name :example/omission :operation-ids #{:slot/reserve :slot/release}
             :browser-declaration {:required-plan-keys #{:slot/reserve} :plans {:slot/reserve {}}}
             :operation-options {:slot/reserve {:operation :slot/reserve}}
             :routes {:slot/reserve {}} :principal-fn identity
             :live-declaration (fn [_] (swap! calls inc))}]
    (is (= ::authoring/invalid-inventory (:error/type (fixture/error-data #(authoring/prepare-backbone! bad)))))
    (is (zero? @calls))))
