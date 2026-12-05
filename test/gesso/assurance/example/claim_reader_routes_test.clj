(ns gesso.assurance.example.claim-reader-routes-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.outbox.publication-manifest :as manifest]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.operation-acquisition-preflight :as joined]))

(deftest original-reader-routes-must-match-the-prepared-backbone
  (let [calls (atom 0)
        forbidden (fn [& _] (swap! calls inc) (throw (AssertionError. "Unexpected effect")))
        inputs {:executor forbidden :principal-fn forbidden :may-read? forbidden
                :may-claim? forbidden :csrf-for forbidden}
        prepare @#'authoring/prepare-backbone!
        good (boot/prepare-backbone! inputs)
        cases [[{:fragment-route "/fragments/foreign"} :fragment-route]
               [{:stream-route "/streams/foreign"} :stream-route]
               [{:fragment-route "/streams/request-list"
                 :stream-route "/fragments/request-list"} :fragment-route]]]
    (is (joined/operation-acquisition-assembly? (:backbone good)))
    (doseq [[changes requirement] cases]
      (let [candidate (atom nil)
            error (with-redefs [authoring/prepare-backbone!
                                (fn [opts]
                                  (let [prepared (prepare (merge opts changes))]
                                    (reset! candidate prepared)
                                    prepared))]
                    (fixture/error-data #(boot/prepare-backbone! inputs)))]
        ;; These are newly constructed, valid generic assemblies, not edited maps.
        (is (joined/operation-acquisition-assembly? (:backbone @candidate)))
        (is (= ::boot/invalid-boot (:error/type error)))
        (is (= :original-reader-route-mismatch (:reason error)))
        (is (= requirement (:requirement error)))))
    (doseq [mutate [#(assoc % :compiled nil)
                    #(update % :backbone dissoc :acquisition-assembly)]]
      (let [error (with-redefs [authoring/prepare-backbone! (comp mutate prepare)]
                    (fixture/error-data #(boot/prepare-backbone! inputs)))]
        (is (= ::boot/invalid-boot (:error/type error)))
        (is (= :original-reader-route-mismatch (:reason error)))
        (is (= :acquisition-assembly (:requirement error)))))
    (is (joined/operation-acquisition-assembly? (:backbone (boot/prepare-backbone! inputs))))
    (is (zero? @calls))))

(deftest original-reader-binding-must-match-the-prepared-backbone
  (let [calls (atom 0)
        forbidden (fn [& _] (swap! calls inc) (throw (AssertionError. "Unexpected effect")))
        inputs {:executor forbidden :principal-fn forbidden :may-read? forbidden
                :may-claim? forbidden :csrf-for forbidden}
        prepare @#'authoring/prepare-backbone!
        cases [[#(assoc-in % [:scopes :request-list :public?] true) :reader-scope]
               [#(assoc-in % [:scopes :request-list :topic] :example/foreign) :reader-scope]
               [#(assoc-in % [:scopes :request-list :id-key] :request/foreign-id) :reader-scope]
               [#(update % :graph dissoc :request-assignment) :reader-publications]
               [#(assoc-in % [:graph :request 0 :id-key] :request/foreign-id) :reader-publications]
               [#(assoc-in % [:graph :request 0 :when] (constantly false)) :reader-publications]
               [#(assoc-in % [:fragments :request-list :id-fn] (constantly "foreign")) :reader-target]
               [#(assoc-in % [:fragments :request-list :swap] :innerHTML) :reader-target]]]
    (doseq [[mutate requirement] cases]
      (let [candidate (atom nil)
            error (with-redefs [authoring/prepare-backbone!
                                (fn [opts]
                                  (let [prepared (prepare (update opts :live-declaration #(comp mutate %)))]
                                    (reset! candidate prepared)
                                    prepared))]
                    (fixture/error-data #(boot/prepare-backbone! inputs)))]
        (is (joined/operation-acquisition-assembly? (:backbone @candidate)) requirement)
        (is (= ::boot/invalid-boot (:error/type error)) requirement)
        (is (= :original-reader-route-mismatch (:reason error)) requirement)
        (is (= requirement (:requirement error)))))
    (is (joined/operation-acquisition-assembly? (:backbone (boot/prepare-backbone! inputs))))
    (is (zero? @calls))))

(deftest original-reader-label-binds-durable-publication-vocabulary
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom 0)
           forbidden (fn [& _] (swap! calls inc) (throw (AssertionError. "Unexpected effect")))
           inputs {:executor forbidden :principal-fn forbidden :may-read? forbidden
                   :may-claim? forbidden :csrf-for forbidden}
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                  (fn [opts] (reset! supplied opts) (prepare opts))]
                      (boot/prepare-backbone! inputs))
           generic (prepare (update @supplied :live-declaration
                                    #(comp (fn [live]
                                             (assoc-in live [:scopes :request-list :label] "foreign label")) %)))
           candidate (merge original generic)
           artifact (fixture/child-path dir "claim.js")
           options (assoc inputs :artifact-path artifact)
           subjects (get-in original [:publication :subject-keys])
           samples (atom 0)]
       (fixture/record-artifact! (:backbone original) artifact)
       (is (joined/operation-acquisition-assembly? (:backbone generic)))
       (is (application/application-assembly?
            (authoring/require-authored-application! :example/two-helper-claim generic options)))
       ;; The label is part of the actual retained manifest, not merely
       ;; descriptive metadata. Generic custom labels remain supported.
       (is (not= (manifest/descriptor (:compiled original) subjects)
                 (manifest/descriptor (:compiled generic) subjects)))
       (is (= "foreign label" (get-in generic [:compiled :scopes :request-list :label])))
       (doseq [error [(with-redefs [authoring/prepare-backbone! (constantly generic)]
                        (fixture/error-data #(boot/prepare-backbone! inputs)))
                      (with-redefs [boot/prepare-backbone! (constantly candidate)]
                        (fixture/error-data #(boot/prepare!
                                              (assoc options :render-surfaces
                                                     (fn [_] (swap! samples inc) {})))))]]
         (is (= ::boot/invalid-boot (:error/type error)))
         (is (= :original-reader-route-mismatch (:reason error)))
         (is (= :reader-scope (:requirement error))))
       (is (zero? @samples))
       (is (application/application-assembly? (:assembly (boot/prepare! options))))
       (is (zero? @calls))))))
