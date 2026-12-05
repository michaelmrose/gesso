(ns gesso.assurance.example.claim-deployment-binding-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as claim]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.application-authoring :as authoring]
            [gesso.live.application-preflight :as application]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.operation-acquisition-preflight :as joined]))

(deftest selected-claim-retains-original-deployment-execution-callbacks
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           renders (atom 0)
           effect (fn [& _] (swap! calls conj :executed))
           foreign (fn [& _] (swap! calls conj :foreign) fixture/trusted-principal)
           inputs {:executor effect :principal-fn (constantly fixture/trusted-principal)
                   :may-read? (constantly true) :may-claim? (constantly true)
                   :csrf-for (constantly "token")}
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                   (fn [opts] (reset! supplied opts) (prepare opts))]
                      (claim/prepare-backbone! inputs))
           artifact (fixture/child-path dir "claim.js")
           options (assoc inputs :artifact-path artifact)]
       (fixture/record-artifact! (:backbone original) artifact)
       (doseq [[alter requirement]
               [[#(assoc % :principal-fn foreign) :principal]
                [#(assoc-in % [:operation-options :request/claim :execute!] foreign) :executor]]]
         (let [candidate (prepare (alter @supplied))]
           (is (joined/operation-acquisition-assembly? (:backbone candidate)) requirement)
           (is (application/application-assembly?
                (authoring/require-authored-application! requirements/application-id candidate options)) requirement)
           ;; Neither a changed shared constructor nor a returned sibling
           ;; backbone can replace the selected deployment's original callbacks.
           (doseq [error [(with-redefs [authoring/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(claim/prepare-backbone! inputs)))
                          (with-redefs [claim/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(claim/prepare! options)))
                          (with-redefs [claim/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(claim/prepare!
                                                  (assoc options :render-surfaces
                                                         (fn [_] (swap! renders inc) {})))))]]
             (is (= ::claim/invalid-boot (:error/type error)) requirement)
             (is (= :deployment-callback-mismatch (:reason error)) requirement)
             (is (= requirement (:requirement error))))))
       (is (zero? @renders))
       (is (application/application-assembly? (:assembly (claim/prepare! options))))
       (is (empty? @calls))))))
