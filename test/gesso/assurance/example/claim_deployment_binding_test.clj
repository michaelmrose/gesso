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

(deftest selected-claim-retains-original-reader-callbacks
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           renders (atom 0)
           foreign (fn [& _] (swap! calls conj :foreign) true)
           forbidden (fn [& _] (swap! calls conj :deployment) true)
           inputs {:executor forbidden :principal-fn forbidden
                   :may-read? forbidden :may-claim? forbidden :csrf-for forbidden}
           prepare authoring/prepare-backbone!
           supplied (atom nil)
           original (with-redefs [authoring/prepare-backbone!
                                   (fn [opts] (reset! supplied opts) (prepare opts))]
                      (claim/prepare-backbone! inputs))
           artifact (fixture/child-path dir "claim-reader.js")
           options (assoc inputs :artifact-path artifact)]
       (fixture/record-artifact! (:backbone original) artifact)
       (doseq [[path requirement]
               [[[:scopes :request-list :authorized?] :reader-authorization]
                [[:fragments :request-list :query] :reader-query]
                [[:fragments :request-list :render] :reader-render]
                [[:fragments :request-list :id-fn] :reader-target-function]
                [[:response] :reader-response]]]
         (let [replacement (if (= requirement :reader-target-function)
                             (constantly "request-list-l1") foreign)
               candidate (prepare (update @supplied :live-declaration
                                          (fn [declare-live]
                                            #(assoc-in (declare-live %) path replacement))))]
           (is (joined/operation-acquisition-assembly? (:backbone candidate)) requirement)
           (is (application/application-assembly?
                (authoring/require-authored-application! requirements/application-id candidate options)) requirement)
           (doseq [error [(with-redefs [authoring/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(claim/prepare-backbone! inputs)))
                          (with-redefs [claim/prepare-backbone! (constantly candidate)]
                            (fixture/error-data #(claim/prepare!
                                                  (assoc options :render-surfaces
                                                         (fn [_] (swap! renders inc) {})))))]]
             (is (= ::claim/invalid-boot (:error/type error)) requirement)
             (is (= :deployment-callback-mismatch (:reason error)) requirement)
             (is (= requirement (:requirement error)) requirement))))
       ;; A genuinely prepared sibling using different original policy inputs
       ;; must not be accepted merely because its reader functions are legitimate.
       (doseq [[k requirement] [[:may-read? :reader-authorization]
                                [:may-claim? :reader-query]
                                [:csrf-for :reader-query]]]
         (let [candidate (claim/prepare-backbone! (assoc inputs k foreign))
               error (with-redefs [claim/prepare-backbone! (constantly candidate)]
                       (fixture/error-data #(claim/prepare! options)))]
           (is (= ::claim/invalid-boot (:error/type error)) requirement)
           (is (= :deployment-callback-mismatch (:reason error)) requirement)
           (is (= requirement (:requirement error)) requirement)))
       (is (zero? @renders))
       (is (application/application-assembly? (:assembly (claim/prepare! options))))
       (is (empty? @calls))))))

(deftest selected-claim-retains-source-data-consumed-by-owner
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           renders (atom 0)
           forbidden (fn [& _] (swap! calls conj :deployment) true)
           inputs {:executor forbidden :principal-fn forbidden
                   :may-read? forbidden :may-claim? forbidden :csrf-for forbidden}
           original (claim/prepare-backbone! inputs)
           artifact (fixture/child-path dir "claim-source.js")
           options (assoc inputs :artifact-path artifact)]
       (fixture/record-artifact! (:backbone original) artifact)
       (doseq [[path replacement requirement]
               [[[:source :outcome-declarations] {} :source]
                [[:original :requirements :claim/reader :page] "/foreign-page" :original]
                [[:original :source-fingerprint] "foreign-fingerprint" :original]
                [[:publication :subject-keys] {} :publication]]]
         (let [candidate (assoc-in original path replacement)]
           (is (not= original candidate) path)
           (is (identical? (:backbone original) (:backbone candidate)) path)
           (is (application/application-assembly?
                (authoring/require-authored-application! requirements/application-id candidate options)) path)
           (let [error (with-redefs [claim/prepare-backbone! (constantly candidate)]
                         (fixture/error-data #(claim/prepare!
                                               (assoc options :render-surfaces
                                                      (fn [_] (swap! renders inc) {})))))]
             (is (= ::claim/invalid-boot (:error/type error)) path)
             (is (= :prepared-source-mismatch (:reason error)) path)
             (is (= requirement (:requirement error)) path))
           ;; Candidate reporting must not consume altered source data, even
           ;; before the later mapped admission and artifact checks.
           (let [error (with-redefs [claim/prepare-backbone! (constantly candidate)]
                         (fixture/error-data #(claim/prepare-candidate! options)))]
             (is (= ::claim/invalid-boot (:error/type error)) path)
             (is (= :prepared-source-mismatch (:reason error)) path)
             (is (= requirement (:requirement error)) path)
             (is (= :candidate/original-source (:candidate-requirement error)) path)
             (is (= :not-examined (get-in error [:candidate-report :requirements :candidate/current-induction])) path)
             (is (not (contains? (:candidate-report error) :source-fingerprint)) path))))
       (is (zero? @renders))
       (is (application/application-assembly? (:assembly (claim/prepare! options))))
       (is (empty? @calls))))))
