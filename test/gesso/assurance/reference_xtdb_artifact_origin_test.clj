(ns gesso.assurance.reference-xtdb-artifact-origin-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-xtdb-artifact-origin :as origin]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.reference-xtdb-provider-contract :as contract]
            [gesso.assurance.reference-mapped-outcome :as outcome]
            [gesso.model.inductive-plan :as induction]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [xtdb.api :as xt]))

(deftest selected-local-artifact-origin-and-open-contract
  (let [source (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
        admission (induction/build-inductive-mapped-admission! source)
        description (induction/describe-mapped-admission admission)
        declarations (claim/outcome-declarations)
        cases (:cases (outcome/derive-cases! source declarations))
        report (origin/derive! admission source declarations (:catalog-fingerprint description) cases)]
    (is (= :open-contract-with-selected-artifact-origins (:status report)) (pr-str (dissoc report :contract)))
    (is (= (:artifacts contract/reviewed-provider)
           (into {} (map (fn [[id row]] [id (:sha256 row)])) (:artifacts report))))
    (is (= 8 (count (:open-premise-fingerprints report))))
    (is (every? #(= :open (:discharge-state %)) (vals (get-in report [:contract :premises]))))
    (is (= :not-established (:provider-correspondence report) (:loaded-provider-identity report)))
    (is (= :not-performed (:proof-discharge report) (:premise-acceptance report)))
    (is (contains? (:unverified report) :generated-clojure-function-bytecode))
    (is (= :not-established (:status (origin/derive! (Object.) source declarations (:catalog-fingerprint description) cases))))))

(deftest origin-rejects-replaced-boundaries-and-inconsistent-markers
  (let [reason (fn [f] (try (f) (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))
        url (first (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) "xtdb/api.clj")))
        f (#'origin/unique-resource! [url])]
    (is (= :ambiguous-provider-resource (reason #(#'origin/unique-resource! []))))
    (is (= :ambiguous-provider-resource (reason #(#'origin/unique-resource! [url url]))))
    (is (= :split-provider-artifact-origin (reason #(#'origin/check-artifact! "foreign" [f (java.io.File. "other.jar")]))))
    (is (= :provider-artifact-digest-mismatch (reason #(#'origin/check-artifact! "foreign" [f]))))
    (with-redefs [xt/execute-tx (constantly nil)]
      (is (= :provider-origin-boundary-replaced (:reason (origin/observe!)))))
    (with-redefs [origin/observe! (constantly {:status :matched-selected-local-artifact-origins})]
      (is (= :provider-origin-boundary-replaced (:reason (origin/derive! nil nil nil nil nil)))))
    (with-redefs [contract/derive! (constantly {})]
      (is (= :provider-origin-boundary-replaced (:reason (origin/observe!)))))))

(deftest operational-xtdb-pins-match-local-221-artifacts
  (let [binding {:run-fingerprint "selected-provider-cut"}
        host (providers/expected-report binding :host)
        aleph (providers/expected-report binding :aleph)
        ids [:xtdb-api :xtdb-core :xtdb-aws]
        reason (fn [f] (try (f) (catch clojure.lang.ExceptionInfo e (ex-data e))))]
    (doseq [id ids]
      (is (= "2.2.1" (get-in host [:artifacts id 0])))
      (is (= (get-in host [:artifacts id]) (get-in aleph [:artifacts id])))
      ;; Exercise the same artifact check as the actual host observer.
      (is (nil? (#'providers/check-artifact! id)))
      (doseq [[index replacement] [[0 "2.2.0-beta1"] [2 "foreign"]]]
        (is (not (providers/matches? binding :host
                                     (assoc-in host [:artifacts id index] replacement))))
        (is (not (providers/matches? binding :aleph
                                     (assoc-in aleph [:artifacts id index] replacement))))))
    (is (= (:artifacts contract/reviewed-provider)
           {"com.xtdb/xtdb-api" (get-in host [:artifacts :xtdb-api 2])
            "com.xtdb/xtdb-core" (get-in host [:artifacts :xtdb-core 2])}))
    (is (providers/matches? binding :host host))
    (is (providers/matches? binding :aleph aleph))
    (is (not (providers/matches? (assoc binding :run-fingerprint "foreign") :host host)))
    (with-redefs-fn {#'providers/pins (assoc-in @#'providers/pins [:xtdb-core 2] "foreign")}
      #(is (= {:reason :artifact-mismatch :provider :xtdb-core}
              (reason (fn [] (#'providers/check-artifact! :xtdb-core))))))
    ;; The temporary source adapter is not the reviewed Biff XTDB JAR.
    ;; The full host lane must fail rather than grant a replacement identity.
    (is (= ["2.0.0" "com/biffweb/xtdb.clj"
            "2e494a62b6a32787a07522e72058286cec0960050e6dc545157fa6e8c59b3c53"]
           (get-in host [:artifacts :biff-xtdb])))
    (is (= {:reason :nonjar-resource :resource "com/biffweb/xtdb.clj"}
           (reason (fn [] (#'providers/check-artifact! :biff-xtdb)))))
    (is (= {:reason :nonjar-resource :resource "com/biffweb/xtdb.clj"}
           (reason (fn [] (providers/observe! binding :host)))))))
