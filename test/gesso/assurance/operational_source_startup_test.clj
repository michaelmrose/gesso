(ns gesso.assurance.operational-source-startup-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.original-rule-requirements :as original-rules]
            [gesso.assurance.operational-source-inventory :as inventory]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.rule-use-sites :as use-sites]
            [gesso.live.outbox.host :as host]))

(deftest ordinary-start-refuses-a-source-complete-looking-but-incomplete-catalog
  (let [original (model/model-source)
        alternative :fixture.claim.helper-1/replay-rejected
        requirement-id [requirements/application-id :abstract-operation alternative]
        smaller-catalog (-> (:catalog original)
                            (update :declared-operation-ids disj alternative)
                            (update :operations #(filterv (fn [entry] (not= alternative (:id entry))) %)))
        smaller-publications (dissoc (:publication-derivations original) alternative)
        reduced (use-sites/describe-operation-set! smaller-catalog)
        required (inventory/describe!)
        fingerprint (:source-fingerprint (requirements/describe! original))
        start! boot/start!
        refused (atom 0)
        admitted (atom [])]
    (is (= "gesso.assurance.example.claim-model/catalog" (get-in required [:source-owners requirement-id])))
    (is (contains? (:entries required) requirement-id))
    ;; The reduced catalog is internally consistent and passes the ordinary
    ;; structural operation-set checker; it is not the required application.
    (is (= (disj (get-in original [:catalog :declared-operation-ids]) alternative)
           (set (keys (:frames reduced)))))
    (is (not (contains? (:sites reduced) [:guards alternative])))
    (with-redefs [boot/start!
                  (fn [options]
                    (let [host-starts (atom 0)
                          executions (atom 0)
                          result (with-redefs [model/catalog (constantly smaller-catalog)
                                               model/publication-derivations (constantly smaller-publications)
                                               host/start! (fn [& _]
                                                             (swap! host-starts inc)
                                                             (throw (ex-info "Unexpected host startup" {})))]
                                   (is (= (assoc original :catalog smaller-catalog
                                                          :publication-derivations smaller-publications)
                                          (model/model-source)))
                                   (try (start! (assoc options :executor (fn [& _] (swap! executions inc))))
                                        (catch clojure.lang.ExceptionInfo e e)))]
                      (when (map? result) (boot/stop! result))
                      (is (instance? clojure.lang.ExceptionInfo result))
                      (let [error (ex-data result)]
                        (is (= ::original-rules/rule-use-site-mismatch (:error/type error)))
                        (is (= #{[:guards alternative]} (:missing-use-sites error)))
                        (is (= :candidate/original-source (:candidate-requirement error)))
                        (is (= :blocked (get-in error [:candidate-report :status])))
                        (is (= :blocked (get-in error [:candidate-report :requirements :candidate/original-source])))
                        (is (= :not-examined (get-in error [:candidate-report :requirements :candidate/current-induction]))))
                      (is (= 0 @host-starts @executions))
                      (swap! refused inc)
                      (is (= original (model/model-source)))
                      ;; The normal startup fixture supplies the original
                      ;; deployment inputs and checks real HTTP and XTDB.
                      (let [running (start! options)]
                        (swap! admitted conj (get-in running [:installation :source-fingerprint]))
                        running)))]
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))
    (is (= 2 @refused))
    (is (= [fingerprint] @admitted))
    (is (= required (inventory/describe!)))))
