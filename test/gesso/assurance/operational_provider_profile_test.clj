(ns gesso.assurance.operational-provider-profile-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-provider-profile :as providers]))

(deftest reviewed-biff-pins-match-local-207-artifacts
  (let [binding {:run-fingerprint "selected-biff-provider-cut"}
        old-digests {:biff-core "bfa22528eb0820943f99fad6510aa79afd613ed3fe8e2378f6fb07d6ab0d178c"
                     :biff-fx "0478c3e077fe1aacb74b550b5671604b114e6f27f8c8a66dac82b19ebc9317d8"
                     :biff-graph "6de3630e2d97adcb8add8374213f29197ead2f87d658952673498524c92c6b3a"}
        host (providers/expected-report binding :host)
        aleph (providers/expected-report binding :aleph)]
    (doseq [[id old-digest] old-digests]
      (is (= "2.0.7" (get-in host [:artifacts id 0])))
      (is (= (get-in host [:artifacts id]) (get-in aleph [:artifacts id])))
      (is (nil? (#'providers/check-artifact! id)))
      (doseq [[index replacement] [[0 "2.0.2"] [2 old-digest]]]
        (is (not (providers/matches? binding :host
                                     (assoc-in host [:artifacts id index] replacement))))
        (is (not (providers/matches? binding :aleph
                                     (assoc-in aleph [:artifacts id index] replacement)))))
      (with-redefs-fn {#'providers/pins (assoc-in @#'providers/pins [id 2] old-digest)}
        #(is (= {:reason :artifact-mismatch :provider id}
                (try
                  (#'providers/check-artifact! id)
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
    (is (providers/matches? binding :host host))
    (is (providers/matches? binding :aleph aleph))
    (is (not (providers/matches? (assoc binding :run-fingerprint "foreign") :host host)))))

(deftest upgraded-host-origins-retain-the-vendored-adapter-refusal
  (let [binding {:run-fingerprint "selected-provider-cut"}
        host (providers/expected-report binding :host)
        reason (fn [f] (try (f) (catch clojure.lang.ExceptionInfo e (ex-data e))))
        refusal {:reason :nonjar-resource :resource "com/biffweb/xtdb.clj"}]
    ;; Verify each other selected artifact rather than relying on the order
    ;; in which the aggregate observer encounters a refused provider.
    (doseq [id (disj (set (keys (:artifacts host))) :biff-xtdb)]
      (is (nil? (#'providers/check-artifact! id)) (str id)))
    (is (= refusal (reason (fn [] (#'providers/check-artifact! :biff-xtdb)))))
    ;; The exact previously failing assertion from the original heavy
    ;; XTDB origin suite. Keep that suite intact; this smaller regression
    ;; isolates the origin boundary without constructing its Claim fixture.
    (is (= refusal (reason (fn [] (providers/observe! binding :host)))))))
