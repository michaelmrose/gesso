(ns gesso.assurance.evidence-marker-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.operational-job-observation :as operational]))

(defn- read-marker [prefix output]
  (let [lines (str/split-lines output)]
    (when (and (= 1 (count lines)) (str/starts-with? (first lines) prefix))
      (try (edn/read-string (subs (first lines) (count prefix)))
           (catch Exception _ ::invalid-edn)))))

(deftest evidence-markers-preserve-wire-data-under-print-bindings
  (let [binding {:run-id "run\nwith newline"
                 :operational-job-fingerprint "fingerprint"}
        job-id :operational-job/claim-browser
        context {:binding binding :job-id job-id}
        control-job :claim-job/browser-matrix
        control-context (assoc context :job-id control-job)
        facts (with-meta {:message "quoted \"text\"\nnext line"} {:diagnostic true})
        reports {:claim/browser facts}
        control-id :claim-control/strict-browser-settlement
        boundary :boundary/browser-adoption
        expected-control (controls/observation control-context control-job control-id boundary :accepted facts)
        expected-operational (operational/observation context job-id reports)
        emit-control #(with-out-str (controls/emit! control-job control-id boundary :accepted facts))
        emit-operational #(with-out-str (operational/emit! job-id reports))]
    (is (some? expected-control))
    (is (some? expected-operational))
    (with-redefs [controls/current-context (constantly control-context)
                  operational/current-context (constantly context)]
      (let [control-wire (emit-control)
            operational-wire (emit-operational)]
        (is (= expected-control (read-marker controls/marker-prefix control-wire)))
        (is (= expected-operational (read-marker operational/marker-prefix operational-wire)))
        (doseq [settings [{#'*print-length* 0}
                          {#'*print-level* 1}
                          {#'*print-readably* false}
                          {#'*print-dup* true}
                          {#'*print-meta* true}
                          {#'*print-namespace-maps* false}]]
          (let [c (with-bindings settings (emit-control))
                o (with-bindings settings (emit-operational))]
            (is (= control-wire c))
            (is (= operational-wire o))
            (is (= expected-control (read-marker controls/marker-prefix c)))
            (is (= expected-operational (read-marker operational/marker-prefix o)))))))
    (with-redefs [controls/current-context (constantly nil)
                  operational/current-context (constantly nil)]
      (is (= "" (emit-control)))
      (is (= "" (emit-operational))))
    (with-redefs [controls/current-context (constantly (assoc control-context :job-id :wrong/job))
                  operational/current-context (constantly (assoc context :job-id :wrong/job))]
      (is (= "" (emit-control)))
      (is (= "" (emit-operational))))))
