(ns gesso.assurance.example.claim-static-check
  "Opt-in checks of actual Claim declarations and alternative constructor."
  (:require [clojure.test :as test]
            [gesso.assurance.example.claim-static-control-fixture :as fixture]
            [gesso.assurance.example.claim-static-observation :as static]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.typed-admission-boundary-check :as shared]
            [typed.clojure]))

(defn observe! []
  (let [cases (static/cases!)
        checker (requiring-resolve 'typed.clj.checker/check-form-info)
        check (fn [form]
                (let [{:keys [ex type-errors]} (checker form :check-config {:max-processors 1 :check-form-eval :never})]
                  (when ex (throw (ex-info "Claim checker exception" {:form form} ex)))
                  (mapv :type-error type-errors)))
        results (mapv (fn [{:keys [id ns annotation positive negative]}]
                        (when (= positive negative)
                          (throw (ex-info "Claim mutation did not change source" {:id id})))
                        (binding [*ns* (the-ns ns)]
                          (when annotation (eval annotation))
                          {:id id :positive (check positive) :negative (check negative)})) cases)
        source (requirements/describe! (model/model-source))
        facts {:source-fingerprint (:source-fingerprint source)
               :cases (static/descriptor cases) :results results}]
    (when-not (static/matches? source facts)
      (throw (ex-info "Claim static controls did not match" {:results results})))
    (doseq [[id outcome] (map vector static/control-ids [:accepted :refused])]
      (controls/emit! :claim-job/static id :boundary/static-checker outcome facts))
    facts))

(test/deftest actual-source-controls
  (fixture/verify-static-controls! (observe!)))

(defn -main [& _]
  (shared/-main)
  (let [{:keys [fail error test]} (test/run-tests 'gesso.assurance.example.claim-static-check)]
    (when-not (and (= 1 test) (zero? fail) (zero? error))
      (throw (ex-info "Claim static qualification failed" {:fail fail :error error :test test})))))
