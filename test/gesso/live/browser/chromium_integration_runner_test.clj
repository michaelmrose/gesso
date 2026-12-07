(ns gesso.live.browser.chromium-integration-runner-test
  (:require [clojure.string :as str]
            [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.chromium-integration :as integration]
            [gesso.live.browser.readiness :as readiness]))

(deftest failed-scenario-reports-progress-without-emitting-evidence
  (let [scenario #'integration/repeated-chromium-launches-survive-prior-root-cleanup-test
        summary {:type :summary :test 1 :pass 0 :fail 1 :error 0}
        events (atom [])
        emitted (atom [])
        failure (atom nil)
        output (with-out-str
                 (binding [t/report #(swap! events conj %)]
                   (with-redefs [readiness/preflight! (constantly {:status :environment-ready})
                                 build/artifact-descriptor (constantly :fixture-runtime)
                                 observation/emit! (fn [& args] (swap! emitted conj args))
                                 t/run-tests (fn [& _]
                                               (t/report {:type :begin-test-var :var scenario})
                                               (t/report {:type :fail :message "fixture failure"})
                                               (t/report {:type :end-test-var :var scenario})
                                               summary)]
                     (try (integration/-main)
                          (catch clojure.lang.ExceptionInfo e
                            (reset! failure (ex-data e)))))))]
    (is (= ["Chromium scenario BEGIN :repeated-chromium-launches-survive-prior-root-cleanup-test"
            "Chromium scenario END :repeated-chromium-launches-survive-prior-root-cleanup-test"]
           (str/split-lines output)))
    (is (= [:begin-test-var :fail :end-test-var] (mapv :type @events)))
    (is (= :real-browser-tests-failed (:error/kind @failure)))
    (is (= summary (:summary @failure)))
    (is (empty? @emitted))))
