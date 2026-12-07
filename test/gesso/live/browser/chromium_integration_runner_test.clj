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
    (let [lines (str/split-lines output)
          timings (mapv #(some-> (re-find #" elapsed-ms=(\d+)$" %) second parse-long) lines)]
      (is (= ["Chromium readiness BEGIN"
              "Chromium readiness END"
              "Chromium scenario BEGIN :repeated-chromium-launches-survive-prior-root-cleanup-test"
              "Chromium scenario END :repeated-chromium-launches-survive-prior-root-cleanup-test"]
             (mapv #(str/replace % #" elapsed-ms=\d+$" "") lines)))
      (is (every? nat-int? timings))
      (is (apply <= timings)))
    (is (= [:begin-test-var :fail :end-test-var] (mapv :type @events)))
    (is (= :real-browser-tests-failed (:error/kind @failure)))
    (is (= summary (:summary @failure)))
    (is (empty? @emitted))))

(deftest blocked-readiness-reports-only-begin-and-refuses-evidence
  (let [failure (ex-info "Fixture readiness block" {:reason :managed-navigation-block})
        calls (atom [])
        observed (atom nil)
        output (with-out-str
                 (with-redefs [readiness/preflight! (fn [_] (throw failure))
                               t/run-tests (fn [& _] (swap! calls conj :run-tests))
                               observation/emit! (fn [& _] (swap! calls conj :emit))]
                   (try (integration/-main)
                        (catch clojure.lang.ExceptionInfo e
                          (reset! observed e)))))]
    (is (identical? failure @observed))
    (is (empty? @calls))
    (is (re-matches #"Chromium readiness BEGIN elapsed-ms=\d+\n" output))))
