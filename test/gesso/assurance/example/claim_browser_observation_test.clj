(ns gesso.assurance.example.claim-browser-observation-test
  (:require [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.claim-browser-observation :as observation]))

(def ^:private boundaries
  [:chromium-launch [:page-ready "helper-1"] [:page-ready "helper-2"]
   [:page-ready "reader"] :three-subscriptions :competing-settlements
   :worker-acknowledgment :reader-advisory :reader-refresh-adopted])

(def ^:private passing-counts {:test 1 :pass 99 :fail 0 :error 0})

(deftest matrix-report-requires-every-original-observation-in-order
  (let [report #(observation/matrix-report {:completed %} passing-counts)]
    (is (= :passed (:status (report boundaries))))
    (is (nil? (:first-missing-observation (report boundaries))))
    (is (= :none (:authority (report boundaries))))
    (is (= :not-issued (:certificate (report boundaries))))
    (doseq [n (range (count boundaries))]
      (let [r (report (subvec boundaries 0 n))]
        (is (= :incomplete (:status r)))
        (is (= (nth boundaries n) (:first-missing-observation r)))))
    (let [substituted (assoc boundaries 4 :synthetic-http-evidence)]
      (is (= :incomplete (:status (report substituted))))
      (is (= :three-subscriptions (:first-missing-observation (report substituted)))))
    (is (= :incomplete (:status (report (conj boundaries :duplicate)))))))

(deftest matrix-report-refuses-failed-and-empty-executions
  (doseq [counts [(assoc passing-counts :fail 1)
                  (assoc passing-counts :error 1)
                  (assoc passing-counts :test 0)
                  (assoc passing-counts :pass 0)]]
    (let [r (observation/matrix-report {:completed boundaries} counts)]
      (is (= :incomplete (:status r)))
      (is (= :installed-host-or-cleanup (:first-missing-observation r)))))
  (is (= :incomplete (:status (observation/matrix-report
                                {:completed boundaries :first-missing-observation :cleanup}
                                passing-counts)))))

(deftest matrix-stage-retains-first-failed-observation
  (let [events (atom {:completed [] :first-missing-observation nil})
        counters (ref t/*initial-report-counters*)
        stage @#'observation/stage!
        result (binding [observation/*matrix-observations* events t/*report-counters* counters]
                 (stage :chromium-launch (constantly :launched))
                 (mapv (fn [id]
                         (try (stage id #(throw (ex-info "blocked" {})))
                              (catch clojure.lang.ExceptionInfo e (ex-data e))))
                       [[:page-ready "helper-1"] :reader-advisory]))]
    (is (= [:chromium-launch] (:completed @events)))
    (is (= [[:page-ready "helper-1"] [:page-ready "helper-1"]]
           (mapv :first-missing-observation result)))
    (let [events (atom {:completed [] :first-missing-observation nil})
          r (binding [observation/*matrix-observations* events t/*report-counters* counters]
              (try (stage :three-subscriptions #(dosync (alter counters update :fail inc)))
                   (catch clojure.lang.ExceptionInfo e (ex-data e))))]
      (is (= :three-subscriptions (:first-missing-observation r)))
      (is (empty? (:completed @events))))))
