(ns gesso.assurance.example.claim-profile-retry-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-retry :as retry]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.shared-admission-boundary-test :as admission]
            [gesso.assurance.example.claim-requirements-test :as construction]))

(defn- id [n] (format "00000000-0000-0000-0000-%012d" n))
(def requirements :claim-job/requirements)
(def subject :claim-job/subject-admission)
(defn- bound [request n]
  (run/bind-run! (selection/freeze! request) (id n) fixture/revision (run/environment)))

(defn- attempt [r exits observe?]
  (let [m (#'fixture/manifest r)
        selected (filter #(contains? exits (get-in % [:unit :profile-job-id])) (:jobs m))
        exit #(exits (get-in % [:unit :profile-job-id]))
        actual (atom [])]
    (when observe?
      (with-redefs [controls/emit! (fn [& args]
                                     (swap! actual conj (apply controls/observation
                                                               {:binding (:binding r) :job-id (first args)} args)))]
        (when (contains? exits subject) (admission/observe-original-claim-subject-admission))
        (when (contains? exits requirements) (construction/observe-original-construction-and-missing-operation-refusal))))
    (run/evaluate-attempt! r fixture/root
                           {:manifest m
                            :receipts (mapv #(#'fixture/receipt m % (exit %)) selected)
                            :exit-markers (into {} (map (fn [j] [(:id j) [(#'fixture/marker r j (exit j))]])) selected)
                            :control-markers (group-by #(str (namespace (:job-id %)) "-" (name (:job-id %))) @actual)})))

(deftest recover-failed-and-partial-attempts
  (let [original (bound fixture/request 1)
        failed (attempt original {requirements 0 subject 7} true)
        first (retry/recover! original fixture/root [failed] (id 2))
        partial (attempt (:next-run first) {} false)
        second (retry/recover! original fixture/root [failed partial] (id 3))
        success (attempt (:next-run second) {subject 0} true)
        final (retry/recover! original fixture/root [failed partial success] (id 4))]
    (is (= #{subject} (:retry-job-ids first) (:retry-job-ids second)))
    (is (= #{subject} (get-in first [:next-run :plan :request :selected-job-ids])))
    (is (= :failed (get-in failed [:gate-report :gates :claim-control/crossed-handle :status])))
    (is (= :missing-receipt (get-in partial [:jobs "claim-job-subject-admission" :status])))
    (is (= :selected-execution-complete (:status final)))
    (is (nil? (:next-run final)))
    (is (= [failed partial success] (:attempts final)))
    (is (= (:binding original) (get-in final [:jobs requirements :binding])))
    (is (= (:binding success) (get-in final [:jobs subject :binding])))
    (is (= :passed (get-in final [:jobs requirements :controls :claim-control/original-assembly :status])))
    (is (= :passed (get-in final [:jobs subject :controls :claim-control/crossed-handle :status])))
    (is (= :blocked (get-in success [:gate-report :status])))
    (is (= :not-performed (:qualification final)))
    (is (= :none (:authority final)))
    (is (= :not-issued (:certificate final)))
    (is (= final (edn/read-string (pr-str final))))
    (doseq [bad [(assoc-in failed [:jobs "claim-job-subject-admission" :receipt :status] :passed)
                 (update-in failed [:attempt-input :exit-markers] dissoc "claim-job-subject-admission")]]
      (is (thrown? clojure.lang.ExceptionInfo (retry/recover! original fixture/root [bad] (id 2)))))
    (doseq [bad [failed
                 (attempt (bound fixture/request 2) {requirements 0 subject 0} true)
                 (attempt (run/bind-run! (get-in first [:next-run :plan]) (id 2)
                                         (apply str (repeat 40 "b")) (run/environment)) {subject 0} true)
                 (assoc-in success [:attempt-input :control-markers "claim-job-subject-admission"]
                           (get-in failed [:attempt-input :control-markers "claim-job-subject-admission"]))]]
      (is (thrown? clojure.lang.ExceptionInfo (retry/recover! original fixture/root [failed bad] (id 4)))))
    (is (thrown? clojure.lang.ExceptionInfo (retry/recover! original fixture/root [failed] (id 1))))))

(deftest successful-exit-is-not-a-completed-instrumented-job
  (let [original (bound (update fixture/request :selected-job-ids conj :claim-job/physical) 1)
        first (attempt original {requirements 0 subject 0 :claim-job/physical 0} false)
        history (retry/recover! original fixture/root [first] (id 2))]
    (is (= #{requirements subject :claim-job/physical} (:retry-job-ids history)))
    (is (false? (get-in history [:jobs requirements :completed?])))
    (is (false? (get-in history [:jobs subject :completed?])))
    (is (false? (get-in history [:jobs :claim-job/physical :reusable?])))
    (is (= :incomplete (get-in history [:jobs subject :controls :claim-control/crossed-handle :status])))))
