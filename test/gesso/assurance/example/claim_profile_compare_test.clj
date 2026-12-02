(ns gesso.assurance.example.claim-profile-compare-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-profile-compare :as compare]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-profile-report :as report]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.shared-admission-boundary-test :as admission]
            [gesso.assurance.subject :as subject]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.live.application-preflight.fixture :as temp]))

(def control :claim-control/crossed-handle)
(def job :claim-job/subject-admission)

(defn- historical [n request revision outcome]
  (let [r (run/bind-run! (selection/freeze! request)
                         (format "00000000-0000-0000-0000-%012d" n) revision (run/environment))
        m (#'fixture/manifest r)
        jobs (:jobs m)
        receipts (mapv #(#'fixture/receipt m % 0) jobs)
        marks (into {} (map (fn [j] [(:id j) [(#'fixture/marker r j 0)]])) jobs)
        corr (run/correlate! r fixture/root m receipts marks)
        actual (atom [])]
    (when (and outcome (contains? (:selected-job-ids request) job))
      (with-redefs [controls/emit! (fn [& args]
                                     (swap! actual conj (apply controls/observation {:binding (:binding r) :job-id job} args)))]
        (admission/observe-original-claim-subject-admission)))
    (report/report! r corr
                    (if (seq @actual)
                      {"claim-job-subject-admission"
                       (mapv #(if (and (= :wrong outcome) (= control (:control-id %)))
                                (assoc % :boundary :boundary/http-admission) %) @actual)} {}))))

(deftest compare-repair-omission-and-staleness
  (let [req fixture/request rev fixture/revision
        failed (historical 1 req rev :wrong)
        passed (historical 2 req rev :correct)
        omitted (historical 3 (update req :selected-job-ids disj job) rev nil)
        changed (historical 4 req (apply str (repeat 40 "b")) nil)
        source-changed (with-redefs [reservation/surface (assoc reservation/surface :fragment-route "/changed-source")]
                         (historical 5 req rev nil))
        source-delta (compare/compare! passed source-changed)
        repaired (compare/compare! failed passed)
        skipped (compare/compare! passed omitted)
        stale (compare/compare! passed changed)]
    (is (= 21 (count (:controls repaired)) (count (:controls skipped))))
    (is (= :observed-repair (get-in repaired [:controls control :change])))
    (is (= :tested (get-in repaired [:controls control :after :evidence-class])))
    (is (= :skipped (get-in skipped [:controls control :change])))
    (is (= #{job} (get-in skipped [:controls control :omitted-jobs])))
    (is (= :historical-only (get-in skipped [:controls control :prior-evidence])))
    (is (= #{:revision} (:changed-applicability stale)))
    (is (= #{:operational-source-fingerprint} (:changed-applicability source-delta)))
    (is (= :stale-for-reuse (get-in source-delta [:controls control :prior-evidence])))
    (is (= :stale-for-reuse (get-in stale [:controls control :prior-evidence])))
    (is (= :incomplete (get-in stale [:controls control :after :status])))
    (is (= :not-evaluated (:proof-applicability stale)))
    (is (= :none (:authority stale)))
    (is (= :not-issued (:certificate stale)))
    (doseq [altered [(update passed :gates dissoc control)
                     (-> passed (update :gates dissoc control)
                         (update :required-gates disj control)
                         (update-in [:requirements :claim-check/admission :controls] disj control))
                     (assoc-in passed [:gates control :observation :binding] (:binding failed))]]
      (is (thrown? clojure.lang.ExceptionInfo (compare/compare! failed altered))))
    (is (thrown? clojure.lang.ExceptionInfo (compare/compare! passed passed)))))

(deftest historical-inventory-expansion-and-removal
  (let [before (historical 1 fixture/request fixture/revision nil)
        after (historical 2 fixture/request fixture/revision nil)
        id :claim-control/new-rule req :claim-check/new-rule
        declaration {:requirement req :kind :positive :class :semantic :expected-boundary nil}
        after (-> after (update :required-gates conj id)
                  (assoc-in [:requirements req] {:source-keys #{:claim/operation} :controls #{id}})
                  (assoc-in [:gates id] {:declaration declaration :status :missing
                                         :original-jobs #{} :selected-jobs #{} :evidence-class :unknown}))
        fingerprint (fn [id interface] (:fingerprint (subject/describe-subject {:kind :application :id id :interface interface})))
        b (:binding after)
        original {:profile-id :claim-profile/selected-qualification-v1 :version 1
                  :application-id (:application-id b) :source-fingerprint (:source-fingerprint b)
                  :scope :selected-claim-qualification :requirements (:requirements after)
                  :controls (into {} (map (fn [[id row]] [id (:declaration row)])) (:gates after))}
        b (assoc b :profile-fingerprint (fingerprint (:profile-id original) original))
        b (assoc b :run-fingerprint (fingerprint (:application-id b) (dissoc b :run-fingerprint)))
        after (assoc after :binding b)
        result (compare/compare! before after)
        reverse (compare/compare! after before)]
    (is (= #{req} (get-in result [:requirements :added])))
    (is (= :new-control (get-in result [:controls id :change])))
    (is (= :removed-control (get-in reverse [:controls id :change])))
    (is (= 22 (count (:controls result)) (count (:controls reverse))))
    (is (= #{:profile-fingerprint} (:changed-applicability result)))))

(deftest compare-cli-accepts-collected-runs-with-exact-bindings
  (let [before (historical 1 fixture/request fixture/revision nil)
        after (historical 2 fixture/request fixture/revision nil)
        collected {:format :gesso.assurance/run-correlation :version 1
                   :binding (:binding after) :gate-report after}]
    (temp/with-temp-dir
     (fn [dir]
       (let [a (io/file dir "before.edn") b (io/file dir "after.edn")
             invoke #(with-out-str (compare/-main (str a) (str b)))]
         (spit a (pr-str before))
         (spit b (pr-str collected))
         (is (= (compare/compare! before after) (edn/read-string (invoke))))
         (spit b (pr-str (assoc collected :binding (:binding before))))
         (is (thrown? clojure.lang.ExceptionInfo (invoke)))
         (spit b (str (pr-str after) " nil"))
         (is (thrown? clojure.lang.ExceptionInfo (invoke))))))))

(deftest compare-required-support-job-independently-of-controls
  (let [support :claim-job/browser-framework
        request (update fixture/request :selected-job-ids conj support)
        before (historical 1 request fixture/revision :correct)
        after (historical 2 fixture/request fixture/revision :correct)
        compared (compare/compare! before after)]
    (is (= 11 (count (:jobs compared))))
    (is (= :passed (get-in compared [:jobs support :before :status])))
    (is (= :skipped (get-in compared [:jobs support :after :status])))
    (is (= :skipped (get-in compared [:jobs support :change])))
    (is (= :historical-only (get-in compared [:jobs support :prior-evidence])))
    (is (= :not-performed (:qualification compared)))
    (doseq [altered [(dissoc after :job-gates)
                     (-> after (update :job-gates dissoc support)
                         (update :required-job-ids disj support)
                         (update :job-blockers dissoc support)
                         (update-in [:job-counts :skipped] dec))
                     (assoc-in after [:job-gates support :lane] :jvm)
                     (assoc-in after [:job-gates support :selected?] true)
                     (assoc-in after [:job-gates support :status] :passed)]]
      (is (thrown? clojure.lang.ExceptionInfo (compare/compare! before altered))))))
