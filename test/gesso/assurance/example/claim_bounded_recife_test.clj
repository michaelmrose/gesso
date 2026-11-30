(ns gesso.assurance.example.claim-bounded-recife-test
  "Opt-in TLC exploration of the actual Claim catalog, at depth two.
   Only integer operation indices enter TLC state; replay recovers the exact
   original typed state, operation, guard coordinate and source identities."
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-bounded-case :as bounded]
            [gesso.assurance.example.claim-bounded-observation :as observation]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.assurance.example.claim-bounded-control-fixture :as fixture]
            [recife.core :as recife]
            [recife.helpers :as helpers]))

(def ^:private cases (delay (into {} (map (fn [m] [m (bounded/source m)])) [:original :mutant])))

(defn- advance [state index]
  (update state ::path #(bounded/advance-path (get @cases (::mode state)) % index)))

;; One scheduler choice per original catalog entry. The count is checked
;; below; do not silently truncate a changed inventory.
(recife/defproc operation-0 (fn [state] (advance state 0)))
(recife/defproc operation-1 (fn [state] (advance state 1)))
(recife/defproc operation-2 (fn [state] (advance state 2)))
(recife/defproc operation-3 (fn [state] (advance state 3)))
(recife/defproc operation-4 (fn [state] (advance state 4)))
(recife/defproc operation-5 (fn [state] (advance state 5)))
(recife/defproc operation-6 (fn [state] (advance state 6)))
(recife/defproc operation-7 (fn [state] (advance state 7)))

(helpers/definvariant original-source-invariants [state]
  (let [case-data (get @cases (::mode state))
        steps (bounded/replay! case-data (::path state))]
    (empty? (bounded/violated case-data (or (:after (peek steps)) bounded/initial)))))

(defn- run! [mode]
  (when-not (= 8 (count (bounded/operation-ids (get @cases mode))))
    (throw (ex-info "Changed Claim operation inventory" {:mode mode})))
  (let [result (recife/run-model {::path [] ::mode mode}
                                #{operation-0 operation-1 operation-2 operation-3
                                  operation-4 operation-5 operation-6 operation-7
                                  original-source-invariants}
                                {:no-deadlock true :workers 1})]
    (if (instance? clojure.lang.IDeref result) @result result)))

(deftest source-derived-tlc-counterexample-replay
  (let [good (run! :original) bad (run! :mutant)]
    (is (= :ok (:trace good)) (pr-str (:trace-info good)))
    (is (nil? (:trace-info good)))
    (is (pos? (or (:distinct-states good) 0)))
    (is (= {:type :invariant :name ::original-source-invariants}
           (select-keys (get-in bad [:trace-info :violation]) [:type :name])))
    (is (and (vector? (:trace bad)) (seq (:trace bad))))
    (let [states (mapv second (:trace bad))
          paths (mapv ::path states)
          replay (bounded/replay-paths! (get @cases :mutant) paths)]
      (is (every? #(= :mutant (::mode %)) states))
      (is (= bounded/mutant-id (:operation (peek replay))))
      (is (= #{:claim/ownership-and-journal} (:violated (peek replay))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (bounded/replay-paths! (get @cases :original) paths)))
      (let [original (requirements/describe! (model/model-source))
            facts {:source-fingerprint (:source-fingerprint original)
                   :original (bounded/case-description (get @cases :original))
                   :mutant (bounded/case-description (get @cases :mutant))
                   :good {:trace (:trace good) :trace-info (:trace-info good) :distinct-states (:distinct-states good)}
                   :bad {:violation (select-keys (get-in bad [:trace-info :violation]) [:type :name])
                         :modes (set (map ::mode states))}
                   :paths paths :replay replay}
            matched? (observation/matches? (select-keys original [:application-id :source-fingerprint]) facts)]
        (is matched? (pr-str facts))
        (when matched?
          (fixture/verify-bounded-controls! facts)
          (controls/emit! :claim-job/bounded :claim-control/bounded-original :boundary/model-checker :accepted facts)
          (controls/emit! :claim-job/bounded :claim-control/mutated-guard :boundary/model-checker :refused facts))))))
