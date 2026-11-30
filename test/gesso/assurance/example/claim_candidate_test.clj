(ns gesso.assurance.example.claim-candidate-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]))

(deftest candidate-rechecks-source-live-proof-and-emitted-artifact
  (fixture/with-temp-dir
   (fn [dir]
     (let [calls (atom [])
           mapped (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           admission (induction/build-inductive-mapped-admission! mapped)
           path (fixture/child-path dir "claim.js")
           wrong (fixture/child-path dir "reservation.js")
           input {:executor #(swap! calls conj %) :principal-fn (constantly fixture/trusted-principal)
                  :may-read? (constantly true) :may-claim? (constantly true)
                  :csrf-for (constantly "token") :mapped-source mapped
                  :admission admission :artifact-path path}
           original (requirements/describe! (model/model-source))
           backbone (:backbone (boot/prepare-backbone! input))
           receipt (fixture/record-artifact! backbone path)
           report (:report (boot/prepare-candidate! input))
           failure #(fixture/error-data (fn [] (boot/prepare-candidate! %)))]
       (is (= :selected-checks-passed-only (:status report)))
       (is (= (:source-fingerprint original) (:source-fingerprint report)))
       (is (= (:requirements original) (:original-requirements report)))
       (is (= #{:candidate/original-source :candidate/current-induction
                :candidate/browser-artifact :candidate/application-assembly}
              (set (keys (:requirements report)))))
       (is (every? #{:checked} (vals (:requirements report))))
       (is (= (:artifact receipt) (:artifact report)))
       (is (= (:stamp receipt) (:browser-stamp report)))
       (is (= (:induction-fingerprint (induction/describe-mapped-admission admission))
              (get-in report [:conditional-induction :induction-fingerprint])))
       (is (seq (get-in report [:conditional-induction :original-open-obligations])))
       (is (= :none (:authority report)))
       (is (= :not-issued (:certificate report)))
       (spit wrong (slurp path))
       (build/record-generated-artifact!
        (entrypoint/compile-browser-assembly! (reservation/browser-declaration)) wrong)
       (let [err (failure (assoc input :artifact-path wrong))]
         (is (= :candidate/browser-artifact (:candidate-requirement err)))
         (is (= :artifact-stamp-correspondence-failed (:error/kind err)))
         (is (= {:candidate/original-source :checked :candidate/current-induction :checked
                 :candidate/browser-artifact :stale :candidate/application-assembly :not-examined}
                (get-in err [:candidate-report :requirements])))
         (is (= (:requirements original) (get-in err [:candidate-report :original-requirements])))
         (is (= :none (get-in err [:candidate-report :authority]))))
       (spit path "different emitted bytes")
       (let [err (failure input)]
         (is (= :candidate/browser-artifact (:candidate-requirement err)))
         (is (= :generated-artifact-content-mismatch (:error/kind err)))
         (is (= :stale (get-in err [:candidate-report :requirements :candidate/browser-artifact]))))
       (let [err (failure (assoc input :admission (induction/describe-mapped-admission admission)))]
         (is (= :candidate/current-induction (:candidate-requirement err)))
         (is (= :not-examined (get-in err [:candidate-report :requirements :candidate/browser-artifact]))))
       (let [err (failure (update input :mapped-source dissoc :target-map))]
         (is (= :candidate/original-source (:candidate-requirement err)))
         (is (= :not-examined (get-in err [:candidate-report :requirements :candidate/current-induction]))))
       (fixture/record-artifact! backbone path)
       (is (= report (:report (boot/prepare-candidate! input))))
       (is (empty? @calls))))))
