(ns gesso.assurance.example.claim-candidate-completion-test
  (:require [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.assurance.example.claim-candidate-evidence-fixture :as candidate-fixture]
            [clojure.test :refer [deftest is]]))

(deftest release-completion-remains-diagnostic
  (candidate-fixture/with-candidate!
   (fn [{:keys [root r input attempt path]}]
     (candidate-fixture/with-matching-controls!
      (fn []
        (let [positive (attempt input)]
          (candidate-fixture/with-source-owned-boot!
           path
           (fn [host-options invocations]
                  (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
                        headers {:helper helper :reader {"fixture-principal" "reader"}
                                 :denied (assoc helper "fixture-gate" "no")}
                        _ (is (empty? @invocations))
                        _ (is (= :invalid-completion-headers
                                 (try (release-evidence/assess-completion! root r positive host-options
                                        (assoc headers :denied helper))
                                      nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
                        ;; A helper is not a read-only observer even if the
                        ;; request headers differ. Refuse before submitting.
                        _ (is (= :completion-reader-precondition-mismatch
                                 (try (release-evidence/assess-completion! root r positive host-options
                                        (assoc headers :reader (dissoc helper "x-gesso-proving-csrf")))
                                      nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
                        _ (is (empty? @invocations))
                        _ (let [original-assess evidence/assess! n (atom 0)]
                            (is (= :release-probe-pre-completion-refused
                                   (:reason (with-redefs [evidence/assess! (fn [& args]
                                                                          (cond-> (apply original-assess args)
                                                                            (>= (swap! n inc) 3) (assoc :status :blocked)))]
                                              (fixture/error-data #(release-evidence/assess-completion! root r positive host-options headers))))))
                            (is (empty? @invocations)))
                        done (release-evidence/assess-completion! root r positive host-options headers)
                        report (:release-evaluation done)]
                    (is (= :selected-checks-passed-only (:status done)))
                    (is (= :retired-after-completion (:probe-lifecycle done)))
                    (is (= :checks-passed-only (get-in report [:decisions :completion :status])))
                    (is (= :passed (get-in report [:decisions :completion :rows :release-check/required-behavior :status])
                           (get-in report [:decisions :completion :rows :release-check/forbidden-effect-refusal :status])))
                    (is (= (get-in done [:activation-evidence :id]) (get-in done [:completion-evidence :id])))
                    (is (= 1 (count @invocations)))
                    (is (= :none (:release-authority done) (:runtime-effect-permission report)))
                    (is (= :not-issued (:completion-claim report) (:certificate done))))
             ))))))))
