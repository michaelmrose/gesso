(ns gesso.assurance.example.claim-candidate-evidence-test
  (:require [gesso.assurance.example.claim-reader-observation :as reader-observation]
            [clojure.java.io :as io]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-candidate-evidence :as evidence]
            [gesso.assurance.example.claim-release-evidence :as release-evidence]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.browser.build :as build]
            [gesso.model.inductive-plan :as induction]
            [gesso.assurance.example.claim-candidate-evidence-fixture :as candidate-fixture]
            [clojure.test :refer [deftest is]]))

(deftest current-candidate-and-selected-profile-remain-diagnostic
  (candidate-fixture/with-candidate!
   (fn [{:keys [dir root admission path options browser restore! receipt r input attempt assess]}]
     (let [blocked (attempt input)
           d (assess blocked)
           release-blocked (release-evidence/assess! root r blocked options)]
       (is (= :blocked (:status d)))
       (is (= :blocked (:status release-blocked)))
       ;; A blocked candidate cannot start an installation probe, even with
       ;; intentionally invalid host options.
       (is (= release-blocked (release-evidence/assess-installation! root r blocked options)))
       (is (= release-blocked (release-evidence/assess-activation! root r blocked options)))
       (is (= :incomplete (get-in release-blocked [:release-evaluation :decisions :candidate :rows :release-check/current-profile-candidate :status])))
       (is (= :not-examined (get-in release-blocked [:release-evaluation :decisions :installation :status])))
       (is (= :strict-execution-blocked (get-in d [:blockers :profile])))
       (is (= 21 (count (get-in d [:profile :required-gates]))))
       (is (= 11 (count (get-in d [:profile :required-job-ids]))))
       (is (= (:artifact receipt) (get-in d [:candidate :artifact])))
       (is (seq (get-in d [:candidate :conditional-induction :original-open-obligations])))
       (is (thrown? clojure.lang.ExceptionInfo (assess (:gate-report blocked))))
       (is (thrown? clojure.lang.ExceptionInfo (assess (assoc-in blocked [:execution-summary :strict-status] :passed))))
       (is (= :not-selected (get-in release-blocked [:writer-isolation-evidence :status])))
       (candidate-fixture/with-matching-controls!
        (fn []
         (let [positive (attempt input)
               result (assess positive)
               release-result (release-evidence/assess! root r positive options)
               release-report (:release-evaluation release-result)
               standalone (assess (attempt (assoc-in input [:collection-boundary :workspace] :not-observed)))
               failed (assess (attempt (assoc-in input [:supervisor-report :overall] :fail)))]
           (is (= :selected-checks-passed-only (:status result)))
           (let [observed (get-in release-result [:candidate-evidence :source-inventory-evidence])]
             (is (= (:fingerprint (source/describe!)) (:fingerprint observed)))
             (is (= :description-matched (:status observed)))
             (is (= :not-established (:physical-coverage observed)))
             (is (= :none (:authority observed)))
             (is (= :not-issued (:certificate observed))))
           (is (= :blocked (:status release-result)))
           (is (= :checks-passed-only (get-in release-report [:decisions :candidate :status])))
           (is (= :subject-unavailable (get-in release-report [:decisions :installation :blockers :subject])))
           (is (= :not-examined (get-in release-report [:decisions :activation :status])
                                (get-in release-report [:decisions :completion :status])))
           (is (= #{:release-check/current-profile-candidate :release-check/installed-correspondence
                    :release-check/activated-boundary :release-check/required-behavior
                    :release-check/forbidden-effect-refusal} (:required-gates release-report)))
           (is (= 21 (count (get-in release-result [:candidate-evidence :profile :required-gates]))))
           (is (= 11 (count (get-in release-result [:candidate-evidence :profile :required-job-ids]))))
           (is (= :none (:release-authority release-result) (:release-authority release-report)
                        (:runtime-effect-permission release-report)))
           (is (= :not-issued (:installation-eligibility release-report) (:activation-eligibility release-report)
                              (:completion-claim release-report)))
           (is (thrown? clojure.lang.ExceptionInfo
                        (release-evidence/assess! root r (:gate-report positive) options)))
           (is (= :none (:release-authority result) (:runtime-effect-permission result)))
           (is (= :not-issued (:candidate-admission result) (:certificate result)))
           (is (= :not-performed (:qualification result) (:release-evaluation result)))
           (is (= :blocked (:status standalone) (:status failed)))
           (is (= :not-observed (get-in standalone [:blockers :workspace])))
           (is (= :strict-execution-blocked (get-in failed [:blockers :profile])))
           (is (thrown? clojure.lang.ExceptionInfo
                        (evidence/assess! root r positive (assoc options :admission (induction/describe-mapped-admission admission)))))
           (let [other (fixture/child-path dir "other.js")]
             (spit other (slurp path))
             (build/record-generated-artifact! browser other)
             (is (thrown? clojure.lang.ExceptionInfo
                          (evidence/assess! root r positive (assoc options :artifact-path other)))))
           (let [original-assess evidence/assess! calls (atom 0)
                 drift (with-redefs [evidence/assess! (fn [& args]
                                                       (cond-> (apply original-assess args)
                                                         (> (swap! calls inc) 1) (assoc :status :blocked)))]
                         (release-evidence/assess! root r positive options))]
             (is (= :subject-diverged (get-in drift [:release-evaluation :decisions :candidate :blockers :subject])))
             (is (= :not-examined (get-in drift [:release-evaluation :decisions :installation :status]))))
           (spit path "/* substituted */")
           (build/record-generated-artifact! browser path)
           (is (thrown? clojure.lang.ExceptionInfo (assess positive)))
           (restore!)
           (spit (io/file root "untracked") "dirty")
           (is (thrown? clojure.lang.ExceptionInfo (assess positive))))))))))

(deftest completion-refuses-foreign-fragments-and-altered-durable-rows
  (let [matches? #'completion/reader-fragment-matches?
        target "request-list-l1"
        body (str "<section id=\"request-list-l1\"><span data-field=\"status\">claimed</span><span data-field=\"helper\">helper-1</span>" reader-observation/local-controls-html "</section>")
        field "<span data-field=\"status\">claimed</span>"
        before {:xt/id "r1" :status :open :revision 0 :created-at "t0"
                :updated-at "t0" :request/location-id "l1"}
        request (assoc before :status :claimed :revision 1 :updated-at "t1")
        assignment {:xt/id "primary-r1" :request-id "r1" :helper "helper-1"
                    :revision 0 :created-at "t1" :updated-at "t1" :request/location-id "l1"}
        durable? #'completion/claimed-rows-match?]
    (is (matches? target "claimed" "helper-1" body))
    (doseq [bad [(str "<div>" body "</div>")
                 (str body body)
                 (clojure.string/replace body "request-list-l1" "request-list-l2")
                 (clojure.string/replace body field (str field field))
                 (clojure.string/replace body "</section>" "<button id=\"foreign-action\"/></section>")
                 (clojure.string/replace body "helper-1" "helper-2")]]
      (is (not (matches? target "claimed" "helper-1" bad)) bad))
    (is (durable? [before] [request] [assignment]))
    (doseq [[requests assignments] [[[request] [(assoc assignment :xt/id "foreign")]]
                                    [[request] [(assoc assignment :revision 1)]]
                                    [[request] [(assoc assignment :request/location-id "l2")]]
                                    [[(assoc request :request/location-id "l2")] [assignment]]
                                    [[(assoc request :created-at "t2")] [assignment]]
                                    [[(assoc request :unexpected true)] [assignment]]
                                    [[request request] [assignment]]]]
      (is (not (durable? [before] requests assignments))))))
