(ns gesso.assurance.example.claim-requirements-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-choreo :as choreo]
            [gesso.assurance.example.claim-profile-controls :as controls]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.optimistic.execution-preflight :as execution]
            [gesso.assurance.example.claim-model :as claim]))

(deftest original-requirements-survive-a-smaller-prepared-application
  (let [model (claim/model-source)
        original (requirements/describe! model)
        claim-op (fixture/trusted-operation :request/claim {:published-change-topics #{:request :request-assignment}})
        other (fixture/trusted-operation :request/cancel {})
        operations {:request/claim claim-op :request/cancel other}
        full (fixture/execution-assembly operations)
        smaller (fixture/execution-assembly (dissoc operations :request/claim))
        good (requirements/compare-prepared! model full)
        missing (requirements/compare-prepared! model smaller)
        required (:requirements original)]
    (is (execution/execution-assembly? full))
    (is (execution/execution-assembly? smaller))
    (is (= :request/claim (:claim/operation required)))
    (is (= 8 (count (:claim/alternatives required))))
    (is (= #{[:requests "r1"] [:request_assignments "primary-r1"]
             [:memberships "helper-1"] [:memberships "helper-2"]} (:claim/protected-rows required)))
    (is (= 4 (count (:claim/outcomes required))))
    (is (= #{:request :request-assignment} (:claim/publication-topics required)))
    (is (= "/operations/request/claim" (get-in required [:claim/route :path])))
    (is (= "request-list-l1" (get-in required [:claim/reader :target-id])
           (get-in required [:claim/browser-control :target-id])))
    (is (= :fixture/reader (get-in required [:claim/access :reader])))
    (is (= {:claim-capable :automatic :read-only :explicit-refresh}
           (get-in required [:claim/reader :acquisition-policies])))
    (is (= required (:requirements good) (:requirements missing)))
    (is (= (:source-fingerprint original) (:source-fingerprint good) (:source-fingerprint missing)))
    (is (= #{} (:missing good)))
    (is (= #{:claim/operation :claim/roles :claim/route :claim/publication-topics} (:missing missing)))
    (doseq [id (:missing missing)]
      (is (= :matched-prepared (get-in good [:dispositions id])))
      (is (= :missing (get-in missing [:dispositions id]))))
    (doseq [id (remove (:missing missing) (keys required))]
      (is (= :unobserved (get-in good [:dispositions id]) (get-in missing [:dispositions id]))))
    (is (= :none (:authority good) (:authority missing)))
    (is (= :not-issued (:certificate good) (:certificate missing)))
    (is (= :diagnostic-only (:status good) (:status missing)))
    (let [bad (requirements/compare-prepared! model (assoc-in full [:server :operations] {}))]
      (is (= :invalid-or-unavailable (:prepared-assembly bad)))
      (is (= required (:requirements bad)))
      (is (every? #{:unobserved} (vals (:dispositions bad)))))
    (let [wrong (fixture/execution-assembly
                 {:request/claim (fixture/trusted-operation :request/claim {:published-change-topics #{:request}})})]
      (is (= :mismatch (get-in (requirements/compare-prepared! model wrong) [:dispositions :claim/publication-topics]))))
    (let [wrong (#'fixture/execution-assembly-with-routes
                 {:request/claim claim-op}
                 (fixture/custom-route-capabilities
                  {:request/claim {:operation :request/claim :path "/operations/wrong"}})
                 (constantly fixture/trusted-principal))]
      (is (execution/execution-assembly? wrong))
      (is (= :mismatch (get-in (requirements/compare-prepared! model wrong) [:dispositions :claim/route]))))))

(deftest malformed-original-source-is-not-a-smaller-valid-inventory
  (let [model (claim/model-source)
        one (first (get-in model [:catalog :declared-operation-ids]))]
    (doseq [bad [(update-in model [:catalog :operations] #(filterv (fn [entry] (not= one (:id entry))) %))
                 (update model :publication-derivations dissoc one)
                 (assoc-in model [:target-map :journal/one] [:journal-slot "helper-1" :request/cancel])]]
      (is (= ::requirements/invalid-source
             (try (requirements/describe! bad) nil
                  (catch clojure.lang.ExceptionInfo e (:error/type (ex-data e)))))))))

(deftest observe-original-construction-and-missing-operation-refusal
  (let [calls (atom [])
        executor (fn [& args] (swap! calls conj args))
        source (claim/model-source)
        prepared (boot/prepare-backbone!
                  {:executor executor :principal-fn (constantly fixture/trusted-principal)
                   :may-read? (constantly true) :may-claim? (constantly true)
                   :csrf-for (constantly "token")})
        accepted (:requirements-report prepared)
        smaller (fixture/execution-assembly
                 {:request/cancel (fixture/trusted-operation :request/cancel {:execute! executor})})
        refused (try (boot/require-original-assembly! source smaller)
                     nil
                     (catch clojure.lang.ExceptionInfo e (ex-data e)))
        facts {:accepted accepted :refused refused :executor-calls (count @calls)}
        original (requirements/describe! source)
        binding (select-keys original [:application-id :source-fingerprint])
        matched? (requirements/construction-observations-match? source binding facts)]
    (is (execution/execution-assembly? (get-in prepared [:backbone :execution-assembly])))
    (is (execution/execution-assembly? smaller))
    (is (= ::boot/invalid-boot (:error/type refused)))
    (is (= :original-requirements-not-covered (:reason refused)))
    (is (= (:requirements original) (:requirements accepted) (get-in refused [:requirements-report :requirements])))
    (is (= requirements/construction-keys (get-in refused [:requirements-report :missing])))
    (is (empty? @calls))
    (is matched?)
    ;; A failed assertion must not erase the observed contradiction. These
    ;; markers are diagnostic; the independent evaluator still requires a
    ;; matching contract AND a successful correlated job for a passing gate.
    (controls/emit! :claim-job/requirements :claim-control/original-assembly
                    :boundary/application-preflight :accepted facts)
    (controls/emit! :claim-job/requirements :claim-control/missing-operation
                    :boundary/application-preflight (if refused :refused :accepted) facts)))

(deftest original-reader-and-role-dependencies-fail-before-action-availability
  (let [source (claim/model-source)
        calls (atom [])
        inputs {:executor (fn [& args] (swap! calls conj args))
                :principal-fn (constantly fixture/trusted-principal)
                :may-read? (constantly true) :may-claim? (constantly true)
                :csrf-for (constantly "token")}
        prepared (boot/prepare-backbone! inputs)
        declaration (boot/browser-declaration)
        derived (choreo/derive! source)
        alternative :fixture.claim.helper-1/accept
        idx (first (keep-indexed (fn [i entry] (when (= alternative (:id entry)) i))
                                 (get-in source [:catalog :operations])))
        guard-path [:catalog :operations idx :construction :guard :readers]]
    (is (execution/execution-assembly? (get-in prepared [:backbone :execution-assembly])))
    (is (contains? (:plans declaration) :request/claim))
    (is (contains? (get-in source guard-path) :membership/one))
    (doseq [mutated [(update-in source guard-path disj :membership/one)
                     (update-in source guard-path conj :membership/two)]]
      (with-redefs [claim/model-source (constantly mutated)]
        (doseq [prepare [boot/browser-declaration #(boot/prepare-backbone! inputs)]]
          (let [error (fixture/error-data prepare)]
            (is (= ::requirements/invalid-source (:error/type error)))
            (is (= :invalid-alternative (:reason error)))
            (is (= alternative (:alternative error)))))))
    ;; The authority plan is itself a real verified projection; replacing
    ;; the browser plan with it must nevertheless fail browser preflight.
    (with-redefs [boot/browser-declaration
                  (constantly (assoc-in declaration [:plans :request/claim]
                                       (get-in derived [:command-plans :authority])))]
      (let [error (fixture/error-data #(boot/prepare-backbone! inputs))]
        (is (some? error))
        (is (= :gesso.choreo.preflight/error (:error/type error)))
        (is (some #(= :unexpected-plan-role (:kind %)) (get-in error [:preflight :errors])))))
    (is (empty? @calls))))

(deftest selected-mapped-requirements-cannot-be-redefined-by-the-candidate
  (let [source (claim/model-source)
        original (requirements/describe! source)
        browser (boot/browser-declaration)
        calls (atom [])
        inputs {:executor (fn [& args] (swap! calls conj args))
                :principal-fn (constantly fixture/trusted-principal)
                :may-read? (constantly true) :may-claim? (constantly true)
                :csrf-for (constantly "token")}
        accept :fixture.claim.helper-1/accept
        refuse :fixture.claim.helper-1/refuse
        replay :fixture.claim.helper-1/replay-accepted
        cases [[(update source :outcome-declarations dissoc refuse) :original-outcome-mismatch]
               [(assoc-in source [:outcome-declarations accept :outcome :helper] "helper-2")
                :original-outcome-mismatch]
               [(assoc-in source [:outcome-declarations replay] (get-in source [:outcome-declarations accept]))
                :original-outcome-mismatch]
               [(assoc-in source [:target-map :membership/one] (get-in source [:target-map :membership/two]))
                :original-target-mismatch]
               [(update-in source [:publication-derivations accept :contributions] pop)
                :original-publication-mismatch]
               [(assoc-in source [:publication-derivations accept :contributions 0 :field] :request/other-location)
                :original-publication-mismatch]
               [(assoc-in source [:publication-derivations replay] (get-in source [:publication-derivations accept]))
                :original-publication-mismatch]]]
    (doseq [[candidate reason] cases]
      (with-redefs [claim/model-source (constantly candidate)]
        (doseq [run [#(requirements/describe! candidate) boot/browser-declaration
                     #(boot/prepare-backbone! inputs)]]
          (let [error (fixture/error-data run)]
            (is (= ::requirements/invalid-source (:error/type error)))
            (is (= reason (:reason error)))))))
    (is (= original (requirements/describe! source)))
    (is (= browser (boot/browser-declaration)))
    (is (= (:requirements original) (get-in (boot/prepare-backbone! inputs) [:requirements-report :requirements])))
    (is (empty? @calls))))
