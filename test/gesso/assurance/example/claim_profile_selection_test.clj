(ns gesso.assurance.example.claim-profile-selection-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-profile :as profile]
            [gesso.assurance.example.claim-profile-jobs :as jobs]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.writer-isolation-requirements :as writer]))

(def request {:profile-id profile/profile-id :artifact-path "target/claim.js"})

(deftest freeze-original-denominator-and-selected-entrypoints
  (let [plan (selection/freeze! request)
        report (:selection plan)
        config (selection/shard-config! plan "/checkout/gesso")
        units (into {} (map (juxt #(get-in % [:unit :profile-job-id]) identity)) (:jobs config))]
    (is (= plan (edn/read-string (pr-str plan)) (selection/require-current! plan)))
    (is (= plan (selection/freeze! request)))
    (is (= 21 (count (:controls report))))
    (is (= (source/describe!) (:source-inventory report)))
    (is (= 56 (count (get-in report [:source-inventory :entries]))))
    (is (= (:profile-fingerprint (profile/describe!)) (:profile-fingerprint report)))
    (is (= (:source-fingerprint (profile/describe!)) (:source-fingerprint report)))
    (is (= :incomplete-selection (:selection-status report)))
    (is (= :not-started (:execution plan)))
    (is (= :not-performed (:qualification report)))
    (is (= :none (:authority report)))
    (is (= 11 (count units)))
    (is (= jobs/required-lanes (set (keys (:runtimes config)))))
    (is (= #{:version :project-root :runtimes :jobs} (set (keys config))))
    (doseq [job (:jobs report)]
      (let [unit (units (:id job))]
        (is (= (:command job) (:command unit)))
        (is (every? string? (:command unit)))
        (is (= (:plan-fingerprint plan) (get-in unit [:unit :plan-fingerprint])))
        (is (= #{:id :gate :runtime :unit :command :depends-on :timeout-ms :requires} (set (keys unit))))))
    (is (= ["clojure" "-M:outbox-browser" "-m" "gesso.assurance.example.claim-browser-observation" "target/claim.js" "matrix"]
           (:command (units :claim-job/browser-matrix))))
    (is (= #{} (:missing-controls report)))))

(deftest selection-does-not-rewrite-requirements-or-admit-altered-config
  (let [full (selection/freeze! request)
        small (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{:claim-job/requirements}})
        empty-plan (selection/freeze! {:profile-id profile/profile-id :selected-job-ids #{}})]
    (is (= 1 (count (get-in small [:selection :jobs]))))
    (is (= (source/describe!) (get-in full [:selection :source-inventory])
           (get-in small [:selection :source-inventory]) (get-in empty-plan [:selection :source-inventory])))
    (is (= (get-in full [:selection :controls]) (get-in small [:selection :controls]) (get-in empty-plan [:selection :controls])))
    (is (= (get-in full [:selection :profile-fingerprint]) (get-in small [:selection :profile-fingerprint])))
    (is (not= (:plan-fingerprint full) (:plan-fingerprint small)))
    (is (= 19 (count (get-in small [:selection :missing-controls]))))
    (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! empty-plan "/checkout/gesso")))
    (doseq [altered [(assoc-in full [:selection :source-fingerprint] "foreign")
                     (update-in full [:selection :controls] dissoc :claim-control/wrong-target)
                     (assoc-in full [:selection :jobs 0 :command] ["true"])
                     (assoc-in full [:request :artifact-path] "target/other.js")
                     (assoc full :execution :passed)]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! altered "/checkout/gesso"))))
    (let [original (jobs/jobs)]
      (with-redefs [jobs/jobs #(assoc-in original [0 :command] ["different-entry"])]
        (is (thrown? clojure.lang.ExceptionInfo (selection/shard-config! full "/checkout/gesso")))))
    (doseq [bad [(dissoc request :artifact-path) (assoc request :artifact-path "/outside.js")
                 (assoc request :artifact-path "../outside.js") (assoc request :artifact-path "target//claim.js")
                 (assoc request :profile-id :claim-profile/unknown) (assoc request :jobs [])]]
      (is (thrown? clojure.lang.ExceptionInfo (selection/freeze! bad))))))

(deftest cli-refuses-broken-original-source-without-emitting-a-plan
  (let [file (java.io.File/createTempFile "claim-plan-" ".edn")
        catalog (model/catalog)
        broken (assoc-in catalog [:invariants :claim/nonnegative-revision :expression 2 1] "0")
        observers (zipmap jobs/required-lanes (repeat {:status :available}))
        request (assoc request :observers observers)
        invoke (fn []
                 (let [out (java.io.StringWriter.) err (java.io.StringWriter.)
                       failure (binding [*out* out *err* err]
                                 (try (selection/-main "plan" (str file)) nil
                                      (catch clojure.lang.ExceptionInfo e e)))]
                   {:out (str out) :err (str err) :failure failure}))]
    (try
      (spit file (pr-str request))
      (let [{:keys [out err failure]} (with-redefs [model/catalog (constantly broken)] (invoke))
            diagnostic (edn/read-string err)
            data (:failure diagnostic)]
        (is (not= catalog broken))
        (is (instance? clojure.lang.ExceptionInfo failure))
        (is (= "" out))
        (is (= :gesso.assurance/planning-diagnostic (:format diagnostic)))
        (is (= :blocked (:status diagnostic)))
        (is (= :candidate/original-source (:source-requirement data)))
        (is (= :example/two-helper-claim (:source-application data)))
        (is (= 'gesso.assurance.example.claim-model/model-source (:source-owner data)))
        (is (= :gesso.assurance.rule-type/invalid-rule-type (:error/type data)))
        (is (= :expected-nonnullable-integers (:reason data)))
        (is (= [:invariants :claim/nonnegative-revision :expression] (:source-path data)))
        (is (= [:invariants :claim/nonnegative-revision] (:rule-path data)))
        (is (= [:integer :string] [(:left-type data) (:right-type data)]))
        (is (= (:repair (ex-data failure)) (:repair data)))
        (is (re-find #"integer operands" (:repair data)))
        (is (= :selected-claim-planning-only (:scope diagnostic)))
        (is (= :not-completed (:planning diagnostic)))
        (is (= :not-started (:execution diagnostic)))
        (is (= :not-performed (:qualification diagnostic)))
        (is (= (zipmap (map first (writer/specifications)) (repeat :unexamined))
               (:writer-premises diagnostic)))
        (is (= :none (:authority diagnostic)))
        (is (= :not-issued (:certificate diagnostic))))
      ;; Caller-reported available observers are a test input, not evidence.
      (let [{:keys [out err failure]} (invoke)
            plan (edn/read-string out)]
        (is (nil? failure))
        (is (= "" err))
        (is (= plan (selection/freeze! request)))
        (is (= :ready-to-dispatch (get-in plan [:selection :selection-status])))
        (is (= :not-started (:execution plan)))
        (is (= :not-performed (get-in plan [:selection :qualification])))
        (is (= :none (get-in plan [:selection :authority]))))
      ;; A request error is not mislabeled as an application-source error.
      (spit file (pr-str (assoc request :profile-id :claim-profile/unknown)))
      (let [{:keys [out err failure]} (invoke)
            data (:failure (edn/read-string err))]
        (is (some? failure))
        (is (= "" out))
        (is (= :unknown-profile-or-request-field (:reason data)))
        (is (not (contains? data :source-requirement))))
      (finally (.delete file)))))
