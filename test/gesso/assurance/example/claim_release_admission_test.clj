(ns gesso.assurance.example.claim-release-admission-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-combined-release-test :as combined]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.outbox.biff :as managed]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.lifecycle :as lifecycle]))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(def ^:private scope :fixture/private-installation)

(defn- fixture-qualification [assessment]
  ;; Deliberately test-only. This checks issuer mechanics, not the truth of
  ;; any of the forty original Operational qualification duties.
  {:scope scope :assessment assessment
   :qualified-duties (get-in assessment [:requirements :required-evidence])})

(defn- submitted []
  (zipmap (:required-evidence (requirements/describe!)) (repeat "fixture-reference")))

(deftest production-refuses-before-acquisition
  (#'combined/with-current-candidate!
   (fn [root bound input options]
     (let [attempt (run/evaluate-collected-attempt! bound root input)
           refs (submitted)
           acquire-count (atom 0)
           admit #(admission/admit-operational! root bound attempt options %)]
       (with-redefs [host/install-private! (fn [& _] (swap! acquire-count inc)
                                             (throw (AssertionError. "Unexpected host acquisition")))]
         (doseq [[offered reason] [[(dissoc refs [:packet 60]) :candidate-incomplete]
                                  [refs :qualification-incomplete]]]
           (let [error (refusal #(admit offered))]
             (is (= ::admission/admission-refused (:error/type error)))
             (is (= reason (:reason error)))
             (is (= :none (get-in error [:assessment :release-authority])))))
         (is (= :unissued-admission (:reason (refusal #(admission/install-admitted! {:status :admitted})))))
         (is (zero? @acquire-count)))))))

(defn- check-fixture-admission! [options]
  (let [candidate (boot/prepare-candidate! options)
        floor (requirements/describe!)
        ;; A fixture assessment, scoped to the real prepared artifact and
        ;; options. No claim about a native run or the forty duties.
        assessment {:binding (select-keys candidate [:report :receipt])
                    :requirements floor :missing #{} :unexpected #{}
                    :candidate-blockers {:profile :operational-release-qualification-required}}
        current (atom assessment)
        current! #(deref current)
        qualify! (atom fixture-qualification)
        issue! #(#'admission/issue! scope current! (fn [a] (@qualify! a)) options)
        consume! #(#'admission/consume! scope %)]
    (is (= :qualification-incomplete (:reason (refusal #(#'admission/issue! scope current! (constantly nil) options)))))
    (let [handle (issue!)]
      (is (= :wrong-admission-scope (:reason (refusal #(admission/install-admitted! handle)))))
      (swap! current assoc :missing #{[:packet 60]})
      (is (= :candidate-changed (:reason (refusal #(consume! handle)))))
      (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
      (reset! current assessment))
    (let [handle (issue!)]
      (reset! qualify! (constantly nil))
      (is (= :qualification-incomplete (:reason (refusal #(consume! handle)))))
      (reset! qualify! fixture-qualification))
    (let [handle (issue!) owner (consume! handle)
          system (:system owner) worker (get system managed/handle-key)]
      (try
        (is (= :selected-private-installation-matched (:status (boot/read-private-installation! owner))))
        (is (= 503 (:status ((:biff.ring/handler system) {:request-method :get :uri "/claim-assets/runtime.js"}))))
        (is (= :waiting-for-activation (:status (lifecycle/status worker))))
        (is (zero? (:cycles (lifecycle/status worker))))
        (is (= :unissued-admission (:reason (refusal #(consume! handle)))))
        (finally (boot/stop! owner))))))

(deftest fixture-admission-is-scoped-current-and-single-use
  (with-redefs-fn
    {#'recovery/check-source-owned-boot! (fn [options & _] (check-fixture-admission! options))}
    #(recovery/check-source-owned-claim-startup-with-recorded-artifact!)))
