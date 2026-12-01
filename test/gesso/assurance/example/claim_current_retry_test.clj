(ns gesso.assurance.example.claim-current-retry-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-profile-managed-inventory-test :as inventory]
            [gesso.assurance.example.claim-profile-retry-test :as historical]
            [gesso.assurance.example.claim-profile-run-test :as fixture]
            [gesso.assurance.example.claim-profile-retry :as retry]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-profile-selection :as selection]
            [gesso.assurance.example.claim-release-evidence :as release]
            [gesso.live.application-preflight.fixture :as temp]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]
            [gesso.live.outbox.claim-semantic-fixture :as claim]
            [gesso.model.inductive-plan :as induction]))

(defn- id [n] (format "00000000-0000-0000-0000-%012d" n))

(deftest current-retry-preserves-only-original-scoped-observations
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           requirements historical/requirements
           subject historical/subject
           startup :claim-job/startup
           path "target/claim.js"
           file (io/file root path)
           browser (entrypoint/compile-browser-assembly! (boot/browser-declaration))
           write! (fn [text]
                    (.mkdirs (.getParentFile file))
                    (spit file text)
                    (build/record-generated-artifact! browser (str file)))
           _ (write! "/* original */")
           plan (selection/freeze! (assoc fixture/request :artifact-path path
                                         :selected-job-ids #{requirements subject startup}))
           original (run/bind-checkout! plan (id 1) root)
           recover #(retry/recover! original root %1 (id %2))]
       (with-redefs [fixture/root root]
         (let [failed (#'historical/attempt original {requirements 0 subject 7} true)
               first (recover [failed] 2)
               repaired (#'historical/attempt (:next-run first) {subject 0} true)
               second (recover [failed repaired] 3)]
           (is (= #{subject startup} (:retry-job-ids first)))
           (is (= #{startup} (:retry-job-ids second)))
           (is (= (:binding original) (get-in second [:jobs requirements :binding])))
           (is (= (:binding repaired) (get-in second [:jobs subject :binding])))
           (is (= :none (:authority second)))
           ;; The new receipt is valid, but it is not the original artifact.
           (write! "/* changed */")
           (is (= :stale-retry-origin (:reason (temp/error-data #(recover [failed repaired] 3)))))
           (let [fresh (run/bind-checkout! plan (id 4) root)]
             (is (not= (:binding original) (:binding fresh)))
             (is (thrown? clojure.lang.ExceptionInfo
                          (retry/recover! fresh root [failed] (id 5))))
             (let [fresh-attempt (#'historical/attempt fresh {requirements 0 subject 0} true)
                   fresh-history (retry/recover! fresh root [fresh-attempt] (id 5))]
               (is (= #{startup} (:retry-job-ids fresh-history)))
               (is (= (:binding fresh) (get-in fresh-history [:jobs requirements :binding])))
               (is (= (:binding fresh) (get-in fresh-history [:jobs subject :binding])))))
           (write! "/* original */")
           (is (= second (recover [failed repaired] 3)))
           (spit (io/file root "tracked") "different checkout")
           (is (= :unclean-or-foreign-checkout (:reason (temp/error-data #(recover [failed repaired] 3)))))
           (#'inventory/commit! root)
           (is (= :stale-retry-origin (:reason (temp/error-data #(recover [failed repaired] 3)))))))))))

(deftest release-refuses-historical-induction-registration
  (temp/with-temp-dir
   (fn [dir]
     (let [root (#'inventory/checkout! dir)
           path "target/claim.js"
           file (io/file root path)
           _ (.mkdirs (.getParentFile file))
           _ (spit file "/* diagnostic artifact */")
           _ (build/record-generated-artifact!
              (entrypoint/compile-browser-assembly! (boot/browser-declaration)) (str file))
           plan (selection/freeze! (assoc fixture/request :artifact-path path
                                         :selected-job-ids #{:claim-job/startup}))
           r (run/bind-checkout! plan (id 1) root)
           old (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           prior (induction/build-inductive-mapped-admission! old)
           current (claim/physical-mapped-admission-source (claim/bound-inductive-source!))
           current-admission (induction/build-inductive-mapped-admission! current)
           calls (atom [])
           options {:executor #(swap! calls conj %) :principal-fn (constantly temp/trusted-principal)
                    :may-read? (constantly true) :may-claim? (constantly true)
                    :csrf-for (constantly "token") :mapped-source current
                    :artifact-path (str file)}]
       (with-redefs [fixture/root root]
         (let [attempt (#'historical/attempt r {} false)
               err (temp/error-data #(release/assess-activation! root r attempt (assoc options :admission prior)))
               result (release/assess-activation! root r attempt (assoc options :admission current-admission))]
           (is (= :candidate/current-induction (:candidate-requirement err)))
           (is (= :changed-mapped-admission-registration (:reason err)))
           (is (= :not-examined (get-in err [:candidate-report :requirements :candidate/browser-artifact])))
           (is (= :blocked (:status result)))
           (is (= :none (:release-authority result)))
           (is (= :checked (get-in result [:candidate-evidence :candidate :requirements :candidate/current-induction])))
           (is (nil? (:installation-evidence result)))
           (is (empty? @calls))))))))
