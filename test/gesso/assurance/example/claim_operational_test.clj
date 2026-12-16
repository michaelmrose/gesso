(ns gesso.assurance.example.claim-operational-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-candidate-evidence :as candidate]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-operational :as operational]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.live.application-preflight.fixture :as fixture]))

(deftest bound-startup-options
  (fixture/with-temp-dir
   (fn [dir]
     (let [bound {:binding {:artifact-binding {:path "claim.js"}}
                  :plan {:selection {:operational-supplement {}}}}
           forbidden (fn [& _] (throw (AssertionError. "Unexpected deployment effect")))
           policy {:submission-mode! forbidden :may-disclose? forbidden}
           host (zipmap [:principal-fn :may-read? :may-claim? :csrf-for :authorize-request? :observe!]
                        (repeat forbidden))
           options (operational/startup-options! dir bound policy host)
           prepared (boot/prepare-backbone! options)]
       (fixture/record-artifact! (:backbone prepared) (:artifact-path options))
       (let [{:keys [report prepared]} (boot/prepare-candidate! options)]
         (is (= :selected-checks-passed-only (:status report)))
         (is (= :none (:authority report)))
         (is (identical? (:executor options)
                         (get-in prepared [:backbone :execution-assembly :server :operations :request/claim :execute!]))))
       (doseq [path ["../claim.js" "/tmp/claim.js" nil]]
         (is (= :invalid-operational-artifact
                (:reason (fixture/error-data
                          #(operational/startup-options! dir (assoc-in bound [:binding :artifact-binding :path] path)
                                                         policy host))))))
       (doseq [bad [(dissoc host :may-read?) (assoc host :executor forbidden)
                    (assoc host :artifact-path "other.js") (assoc host :admission nil)]]
         (is (= :invalid-claim-host
                (:reason (fixture/error-data #(operational/startup-options! dir bound policy bad))))))
       (spit (:artifact-path options) "changed")
       (is (= :candidate/browser-artifact
              (:candidate-requirement (fixture/error-data #(boot/prepare-candidate! options)))))))))

(deftest submission-keeps-the-original-floor
  (let [floor (requirements/describe!)
        jobs (:required-supplement-jobs floor)
        binding {:run-id "selected"}
        current {:binding binding :execution-summary {:combined-selected {:required-supplement-jobs jobs}}}
        key-for #(str (namespace %) "-" (name %))
        markers (into {} (for [job jobs] [(key-for job) [{:job-id job :binding binding :reports {}}]]))
        assemble #(#'operational/evidence-inputs %1 "/checkout" %2)
        {:keys [submitted unresolved] :as inputs} (assemble current markers)
        report (requirements/assess-submission! current "/checkout" markers submitted)
        id [:packet 11]
        job :operational-job/reservation-installed
        key (key-for job)
        row (first (markers key))]
    (is (= (:required-evidence floor) (into (set (keys submitted)) (keys unresolved))))
    (is (= (set (map #(vector :writer-premise %) (keys (:writer-premises floor))))
           (set (keys unresolved)) (:missing report)))
    (is (= #{job :operational-job/claim-orders} (get-in inputs [:jobs id])))
    (is (= :current-selected-observation (get-in report [:observation-dispositions id])))
    (is (= :reference-only (get-in report [:observation-dispositions [:packet 61]])))
    (is (= "gesso.assurance.example.claim-profile-run/managed-inventory!" (submitted [:packet 61])))
    (is (= :reference-only (get-in report [:observation-dispositions [:source-duty :role-knowledge]])))
    ;; A marker label alone cannot establish the Reservation lifecycle.
    (is (= :unmatched-job (get-in report [:observation-dispositions [:source-duty :reservation-initializer]])))
    (is (= :none (:release-authority report)))
    (doseq [[rows why] [[[] :missing] [[row row] :ambiguous]
                        [[(assoc row :binding {})] :wrong-binding]
                        [[(assoc row :job-id :other/job)] :wrong-job]]]
      (let [result (assemble current (assoc markers key rows))]
        (is (not (contains? (:submitted result) id)))
        (is (= why (get-in result [:unresolved id job])))
        (is (= why (get-in result [:unresolved [:source-duty :reservation-initializer] job])))))
    (is (= :blocked
           (get-in (assemble (assoc-in current [:execution-summary :combined-selected :supplement-job-blockers job]
                                       :failed) markers)
                   [:unresolved id job])))))

(deftest missing-execution-cannot-supply-writer-references
  (let [options {:source-id "unobserved"}
        candidate {:binding {:run-id "unobserved"}}
        result (with-redefs [operational/startup-options! (constantly options)
                             candidate/assess! (fn [_ _ _ supplied]
                                                 (is (identical? options supplied))
                                                 candidate)]
                 (operational/assess-operational! "." {} {} {} {}))
        writers (filter #(= :writer-premise (first %)) (keys (:unresolved result)))]
    (is (= 5 (count writers)))
    (is (= {:managed-execution 4 :writer-dependencies 1}
           (frequencies (map (:unresolved result) writers))))
    (is (every? (get-in result [:assessment :missing]) writers))
    (is (= (:submitted result) (get-in result [:assessment :submitted-evidence])))
    (is (= :not-issued (get-in result [:assessment :candidate-admission])))))
