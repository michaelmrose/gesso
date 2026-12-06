(ns gesso.assurance.example.claim-managed-custody-qualification-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-boot :as boot])
  (:import [java.nio.file Files]
           [java.nio.charset StandardCharsets]
           [java.security KeyPairGenerator Signature]
           [java.time Instant]
           [java.util Base64]))

(defn- key-pair [] (.generateKeyPair (KeyPairGenerator/getInstance "Ed25519")))
(defn- key-config [pair path]
  {:key (.encodeToString (Base64/getEncoder) (.getEncoded (.getPublic pair)))
   :decision (str path)})

(defn- write-decision! [pair path record]
  (let [bytes (.getBytes (pr-str record) StandardCharsets/UTF_8)
        signer (Signature/getInstance "Ed25519")]
    (.initSign signer (.getPrivate pair))
    (.update signer bytes)
    (with-open [out (io/output-stream path)] (.write out bytes))
    (with-open [out (io/output-stream (str path ".sig"))] (.write out (.sign signer)))))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest signed-managed-custody-is-scoped-and-cannot-open-admission
  ;; Real signature verification and production admission consumer, with
  ;; synthetic observations and a test-only owner key, NOT native custody.
  (let [dir (.toFile (Files/createTempDirectory "gesso-custody-" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (io/file dir "decision.edn")
        pair (key-pair)
        foreign (key-pair)
        now (Instant/now)
        source {:ygg-run-id "fixture"}
        assessment {:origin "/fixture" :binding {:revision "fixture" :run-id "one"}
                    :collection-evidence {:status :managed-recollected :managed-source source
                                          :boundary {:workspace :not-observed}}
                    :candidate-evidence {:collected-attempt {:attempt-input {:managed-source source :receipts [{:id "a"}]}}}
                    :retained-workspaces {:status :current-mounts-matched :workspaces [{:mountpoint "/fixture/clone"}]}
                    :worker-records {:status :terminal-records-matched
                                     :supervisor-observations {:status :wrapper-records-matched}
                                     :native-observations {:status :boundary-records-matched}
                                     :zfs-observations {:status :dataset-records-matched}
                                     :namespace-observations {:status :phase-pairs-matched}
                                     :namespace-execution-observations {:status :dispatch-records-matched}}
                    :requirements {:required-evidence #{[:packet 61] [:packet 62]}}
                    :candidate-blockers {:profile :operational-release-qualification-required :workspace :not-observed}}
        record {:format :gesso.assurance/managed-custody-decision-v1
                :subject (#'custody/subject assessment) :decision :accepted
                :observations #{:historical-workspace-custody :worker-confinement :descendant-termination}
                :issued-at (str (.minusSeconds now 10)) :valid-until (str (.plusSeconds now 600))}
        config (key-config pair path)
        current (atom assessment)
        acquisitions (atom 0)
        request #(admission/request-managed-custody-review! nil nil nil {} {})
        admit #(admission/admit-operational! nil nil nil {} {})]
    (try
      (with-redefs-fn {#'custody/provisioned config
                       #'evidence/assess-operational-admission! (fn [& _] @current)
                       #'boot/install-private! (fn [& _] (swap! acquisitions inc))}
        (fn []
          (is (= {:workspace-custody :unqualified :custody-refusal :decision-unreadable}
                 (custody/qualify! assessment)))
          (is (= :decision-unreadable (:custody-refusal (refusal admit))))
          (let [review (request)]
            (is (= {:decision-format (:format record)
                    :subject (:subject record)
                    :required-observations (:observations record)
                    :status :independent-review-required :authority :none} review))
            (is (not (contains? review :decision)))
            (is (= :decision-unreadable (:custody-refusal (refusal admit))))
            ;; Only the test owner creates the accepted decision after review.
            (write-decision! pair path
                             (assoc record :subject (:subject review)
                                    :observations (:required-observations review))))
          (is (= :independently-qualified (:workspace-custody (custody/qualify! assessment))))
          (let [error (refusal admit)]
            (is (= :qualification-incomplete (:reason error)))
            (is (= :independently-qualified (:workspace-custody error)))
            (is (= #{} (:qualified-duties error)))
            (is (not (contains? error :custody-refusal))))
          (doseq [[changed reason]
                  [[(assoc assessment :origin "/another") :subject-mismatch]
                   [(assoc-in assessment [:binding :run-id] "other") :subject-mismatch]
                   [(assoc-in assessment [:candidate-evidence :collected-attempt :attempt-input :receipts 0 :id] "other") :subject-mismatch]
                   [(assoc-in assessment [:retained-workspaces :workspaces 0 :mountpoint] "/other") :subject-mismatch]
                   [(assoc-in assessment [:worker-records :namespace-execution-observations :status] :incomplete) :ineligible-assessment]]]
            (reset! current changed)
            (is (= {:workspace-custody :unqualified :custody-refusal reason}
                   (custody/qualify! changed)))
            (let [error (refusal admit)]
              (is (= :qualification-incomplete (:reason error)))
              (is (= :unqualified (:workspace-custody error)))
              (is (= reason (:custody-refusal error)))
              (is (= #{} (:qualified-duties error)))))
          (reset! current assessment)
          (doseq [changed [(assoc assessment :missing #{[:packet 61]})
                           (assoc assessment :unexpected #{[:packet 999]})
                           (assoc-in assessment [:blockers :evidence-subject-mismatches]
                                     {[:packet 61] :wrong-candidate-binding})
                           (assoc-in assessment [:collection-evidence :boundary :workspace] :rechecked)]]
            (reset! current changed)
            (is (= :candidate-incomplete (:reason (refusal request)))))
          (reset! current (assoc-in assessment [:worker-records :status] :incomplete))
          (is (thrown? clojure.lang.ExceptionInfo (request)))
          (reset! current assessment)
          (let [calls (atom 0)]
            (with-redefs [evidence/assess-operational-admission!
                          (fn [& _] (if (= 1 (swap! calls inc)) assessment
                                        (assoc assessment :origin "/successor")))]
              (is (= :candidate-changed (:reason (refusal request))))
              (is (= 2 @calls))))
          (doseq [[changed reason]
                  [[(assoc record :valid-until (str (.minusSeconds now 1))) :decision-expired]
                   [(assoc record :issued-at (str (.plusSeconds now 60))) :decision-not-yet-valid]
                   [(assoc record :issued-at "not-an-instant") :invalid-decision-time]
                   [(assoc record :valid-until nil) :invalid-decision-time]
                   [(update record :observations disj :descendant-termination) :invalid-decision-record]
                   [(assoc record :qualified-duties #{[:packet 61] [:packet 62]}) :invalid-decision-record]]]
            (write-decision! pair path changed)
            (is (= {:workspace-custody :unqualified :custody-refusal reason}
                   (custody/qualify! assessment)))
            (is (= reason (:custody-refusal (refusal admit)))))
          (write-decision! foreign path record)
          (is (= :signature-mismatch (:custody-refusal (custody/qualify! assessment))))
          (write-decision! pair path record)
          (spit path "\n" :append true)
          (is (= :signature-mismatch (:custody-refusal (custody/qualify! assessment))))
          (write-decision! pair path record)
          (io/delete-file (str path ".sig"))
          (is (= :signature-unreadable (:custody-refusal (refusal admit))))
          (spit (str path ".sig") "short")
          (is (= :invalid-signature-length (:custody-refusal (refusal admit))))
          (write-decision! pair path record)
          (doseq [[provision reason]
                  [[{} :public-key-not-provisioned]
                   [(dissoc config :decision) :decision-not-provisioned]
                   [(assoc config :key "invalid-base64!") :invalid-public-key]
                   [(assoc config :decision "relative.edn") :invalid-decision-path]]]
            (with-redefs-fn {#'custody/provisioned provision}
              #(do (is (= {:workspace-custody :unqualified :custody-refusal reason}
                          (custody/qualify! assessment)))
                   (is (= reason (:custody-refusal (refusal admit)))))))
          (is (= :independently-qualified (:workspace-custody (custody/qualify! assessment))))
          (is (= 0 @acquisitions))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))
