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
        admit #(admission/admit-operational! nil nil nil {} {})]
    (try
      (with-redefs-fn {#'custody/provisioned config
                       #'evidence/assess-operational-admission! (fn [& _] @current)
                       #'boot/install-private! (fn [& _] (swap! acquisitions inc))}
        (fn []
          (is (nil? (custody/qualify! assessment)))
          (write-decision! pair path record)
          (is (= :independently-qualified (:workspace-custody (custody/qualify! assessment))))
          (let [error (refusal admit)]
            (is (= :qualification-incomplete (:reason error)))
            (is (= :independently-qualified (:workspace-custody error)))
            (is (= #{} (:qualified-duties error))))
          (doseq [changed [(assoc assessment :origin "/another")
                           (assoc-in assessment [:binding :run-id] "other")
                           (assoc-in assessment [:candidate-evidence :collected-attempt :attempt-input :receipts 0 :id] "other")
                           (assoc-in assessment [:retained-workspaces :workspaces 0 :mountpoint] "/other")
                           (assoc-in assessment [:worker-records :namespace-execution-observations :status] :incomplete)]]
            (reset! current changed)
            (is (nil? (custody/qualify! changed)))
            (is (= :unqualified (:workspace-custody (refusal admit)))))
          (reset! current assessment)
          (doseq [changed [(assoc record :valid-until (str (.minusSeconds now 1)))
                           (assoc record :issued-at (str (.plusSeconds now 60)))
                           (update record :observations disj :descendant-termination)
                           (assoc record :qualified-duties #{[:packet 61] [:packet 62]})]]
            (write-decision! pair path changed)
            (is (nil? (custody/qualify! assessment))))
          (write-decision! foreign path record)
          (is (nil? (custody/qualify! assessment)))
          (write-decision! pair path record)
          (spit path "\n" :append true)
          (is (nil? (custody/qualify! assessment)))
          (write-decision! pair path record)
          (with-redefs-fn {#'custody/provisioned {}} #(is (nil? (custody/qualify! assessment))))
          (is (= 0 @acquisitions))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))
