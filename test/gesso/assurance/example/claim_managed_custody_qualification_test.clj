(ns gesso.assurance.example.claim-managed-custody-qualification-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-managed-custody-qualification :as custody]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-release-evidence :as evidence]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.operational-release-requirements :as requirements])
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
        source {:ygg-run-id "fixture" :preflight {:completed-at (str (.minusSeconds now 100))}}
        assessment {:origin "/fixture" :binding {:revision "fixture" :run-id "one"}
                    :collection-evidence {:status :managed-recollected :managed-source source
                                          :boundary {:workspace :not-observed}}
                    :candidate-evidence {:collected-attempt {:attempt-input {:managed-source source :receipts [{:id "a" :completed-at (str (.minusSeconds now 80))}]}}}
                    :retained-workspaces {:status :current-mounts-matched :workspaces [{:mountpoint "/fixture/clone"}]}
                    :worker-records {:status :terminal-records-matched
                                     :supervisor-observations {:status :wrapper-records-matched
                                                               :phases [{:exit-observed-at (str (.minusSeconds now 60))}]}
                                     :native-observations {:status :boundary-records-matched
                                                           :phases [{:retired-at (str (.minusSeconds now 40))}]}
                                     :zfs-observations {:status :dataset-records-matched
                                                        :phases [{:retired-at (str (.minusSeconds now 30))}]}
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
                   [(assoc record :issued-at (str (.minusSeconds now 90))) :decision-before-managed-retirement]
                   [(assoc record :issued-at (str (.minusSeconds now 70))) :decision-before-managed-retirement]
                   [(assoc record :issued-at (str (.minusSeconds now 50))) :decision-before-managed-retirement]
                   [(assoc record :issued-at (str (.minusSeconds now 35))) :decision-before-managed-retirement]
                   [(assoc record :issued-at "not-an-instant") :invalid-decision-time]
                   [(assoc record :valid-until nil) :invalid-decision-time]
                   [(update record :observations disj :descendant-termination) :invalid-decision-record]
                   [(assoc record :qualified-duties #{[:packet 61] [:packet 62]}) :invalid-decision-record]]]
            (write-decision! pair path changed)
            (is (= {:workspace-custody :unqualified :custody-refusal reason}
                   (custody/qualify! assessment)))
            (is (= reason (:custody-refusal (refusal admit)))))
          ;; A correctly signed subject with a missing retirement timestamp
          ;; cannot establish temporal consistency, even if a status matches.
          (doseq [changed [(assoc-in assessment [:worker-records :supervisor-observations :phases] [])
                           (update-in assessment [:worker-records :native-observations :phases 0] dissoc :retired-at)
                           (assoc-in assessment [:worker-records :zfs-observations :phases 0 :retired-at] "invalid")]]
            (write-decision! pair path (assoc record :subject (#'custody/subject changed)))
            (is (= :decision-before-managed-retirement (:custody-refusal (custody/qualify! changed)))))
          (write-decision! pair path (assoc record :issued-at (str (.minusSeconds now 30))))
          (is (= :independently-qualified (:workspace-custody (custody/qualify! assessment))))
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

(deftest qualify-only-complete-current-portable-corpus
  ;; Synthetic recollection/custody isolates the production duty consumer.
  ;; The adjacent test independently exercises the real Ed25519 verifier.
  (let [report-var (requiring-resolve 'gesso.assurance.operational-portable-rules/required-report)
        report (assoc @report-var :jvm-summary {:test 1 :pass 1 :fail 0 :error 0}
                      :node-summary {:test 1 :pass 1 :fail 0 :error 0})
        job :operational-job/portable-rules
        binding {:run-id "fixture"}
        row {:binding binding :job-id job :reports {:portable report}}
        marker-path [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                     "operational-job-portable-rules"]
        exit-path [:candidate-evidence :collected-attempt :operational-exits :jobs job]
        assessment (-> {:binding binding
                        :requirements {:required-evidence #{[:packet 5] [:packet 62]}}
                        :candidate-evidence {:binding binding :collected-attempt {:binding binding}
                                             :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                    :required-supplement-jobs #{job}
                                                                                    :supplement-job-blockers {}}}}}
                       (assoc-in marker-path [row])
                       (assoc-in exit-path {:correlation :correlated-exit :receipt-status :passed
                                            :observation-report :matched}))
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)
        ids @(requiring-resolve 'gesso.assurance.operational-rule-readers/required-test-ids)
        readers {:scope :reviewed-rule-reader-regressions-v1
                 :tests (zipmap ids (repeat {:test 1 :pass 1 :fail 0 :error 0}))}
        reader-path (into marker-path [0 :reports :portable :reader-regressions])
        both (-> assessment (update-in [:requirements :required-evidence] conj [:packet 3])
                 (assoc-in reader-path readers))]
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})]
      (is (= #{[:packet 5]} (qualify assessment)))
      (is (= #{[:packet 3] [:packet 5]} (qualify both)))
      (is (= #{[:packet 5]} (qualify (update-in both reader-path dissoc :tests))))
      (is (= #{[:packet 5]} (qualify (update-in both (conj reader-path :tests) dissoc (first ids)))))
      (is (= #{} (qualify (assoc-in both (into marker-path [0 :binding]) {:run-id "other"}))))
      (is (= #{[:packet 3]} (qualify (assoc-in both [:requirements :required-evidence] #{[:packet 3]}))))
      (doseq [changed [(assoc-in assessment marker-path [])
                       (assoc-in assessment marker-path [row row])
                       (assoc-in assessment (into marker-path [0 :binding]) {:run-id "other"})
                       (assoc-in assessment (into marker-path [0 :reports :portable :case-count]) 1026)
                       (assoc-in assessment (into marker-path [0 :reports :portable :node-summary :error]) 1)
                       (assoc-in assessment (conj exit-path :receipt-status) :failed)
                       (assoc-in assessment [:candidate-evidence :execution-summary :combined-selected :supplement-job-blockers job] :failed)
                       (assoc-in assessment [:candidate-evidence :execution-summary :combined-selected :status] :blocked)
                       (assoc-in assessment [:requirements :required-evidence] #{[:packet 62]})]]
        (is (= #{} (qualify changed)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment)))
      (is (= #{} (qualify both))))))

(deftest qualify-original-semantic-inventory-only-on-current-reviewed-evidence
  (let [success {:test 1 :pass 1 :fail 0 :error 0}
        reader-ids @(requiring-resolve 'gesso.assurance.operational-rule-readers/required-test-ids)
        semantic-ids @(requiring-resolve 'gesso.assurance.operational-semantic-inventory/required-test-ids)
        report (assoc @(requiring-resolve 'gesso.assurance.operational-portable-rules/required-report)
                      :jvm-summary success :node-summary success
                      :reader-regressions {:scope :reviewed-rule-reader-regressions-v1
                                           :tests (zipmap reader-ids (repeat success))}
                      :semantic-inventory {:scope :reviewed-semantic-inventory-v1
                                           :source-fingerprint "source" :inventory-fingerprint "inventory"
                                           :tests (zipmap semantic-ids (repeat success))})
        binding {:run-id "fixture" :operational-source-fingerprint "source"
                 :operational-inventory-fingerprint "inventory"}
        job :operational-job/portable-rules
        marker-path [:candidate-evidence :collected-attempt :attempt-input :operational-markers
                     "operational-job-portable-rules"]
        report-path (into marker-path [0 :reports :portable])
        semantic-path (conj report-path :semantic-inventory)
        assessment {:binding binding
                    :requirements {:required-evidence #{[:packet 1] [:packet 3] [:packet 5]
                                                        [:source-duty :supported-public-constructors]}
                                   :source-inventory-fingerprint "source"
                                   :operational-inventory-fingerprint "inventory"}
                    :candidate-evidence {:binding binding
                                         :source-inventory-evidence {:status :description-matched :fingerprint "source"
                                                                     :missing #{} :unexpected #{} :mismatched #{}}
                                         :collected-attempt {:binding binding
                                                             :attempt-input {:operational-markers {"operational-job-portable-rules"
                                                                                                   [{:binding binding :job-id job :reports {:portable report}}]}}
                                                             :operational-exits {:jobs {job {:correlation :correlated-exit :receipt-status :passed
                                                                                            :observation-report :matched}}}}
                                         :execution-summary {:combined-selected {:status :selected-checks-passed-only
                                                                                :required-supplement-jobs #{job}
                                                                                :supplement-job-blockers {}}}}}
        qualify #(-> (#'admission/qualify-operational! %) :qualified-duties)]
    (is (= 200 (count semantic-ids)))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :independently-qualified})]
      (is (= #{[:packet 1] [:packet 3] [:packet 5]} (qualify assessment)))
      (doseq [bad [(update-in assessment report-path dissoc :semantic-inventory)
                   (assoc-in assessment (conj semantic-path :source-fingerprint) "foreign")
                   (assoc-in assessment (conj semantic-path :inventory-fingerprint) "foreign")
                   (update-in assessment (conj semantic-path :tests) dissoc (first semantic-ids))
                   (assoc-in assessment (into semantic-path [:tests (first semantic-ids) :pass]) 0)
                   (assoc-in assessment [:requirements :operational-inventory-fingerprint] "foreign")
                   (assoc-in assessment [:requirements :source-inventory-fingerprint] "foreign")
                   (assoc-in assessment [:candidate-evidence :source-inventory-evidence :missing] #{:omitted})
                   (assoc-in assessment [:candidate-evidence :source-inventory-evidence :fingerprint] "foreign")]]
        (is (= #{[:packet 3] [:packet 5]} (qualify bad))))
      (is (= #{[:packet 5]} (qualify (update-in assessment report-path dissoc :reader-regressions)))))
    (with-redefs [custody/qualify! (constantly {:workspace-custody :unqualified})]
      (is (= #{} (qualify assessment))))))


(deftest signed-deployment-review-is-exact-and-prefix-only
  (let [dir (.toFile (Files/createTempDirectory "gesso-deployment-review-" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (io/file dir "decision.edn")
        pair (key-pair)
        foreign (key-pair)
        now (Instant/now)
        floor (requirements/describe!)
        duties (into #{} (filter #(= :writer-premise (first %))) (:required-evidence floor))
        subject {:completed-at (str (.minusSeconds now 20))
                 :binding {:run-id "one"}
                 :active-owner {:activation {:worker-ref "worker"}}
                 :completion {:witness {:journal-id "journal"}}
                 :required-evidence (:required-evidence floor)
                 :required-writer-premises (:writer-premises floor)
                 :matched-writer-premises duties}
        review {:status :independent-review-required :subject subject
                :continuous-isolation :not-established :release-authority :none
                :operational-completion :not-issued :certificate :not-issued}
        record {:format custody/completion-decision-format :subject subject
                :decision :accepted :review-scope custody/completion-review-scope
                :observations duties :issued-at (str (.minusSeconds now 10))
                :valid-until (str (.plusSeconds now 600))}
        config (key-config pair path)
        current (atom review)
        read-count (atom 0)
        approve #(admission/approve-operational-completion! :owner)]
    (try
      (with-redefs-fn {#'custody/deployment-provisioned config
                       #'admission/request-operational-completion-review!
                       (fn [_] (swap! read-count inc) @current)}
        (fn []
          (is (= :decision-unreadable (:custody-refusal (refusal approve))))
          (write-decision! pair path record)
          (reset! read-count 0)
          (let [result (approve)]
            (is (= 2 @read-count))
            (is (= :independent-completion-review-matched (:status result)))
            (is (= :independently-approved (get-in result [:deployment-approval :deployment-review])))
            (is (= :not-established (:continuous-isolation result)))
            (is (= :none (:release-authority result)))
            (is (= :not-issued (:operational-completion result) (:certificate result))))
          (doseq [[changed reason]
                  [[(assoc record :format :gesso.assurance/managed-custody-decision-v1) :invalid-decision-record]
                   [(assoc record :review-scope :one-owned-generation-from-acquisition-through-close) :invalid-decision-record]
                   [(assoc record :observations (disj duties (first duties))) :invalid-decision-record]
                   [(assoc-in record [:subject :active-owner :activation :worker-ref] "other") :subject-mismatch]
                   [(assoc-in record [:subject :completion :witness :journal-id] "other") :subject-mismatch]
                   [(assoc record :issued-at (str (.minusSeconds now 30))) :decision-before-completion]
                   [(assoc record :issued-at (str (.plusSeconds now 60))) :decision-not-yet-valid]
                   [(assoc record :valid-until (str (.minusSeconds now 1))) :decision-expired]]]
            (write-decision! pair path changed)
            (is (= reason (:custody-refusal (refusal approve))) reason))
          (write-decision! foreign path record)
          (is (= :signature-mismatch (:custody-refusal (refusal approve))))
          (write-decision! pair path record)
          (spit path "\n" :append true)
          (is (= :signature-mismatch (:custody-refusal (refusal approve))))
          (write-decision! pair path record)
          (reset! current (update-in review [:subject :matched-writer-premises] disj (first duties)))
          (is (= :writer-premises-mismatch (:custody-refusal (refusal approve))))
          (reset! current review)
          ;; A different observation or approval during consumption must refuse.
          (reset! read-count 0)
          (with-redefs-fn {#'admission/request-operational-completion-review!
                           (fn [_] (if (= 1 (swap! read-count inc)) review
                                     (assoc-in review [:subject :binding :run-id] "changed")))}
            #(is (= :completion-review-changed (:reason (refusal approve)))))
          (reset! read-count 0)
          (with-redefs-fn {#'admission/request-operational-completion-review!
                           (fn [_] (when (= 2 (swap! read-count inc))
                                     (io/delete-file (str path ".sig"))) review)}
            #(is (= :deployment-decision-changed (:reason (refusal approve)))))
          (write-decision! pair path record)
          (with-redefs-fn {#'custody/deployment-provisioned {}}
            #(is (= :public-key-not-provisioned (:custody-refusal (refusal approve)))))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))

(deftest signed-closed-deployment-review-is-exact-and-full-interval
  (let [dir (.toFile (Files/createTempDirectory "gesso-closed-review-" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (io/file dir "closed.edn")
        prefix-path (io/file dir "prefix.edn")
        pair (key-pair)
        foreign (key-pair)
        now (Instant/now)
        at #(str (.plusSeconds now %))
        floor (requirements/describe!)
        duties (into #{} (filter #(= :writer-premise (first %))) (:required-evidence floor))
        subject {:active-prefix {:completed-at (at -60)
                                 :active-owner {:activation {:source-id "source" :worker-ref "worker"}}
                                 :completion {:witness {:journal-id "journal"}}
                                 :required-evidence (:required-evidence floor)
                                 :required-writer-premises (:writer-premises floor)
                                 :matched-writer-premises duties}
                 :prefix-approval {:deployment-review :independently-approved
                                   :review-scope custody/completion-review-scope
                                   :trust-premise :independently-provisioned-deployment-owner
                                   :issued-at (at -50) :valid-until (at -20)}
                 :retirement {:status :selected-drain-and-close-observed
                              :source-id "source" :worker-ref "worker"
                              :began-at (at -40) :closed-at (at -30)
                              :worker-status :stopped :http-admission :closed
                              :listener :drained :live :closed :native-stop :returned}}
        review {:status :closed-deployment-review-required :subject subject
                :continuous-isolation :not-established :release-authority :none
                :operational-completion :not-issued :certificate :not-issued}
        record {:format custody/closed-decision-format :subject subject
                :decision :accepted :review-scope custody/closed-review-scope
                :observations duties :issued-at (at -10) :valid-until (at 600)}
        config (assoc (key-config pair prefix-path) :closed-decision (str path))
        current (atom review)
        approve #(admission/approve-operational-closed-review! :owner)]
    (try
      (with-redefs-fn {#'custody/deployment-provisioned config
                       #'admission/request-operational-closed-review! (fn [_] @current)}
        (fn []
          ;; The active-prefix file cannot substitute for the closed decision.
          (write-decision! pair prefix-path record)
          (is (= :decision-unreadable (:custody-refusal (refusal approve))))
          (write-decision! pair path record)
          (let [result (approve)]
            (is (= :independent-closed-review-matched (:status result)))
            (is (= :independently-qualified (:continuous-isolation result)))
            (is (= duties (:qualified-writer-premises result)))
            (is (= custody/closed-review-scope (get-in result [:closed-deployment-approval :review-scope])))
            (is (= :none (:release-authority result)))
            (is (= :not-issued (:operational-completion result) (:certificate result))))
          (doseq [[changed reason]
                  [[(assoc record :format custody/completion-decision-format) :invalid-decision-record]
                   [(assoc record :review-scope custody/completion-review-scope) :invalid-decision-record]
                   [(assoc record :observations (disj duties (first duties))) :invalid-decision-record]
                   [(assoc-in record [:subject :retirement :worker-ref] "foreign") :subject-mismatch]
                   [(assoc-in record [:subject :active-prefix :completion :witness :journal-id] "foreign") :subject-mismatch]
                   [(assoc record :issued-at (at -31)) :decision-before-close]
                   [(assoc record :issued-at (at 30)) :decision-not-yet-valid]
                   [(assoc record :valid-until (at -1)) :decision-expired]]]
            (write-decision! pair path changed)
            (is (= reason (:custody-refusal (refusal approve))) reason))
          (write-decision! foreign path record)
          (is (= :signature-mismatch (:custody-refusal (refusal approve))))
          (write-decision! pair path record)
          (spit path "\n" :append true)
          (is (= :signature-mismatch (:custody-refusal (refusal approve))))
          (doseq [[bad reason]
                  [[(assoc-in subject [:retirement :worker-ref] "foreign") :closed-witness-mismatch]
                   [(assoc-in subject [:retirement :native-stop] :failed) :closed-witness-mismatch]
                   [(assoc-in subject [:retirement :listener] :not-selected) :closed-witness-mismatch]
                   [(assoc-in subject [:retirement :closed-at] (at -41)) :invalid-closed-interval]
                   [(assoc-in subject [:prefix-approval :valid-until] (at -40)) :invalid-closed-interval]
                   [(assoc-in subject [:prefix-approval :issued-at] (at -39)) :invalid-closed-interval]
                   [(assoc-in subject [:prefix-approval :review-scope] custody/closed-review-scope) :prefix-approval-mismatch]
                   [(update-in subject [:active-prefix :matched-writer-premises] disj (first duties)) :writer-premises-mismatch]]]
            ;; Even a valid signature cannot authorize an invalid selected witness.
            (reset! current (assoc review :subject bad))
            (write-decision! pair path (assoc record :subject bad))
            (is (= reason (:custody-refusal (refusal approve))) reason))
          (reset! current review)
          (write-decision! pair path record)
          (let [reads (atom 0)]
            (with-redefs-fn {#'admission/request-operational-closed-review!
                             (fn [_] (when (= 2 (swap! reads inc)) (io/delete-file (str path ".sig"))) review)}
              #(is (= :closed-deployment-decision-changed (:reason (refusal approve))))))
          (write-decision! pair path record)
          (let [reads (atom 0)]
            (with-redefs-fn {#'admission/request-operational-closed-review!
                             (fn [_] (if (= 1 (swap! reads inc)) review
                                       (assoc-in review [:subject :retirement :worker-ref] "foreign")))}
              #(is (= :closed-completion-review-changed (:reason (refusal approve))))))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))
