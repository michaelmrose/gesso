(ns gesso.assurance.operational-store-custody-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.assurance.operational-host-lifecycle-qualification-test :as lifecycle]
            [gesso.assurance.operational-database-owner :as database-owner]
            [gesso.assurance.operational-in-process-writer :as in-process-writer]
            [gesso.assurance.operational-external-writer :as external-writer]
            [gesso.assurance.writer-isolation-requirements :as writer]
            [gesso.assurance.example.claim-operational :as operational]
            [gesso.assurance.example.claim-profile-run :as run]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-release-admission :as admission]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.assurance.example.claim-managed-custody-qualification :as decision]
            [gesso.assurance.wire-edn :as wire]
            [gesso.assurance.operational-release-requirements :as requirements]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.local-custody :as custody]
            [xtdb.api :as xt]
            [xtdb.node :as xtn])
  (:import [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.nio.charset StandardCharsets]
           [java.security KeyPairGenerator Signature]
           [java.time Instant]
           [java.util Base64]))

(defn- attrs [^Path path]
  (Files/readAttributes path "unix:uid,gid,dev,ino" (make-array LinkOption 0)))

(defn- directories [^Path root]
  {:root root :log (.resolve root "log") :storage (.resolve root "storage")})

(defn- private! [path uid gid]
  (Files/createDirectories path (make-array FileAttribute 0))
  (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwx------"))
  (when (zero? (get (attrs path) "uid"))
    ;; Root-run jobs can provision unprivileged directory identities. This
    ;; does not qualify the process credential boundary.
    (Files/setAttribute path "unix:gid" (int gid) (make-array LinkOption 0))
    (Files/setAttribute path "unix:uid" (int uid) (make-array LinkOption 0))))

(defn- provision! [root uid gid]
  (doseq [path (vals (directories root))] (private! path uid gid))
  (into {} (map (fn [[role path]]
                  (let [a (attrs path)] [role [(get a "dev") (get a "ino")]])))
        (directories root)))

(defn- problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- refused-start [start! assembly handler config]
  (problem #(let [owner (start! assembly handler config)] (host/stop! owner))))

(defn- reasons [e]
  (map #(-> % ex-data :reason) (take-while some? (iterate ex-cause e))))

(defn- check-in-process-readiness! [options network]
  ;; Supply the report matches only. Exercise actual owner preparation,
  ;; reviewed resources, classpath and selected writer Vars before acquisition.
  (let [assessment {:requirements (requirements/describe!)}
        submit! #(admission/writer-submission assessment options)
        owner database-owner/duty
        local in-process-writer/duty]
    (with-redefs-fn
      {#'run/managed-execution-matched? (constantly true)
       #'admission/original-claim-deployment-matched? (constantly true)
       #'admission/original-claim-writers-matched? (constantly true)
       #'admission/original-host-lifecycle-matched? (constantly false)}
      (fn []
        (is (= #{owner local} (set (keys (:submitted (submit!))))))
        (with-redefs [xt/execute-tx (fn [& _] (throw (AssertionError. "Unexpected write")))]
          (let [result (submit!)]
            (is (contains? (:submitted result) owner))
            (is (= :in-process-writer (get-in result [:unresolved local])))))
        ;; Neither a later recovery nor a later loss of network custody
        ;; may turn a failed observation into writer readiness.
        (doseq [fail-at [1 2]]
          (let [calls (atom 0)]
            (with-redefs [custody/require-active-network!
                          (fn [_] (if (= fail-at (swap! calls inc)) {} network))]
              (let [result (submit!)]
                (is (= (= 2 fail-at) (contains? (:submitted result) owner)))
                (is (= :database-owner (get-in result [:unresolved local])))
                (is (not (contains? (:submitted result) local)))))))
        (is (contains? (:submitted (submit!)) local))))))

(defn- check-external-and-storage-readiness! [options network]
  (let [assessment {:requirements (requirements/describe!)}
        submit! #(admission/writer-submission assessment options)
        owner database-owner/duty
        external external-writer/duty
        storage database-owner/storage-duty]
    (with-redefs-fn
      {#'run/managed-execution-matched? (constantly true)
       #'admission/original-claim-deployment-matched? (constantly true)
       #'admission/original-claim-writers-matched? (constantly false)
       #'admission/original-host-lifecycle-matched? (constantly true)}
      (fn []
        ;; A recovered network cannot repair an earlier owner refusal.
        ;; Conversely each dependent check must still observe current custody.
        (doseq [initial-ok? [false true]]
          (let [initial (if initial-ok? network {})
                later (if initial-ok? {} network)
                calls (atom 0)]
            (with-redefs [custody/require-active-network!
                          (fn [_] (if (= 1 (swap! calls inc)) initial later))]
              (let [{:keys [submitted unresolved]} (submit!)]
                (is (= (if initial-ok? #{owner} #{}) (set (keys submitted))))
                (is (= (if initial-ok? :external-writer :database-owner) (unresolved external)))
                (is (= (if initial-ok? :storage-and-log :database-owner) (unresolved storage)))))))
        (with-redefs [host/observe-external-provider! (constantly {})]
          (is (= #{owner storage} (set (keys (:submitted (submit!)))))))
        (with-redefs [host/read-local-store-binding! (constantly {})]
          (is (= #{owner external} (set (keys (:submitted (submit!)))))))
        (is (= #{owner external storage} (set (keys (:submitted (submit!))))))))))

(defn- check-lifecycle-readiness! [options]
  ;; Keep the actual host and release report comparisons and all four
  ;; writer preparations. The collected reports are fixture data.
  (let [{:keys [all reports lifecycle]} (lifecycle/lifecycle-fixture)
        assessment (assoc all :requirements (requirements/describe!))
        review! #(admission/writer-submission assessment %)
        owner database-owner/duty
        local in-process-writer/duty
        external external-writer/duty
        storage database-owner/storage-duty
        duty [:writer-premise :gesso.assurance.reference-writer-isolation/lifecycle-isolation]
        writers #{owner local external storage duty}]
    (with-redefs-fn
      {#'run/managed-execution-matched? (constantly true)
       #'admission/original-claim-deployment-matched? (constantly true)
       #'admission/original-claim-writers-matched? (constantly true)}
      (fn []
        (let [prior (review! options)
              candidate (assoc assessment :submitted-evidence (:submitted prior))
              recheck! #(admission/writer-submission candidate options)]
          (is (= writers (set (keys (:submitted prior)))))
          (is (empty? (:unresolved prior)))
          (doseq [[observer failed reason] [[#'xt/execute-tx local :in-process-writer]
                                            [#'host/observe-external-provider! external :external-writer]
                                            [#'host/read-local-store-binding! storage :storage-and-log]]]
            (with-redefs-fn {observer (constantly nil)}
              (fn []
                (let [{:keys [submitted unresolved]} (recheck!)]
                  (is (= (disj writers failed duty) (set (keys submitted))))
                  (is (= {failed reason duty :writer-dependencies} unresolved))))))
          (let [changed (update-in options [:local-custody :directory-identities :storage 0] bit-not)
                result (admission/writer-submission candidate changed)]
            (is (empty? (:submitted result)))
            (is (= (assoc (zipmap writers (repeat :database-owner)) duty :writer-dependencies)
                   (:unresolved result))))
          (let [missing (update-in candidate (reports lifecycle) dissoc :release-lifecycle)
                result (admission/writer-submission missing options)]
            (is (= (disj writers duty) (set (keys (:submitted result)))))
            (is (= {duty :release-lifecycle} (:unresolved result))))
          (is (= prior (recheck!))))))))

(deftest fresh-claim-host-checks-the-provisioned-store
  (let [root (Files/createTempDirectory "claim-local" (make-array FileAttribute 0))
        a (attrs root)
        uid (if (zero? (get a "uid")) 65533 (get a "uid"))
        gid (if (zero? (get a "gid")) 65533 (get a "gid"))]
    (try
      (let [ids (provision! root uid gid)
            local {:root (str root) :uid uid :gid gid :directory-identities ids
                   :network-namespace "net:[1]" :standard-io {:stdin [1 1] :output [1 2]}}
            declaration {:deployment-id :fixture/owner :database-id :fixture/database
                         :isolation-boundary :fixture/local :acceptance :trust-open-premises
                         :premise-ids (set (map first (writer/specifications)))}
            host {:source-id "claim" :writer-isolation declaration :local-custody local}
            network (assoc (select-keys local [:uid :gid :network-namespace])
                           :confinement :matched :topology :loopback-only :external-exclusion :not-established)
            refusal (fn [h] (ex-data (problem #(operational/fresh-local-host! h))))]
        (with-redefs [custody/require-active-network! (constantly network)
                      xtn/start-node (fn [& _] (throw (AssertionError. "Unexpected node acquisition")))]
          (let [configured (operational/fresh-local-host! host)
                deny (fn [& _] (throw (AssertionError. "Unexpected deployment effect")))
                callbacks (zipmap [:principal-fn :may-read? :may-claim? :csrf-for
                                   :authorize-request? :observe!] (repeat deny))
                options (operational/startup-options!
                         (str root) {:binding {:artifact-binding {:path "claim.js"}}
                                     :plan {:selection {:operational-supplement {}}}}
                         {:submission-mode! deny :may-disclose? deny} (merge configured callbacks))]
            (is (= configured (select-keys options (keys configured))))
            (check-in-process-readiness! options network)
            (check-external-and-storage-readiness! options network)
            (check-lifecycle-readiness! options)
            (is (database-owner/prepared? options))
            (is (= host (dissoc configured :xtdb-config)))
            (is (database-owner/storage-prepared? configured))
            (is (external-writer/prepared? configured))
            (is (= :invalid-fresh-local-host (:reason (refusal configured)))))
          (is (= :local-custody-directory-identity-mismatch
                 (:reason (refusal (update-in host [:local-custody :directory-identities :log 0] bit-not)))))
          (doseq [role [:log :storage]]
            (let [file (.toFile (.resolve (role (directories root)) "existing"))]
              (spit file "retained")
              (is (= {:reason :claim-store-not-empty :directory role} (refusal host)))
              (is (= "retained" (slurp file)))
              (io/delete-file file)))))
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file true))))))

(deftest actual-owner-rejects-copied-store-and-reopens-original
  (let [start! host/start! original-start xtn/start-node
        retired (atom nil) current (atom nil) checks (atom 0)
        network-accepted? (atom true)
        probe-start @#'recovery/start-with-activation-probe!]
    ;; Ordinary JVM execution cannot reproduce the isolated cold launcher.
    ;; Keep real configuration and filesystem checks, substituting cold
    ;; confinement and active network observation in this experiment.
    (with-redefs-fn
      {#'recovery/start-with-activation-probe!
       (fn [options wrong-source?]
         (if wrong-source?
           (probe-start options true)
           (let [root (.getParent (Path/of (get-in options [:xtdb-config :log 1 :path]) (make-array String 0)))
                 a (attrs root) uid (let [v (get a "uid")] (if (zero? v) 65533 v))
                 gid (let [v (get a "gid")] (if (zero? v) 65533 v))
                 ids (provision! root uid gid)
                 declaration {:root (str root) :uid uid :gid gid
                              :directory-identities ids :network-namespace "net:[1]"
                              :standard-io {:stdin [1 1] :output [1 2]}}]
             (probe-start (assoc options :local-custody declaration) false))))}
      (fn []
        (with-redefs [custody/require-custody! custody/require-store!
                  custody/require-active-network!
                  (fn [_]
                    (when-not @network-accepted?
                      (throw (ex-info "Fixture network refusal" {:reason :local-custody-network-namespace-mismatch})))
                    {:fixture :not-a-network-observation})
                  host/start!
                  (fn [assembly handler config & startup-checks]
                    (if (or recovery/*after-pre-acquisition-source-fault*
                            (not= "assembled-recovery" (:source-id config)))
                      (apply start! assembly handler config startup-checks)
                      (let [;; Standalone custody probes deliberately use generic host startup.
                            ;; The final selected owner retains the original Claim check.
                            root (.getParent (Path/of (get-in config [:xtdb-config :log 1 :path]) (make-array String 0)))
                            {:keys [uid gid directory-identities]} (:local-custody config)
                            ids directory-identities
                            first-owner (start! assembly handler (assoc config :pre-traffic-check! (constantly true)))
                            binding (try
                                      (let [r (host/read-local-store-binding! first-owner)]
                                        (is (= :matched-local-store-owner (:status r)))
                                        (is (= ids (:directory-identities r)))
                                        (is (= "assembled-recovery" (:source-id r)))
                                        (is (= :none (:authority r)))
                                        (is (= :not-established (:continuous-isolation r)))
                                        (is (= [:local-custody-owner-not-current]
                                               (vec (reasons (problem #(host/read-local-store-binding! (with-meta first-owner {:copy true})))))))
                                        (try
                                          (Files/setPosixFilePermissions (.resolve root "storage") (PosixFilePermissions/fromString "rwxr-xr-x"))
                                          (is (= [:local-custody-directory-mismatch]
                                                 (vec (reasons (problem #(host/read-local-store-binding! first-owner))))))
                                          (finally (private! (.resolve root "storage") uid gid)))
                                        (is (= r (host/read-local-store-binding! first-owner)))
                                        (try
                                          (reset! network-accepted? false)
                                          (is (= [:local-custody-network-namespace-mismatch]
                                                 (vec (reasons (problem #(host/read-local-store-binding! first-owner))))))
                                          (finally (reset! network-accepted? true)))
                                        r)
                                      (finally (host/stop! first-owner)))
                            saved (.resolveSibling root (str (.getFileName root) "-saved"))]
                        (reset! retired first-owner)
                        (is (= [:local-custody-owner-not-current]
                               (vec (reasons (problem #(host/read-local-store-binding! first-owner))))))
                        (Files/move root saved (make-array java.nio.file.CopyOption 0))
                        (try
                          (Files/createDirectories root (make-array FileAttribute 0))
                          (@#'recovery/copy-closed-store! saved root)
                          (let [copied (provision! root uid gid) calls (atom 0)
                                error (with-redefs [xtn/start-node (fn [& args] (swap! calls inc) (apply original-start args))]
                                        (refused-start start! assembly handler (assoc config :pre-traffic-check! (fn [_] (swap! checks inc) true))))]
                            (is (not= ids copied))
                            (is (some #{:local-custody-directory-identity-mismatch} (reasons error)))
                            (is (= :drained (:rollback/status (ex-data error))))
                            (is (zero? @calls)))
                          (finally
                            (doseq [f (reverse (file-seq (.toFile root)))] (io/delete-file f true))
                            (Files/move saved root (make-array java.nio.file.CopyOption 0))))
                        ;; The installation callback is not the final gate.
                        (let [error (try
                                      (refused-start start! assembly handler
                                                     (assoc config :pre-traffic-check!
                                                            (fn [system]
                                                              (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
                                                              (Files/setPosixFilePermissions (.resolve root "storage") (PosixFilePermissions/fromString "rwxr-xr-x"))
                                                              true)))
                                      (finally (private! (.resolve root "storage") uid gid)))]
                          (is (= [:local-custody-directory-mismatch] (vec (reasons error)))))
                        (try
                          (let [error (refused-start start! assembly handler
                                                     (assoc config :pre-traffic-check!
                                                            (fn [system]
                                                              (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
                                                              (reset! network-accepted? false)
                                                              true)))]
                            (is (= [:local-custody-network-namespace-mismatch] (vec (reasons error)))))
                          (finally (reset! network-accepted? true)))
                        (let [owner (apply start! assembly handler config startup-checks)
                              r (host/read-local-store-binding! owner)]
                          (reset! current owner)
                          (is (= (:initialization binding) (:initialization r)))
                          (is (= ids (:directory-identities r)))
                          (is (not= (:generation binding) (:generation r)))
                          (is (= [{:status :open}] (xtdb/q-from (:xtdb/connectable owner) "SELECT status FROM requests")))
                          owner))))]
      ;; Exercise actual HTTP and Claim through the reopened owner.
      (recovery/check-source-owned-claim-startup-with-recorded-artifact!))))
    (is (zero? @checks))
    (is (some? @retired))
    (is (some? @current))
    (is (= [:local-custody-owner-not-current]
           (vec (reasons (problem #(host/read-local-store-binding! @current))))))))

(defn- check-replaced-store! [options issue!]
  (let [{:keys [root uid gid]} (:local-custody options)
        paths (directories (.toPath (io/file root)))]
    (doseq [role [:log :storage]]
      (let [path (role paths)
            saved (.resolveSibling path (str (name role) "-before-acquisition"))
            handle (issue!)
            calls (atom 0)]
        (Files/move path saved (make-array java.nio.file.CopyOption 0))
        (try
          (private! path uid gid)
          (is (not (database-owner/storage-prepared? options)))
          (with-redefs [xtn/start-node (fn [& _]
                                         (swap! calls inc)
                                         (throw (AssertionError. "Acquired substituted store")))]
            (let [error (problem #(admission/install-admitted! handle))]
              (is (some #{:local-custody-directory-identity-mismatch} (reasons error)))
              (is (zero? @calls))))
          (finally
            (Files/delete path)
            (Files/move saved path (make-array java.nio.file.CopyOption 0))))
        ;; Restoring the original directory cannot revive a spent decision.
        (is (= :unissued-admission
               (:reason (ex-data (problem #(admission/install-admitted! handle))))))))))

(defn- check-fenced-mapped-owner! [after-approval!]
  ;; Real provider, filesystem and registered owner. Cold process and network
  ;; observations are substituted; this is not native confinement evidence.
  (with-redefs-fn
    {#'recovery/check-source-owned-boot!
     (fn [options & _]
       (let [root (.getParent (Path/of (get-in options [:xtdb-config :log 1 :path]) (make-array String 0)))
             a (attrs root) uid (if (zero? (get a "uid")) 65533 (get a "uid"))
             gid (if (zero? (get a "gid")) 65533 (get a "gid"))
             local {:root (str root) :uid uid :gid gid :directory-identities (provision! root uid gid)
                    :network-namespace "net:[1]" :standard-io {:stdin [1 1] :output [1 2]}}
             declaration {:deployment-id :fixture/owner :database-id :fixture/database
                          :isolation-boundary :fixture/local :acceptance :trust-open-premises
                          :premise-ids (set (map first (writer/specifications)))}
             network (assoc (select-keys local [:uid :gid :network-namespace])
                            :confinement :matched :topology :loopback-only :external-exclusion :not-established)]
         (with-redefs [custody/require-custody! custody/require-store!
                       custody/require-active-network! (constantly network)]
           (let [options (operational/fresh-local-host!
                          (assoc (dissoc options :xtdb-config)
                                 :local-custody local :writer-isolation declaration))
                 _ (is (database-owner/prepared? options))
                 _ (is (not (database-owner/prepared? (dissoc options :writer-isolation))))
                 _ (is (database-owner/storage-prepared? options))
                 ;; Synthetic readiness drives the real private installation.
                 ;; It cannot independently qualify the writer premises.
                 {:keys [report receipt]} (boot/prepare-candidate! options)
                 floor (requirements/describe!)
                 required (:required-evidence floor)
                 writers (into #{} (filter #(= :writer-premise (first %))) required)
                 assessment {:requirements floor :candidate-report report
                             :binding {:artifact-binding {:receipt receipt}}
                             :collection-evidence {:status :managed-recollected :managed-source :fixture
                                                   :boundary {:workspace :not-observed}}
                             :candidate-blockers {:profile :operational-release-qualification-required :workspace :not-observed}}
                 scope :release-scope/operational
                 ready {:scope scope :assessment assessment :workspace-custody :independently-qualified
                        :qualified-duties (reduce disj required writers) :prepared-writer-premises writers}
                 code-cut (in-process-writer/prepare!)
                 issue! #(#'admission/issue! scope (constantly assessment) (constantly ready) options)
                 _ (when-not after-approval! (check-replaced-store! options issue!))
                 handle (issue!)
                 owner (admission/install-admitted! handle)
                 system (:system owner)
                 observed (boot/read-private-installation! owner)]
             (try
               (let [ks [:source-id :writer-isolation :local-custody :xtdb-config]]
                 (is (= (select-keys options ks) (select-keys (get system host/config-key) ks))))
               (is (= :not-performed (:activation observed)))
               (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
               (let [live (database-owner/require-live! options owner observed)]
                 (is (= :selected-live-database-owner (:scope live)))
                 (is (= :fixture/database (:database-id live)))
                 (is (= :not-performed (:proof-discharge live)))
                 (is (= :not-established (get-in live [:observation :continuous-isolation])))
                 (is (= (:worker-ref observed) (get-in live [:observation :generation]))))
               (is (some? (problem #(database-owner/require-live! (assoc-in options [:writer-isolation :database-id] :fixture/other) owner observed))))
               (is (some? (problem #(database-owner/require-live! options (assoc owner :system (with-meta system {:copy true})) observed))))
               (is (some? (problem #(database-owner/require-live! options owner (assoc observed :worker-ref "other")))))
               (try
                 (Files/setPosixFilePermissions (.resolve root "storage") (PosixFilePermissions/fromString "rwxr-xr-x"))
                 (is (not (database-owner/prepared? options)))
                 (is (some #{:local-custody-directory-mismatch}
                           (reasons (problem #(database-owner/require-live! options owner observed)))))
                 (finally (private! (.resolve root "storage") uid gid)))
               (is (= :selected-live-database-owner (:scope (database-owner/require-live! options owner observed))))
               (let [live (in-process-writer/require-live! code-cut options owner observed)]
                 (is (= :selected-current-in-process-writer (:scope live)))
                 (is (= (:code code-cut) (:code live)))
                 (is (= :not-established (:writer-exclusion live)))
                 (is (= :open (:policy-phase live))))
               (is (= :candidate-writer-code-changed
                      (:reason (ex-data (problem #(in-process-writer/require-live! (assoc-in code-cut [:code :classpath-sha256] "foreign") options owner observed))))))
               (is (= :unissued-writer-isolation-host
                      (:reason (ex-data (problem #(host/read-in-process-writer-binding! (with-meta system {:copy true})))))))
               (with-redefs [xtdb/execute-tx-from! (fn [& _] (throw (ex-info "Unexpected write" {})))]
                 (is (= :writer-code-root-replaced
                        (:reason (ex-data (problem #(host/read-in-process-writer-binding! system)))))))
               (with-redefs [xtdb/current-submission-policy-token (constantly nil)]
                 (is (= :writer-isolation-host-boundary-replaced
                        (:reason (ex-data (problem #(host/read-in-process-writer-binding! system)))))))
               (let [live (external-writer/require-live! options owner observed)]
                 (is (= :selected-current-external-writer (:scope live)))
                 (is (= network (:network live)))
                 (is (= (.getServerPort ^xtdb.api.Xtdb (:xtdb/connectable system))
                        (get-in live [:listeners :read-write])))
                 (is (= :disabled (get-in live [:listeners :flight-sql])))
                 (is (= :not-established (:external-exclusion live))))
               (is (not (external-writer/prepared? (assoc-in options [:xtdb-config :server :host] "*"))))
               (is (= :unissued-writer-isolation-host
                      (:reason (ex-data (problem #(host/read-external-writer-binding! (with-meta system {:copy true})))))))
               (with-redefs [custody/require-active-network!
                             (fn [_] (throw (ex-info "Fixture network changed" {:reason :local-custody-network-namespace-mismatch})))]
                 (is (not (external-writer/prepared? options)))
                 (is (= :local-custody-network-namespace-mismatch
                        (:reason (ex-data (problem #(external-writer/require-live! options owner observed)))))))
               (let [live (database-owner/require-storage-live! options owner observed)]
                 (is (= :selected-current-storage-writer (:scope live)))
                 (is (= (:worker-ref observed) (:generation live)))
                 (is (= (:directory-identities local) (:directory-identities live)))
                 (is (= (str root) (:root live)))
                 (is (= :not-established (:storage-exclusion live) (:restore-authority live)))
                 (is (= :none (:authority live))))
               (doseq [role [:log :storage]]
                 (let [path (.resolve root (name role))]
                   (try
                     (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwxr-xr-x"))
                     (is (not (database-owner/storage-prepared? options)))
                     (is (= :local-custody-directory-mismatch
                            (:reason (ex-data (problem #(database-owner/require-storage-live! options owner observed))))))
                     (finally (private! path uid gid)))))
               (is (some? (problem #(database-owner/require-storage-live! options (assoc owner :system (with-meta system {:copy true})) observed))))
               (is (some? (problem #(database-owner/require-storage-live! options owner (assoc observed :worker-ref "foreign")))))
               ;; The fifth premise must be checked at the actual activation
               ;; fence. A changed live store is refused, without opening HTTP.
               (let [path (.resolve root "log")]
                 (try
                   (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwxr-xr-x"))
                   (is (some? (problem #(admission/activate-admitted! owner))))
                   (is (= 503 (:status ((:biff.ring/handler system) {:uri "/claim-observer"}))))
                   (finally (private! path uid gid))))
               (is (= :not-performed (:activation (boot/read-private-installation! owner))))
               (is (= writers (#'admission/require-live-writer-premises!
                               assessment code-cut options owner observed boot/read-private-installation!)))
               (is (= :live-writer-premises-incomplete
                      (:reason (ex-data (problem #(#'admission/require-live-writer-premises!
                                                   assessment code-cut options owner observed
                                                   (constantly (assoc observed :worker-ref "foreign"))))))))
               (is (= :completion-owner-not-active
                      (:reason (ex-data (problem #(admission/complete-admitted! owner {}))))))
               (admission/activate-admitted! owner)
               (is (host/private-owner-active? system))
               (let [active (boot/read-active-private-installation! owner)]
                 (is (= (:worker-ref observed) (get-in active [:activation :worker-ref])))
                 ;; A matching host cannot supply a missing deployment choice
                 ;; or resolve two conflicting claims about the active worker.
                 (doseq [check! [database-owner/require-live! database-owner/require-storage-live!]]
                   (is (= :installed-database-owner-mismatch
                          (:reason (ex-data (problem #(check! (dissoc options :xtdb-config) owner observed))))))
                   (is (= :installed-database-owner-mismatch
                          (:reason (ex-data (problem #(check! options owner
                                                             (assoc-in active [:activation :source-id] "other")))))))
                   (let [conflict (-> active
                                      (assoc :worker-ref (:worker-ref observed))
                                      (assoc-in [:activation :worker-ref] "foreign"))]
                     (is (= :installed-database-owner-mismatch
                            (:reason (ex-data (problem #(check! options owner conflict))))))))
                 (is (= writers (#'admission/require-live-writer-premises!
                                 assessment code-cut options owner active boot/read-active-private-installation!))))
               (is (= :completion-not-recorded
                      (:reason (ex-data (problem #(admission/request-operational-completion-review! owner))))))
               (let [helper {"fixture-principal" "helper-1" "fixture-gate" "yes" "x-gesso-proving-csrf" "boot-csrf"}
                     headers {:helper helper :reader {"fixture-principal" "reader"}
                              :denied (assoc helper "fixture-gate" "no")}
                     path (.resolve root "storage")]
                 (try
                   (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwxr-xr-x"))
                   (is (some? (problem #(admission/complete-admitted! owner headers))))
                   (finally (private! path uid gid)))
                 ;; An invalid pre-submission request must not poison the owner.
                 (is (= :invalid-completion-headers
                        (:reason (ex-data (problem #(admission/complete-admitted! owner {}))))))
                 (let [exercise! completion/exercise!
                       submissions (atom 0)
                       result (with-redefs [completion/exercise!
                                            (fn [system' headers' retain? before-submission!]
                                              (is (identical? system system'))
                                              (is (= :private-exercise-in-progress
                                                     (:reason (ex-data (problem #(boot/stop! owner))))))
                                              (is (= :private-exercise-in-progress
                                                     (:reason (ex-data (problem #(admission/close-admitted-for-review! owner))))))
                                              (exercise! system' headers' retain?
                                                         (fn []
                                                           (swap! submissions inc)
                                                           (before-submission!))))]
                                (admission/complete-admitted! owner headers))]
                   (is (= 1 @submissions))
                   (is (= :selected-completion-matched (:status result)))
                   (is (= :not-issued (:operational-completion result) (:certificate result)))
                   (is (= :none (:release-authority result)))
                   (is (= :completion-already-recorded
                          (:reason (ex-data (problem #(admission/complete-admitted! owner headers))))))
                   (let [review (admission/request-operational-completion-review! owner)
                         subject (:subject review)
                         witness (get-in subject [:completion :witness])]
                     (is (= :independent-review-required (:status review)))
                     (is (= :not-established (:continuous-isolation review)))
                     (is (= :none (:release-authority review)))
                     (is (= :not-issued (:operational-completion review) (:certificate review)))
                     (is (= required (:required-evidence subject)))
                     (is (= writers (:matched-writer-premises subject)))
                     (is (= (:writer-premises floor) (:required-writer-premises subject)))
                     (is (= (select-keys options [:source-id :writer-isolation :local-custody]) (:deployment subject)))
                     (is (= code-cut (:writer-code subject)))
                     (is (= (:binding assessment) (:binding subject)))
                     (is (= (:generation result) (get-in subject [:active-owner :activation])))
                     (is (= (:completion result) (:completion subject)))
                     (is (not= (:denied-command witness) (:admitted-command witness)))
                     (is (some? (:journal-id witness)))
                     (is (every? xtdb/xtdb-basis? [(:initial-reader-basis witness) (:final-reader-basis witness)]))
                     (is (= review (admission/request-operational-completion-review! owner)))
                     (is (= subject (decision/completion-review-subject! subject)))
                     (is (= :unissued-admitted-installation
                            (:reason (ex-data (problem #(admission/request-operational-completion-review! (with-meta owner {:copy true})))))))
                     ;; The same retained generation must remain eligible for review.
                     (try
                       (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwxr-xr-x"))
                       (is (some? (problem #(admission/request-operational-completion-review! owner))))
                       (finally (private! path uid gid)))
                     (is (= :closed-completion-not-recorded
                            (:reason (ex-data (problem #(admission/request-operational-closed-review! owner))))))
                     (is (= :closed-completion-not-recorded
                            (:reason (ex-data (problem #(admission/approve-operational-closed-review! owner))))))
                     (is (= :deployment-review-incomplete
                            (:reason (ex-data (problem #(admission/close-admitted-for-review! owner))))))
                     (is (host/private-owner-active? system))
                     ;; Exercise the real retained-owner consumer with a fixture
                     ;; deployment key. This is not independent native custody.
                     (let [dir (.toFile (Files/createTempDirectory "gesso-deployment-decision-" (make-array FileAttribute 0)))
                           file (io/file dir "decision.edn")
                           closed-file (io/file dir "closed.edn")
                           pair (.generateKeyPair (KeyPairGenerator/getInstance "Ed25519"))
                           provision {:key (.encodeToString (Base64/getEncoder) (.getEncoded (.getPublic pair)))
                                      :decision (str file) :closed-decision (str closed-file)}
                           now (Instant/now)
                           record {:format (:decision-format review) :subject subject :decision :accepted
                                   :review-scope (:review-scope review) :observations writers
                                   :issued-at (str now) :valid-until (str (.plusSeconds now 600))}
                           payload (.getBytes (wire/encode record) StandardCharsets/UTF_8)
                           signer (Signature/getInstance "Ed25519")]
                       (try
                         (.initSign signer (.getPrivate pair))
                         (.update signer payload)
                         (with-open [out (io/output-stream file)] (.write out payload))
                         (with-open [out (io/output-stream (str file ".sig"))] (.write out (.sign signer)))
                         (with-redefs-fn {#'decision/deployment-provisioned provision}
                           (fn []
                             (let [approved (admission/approve-operational-completion! owner)]
                               (is (= :independent-completion-review-matched (:status approved)))
                               (is (= subject (:subject approved)))
                               (is (= :not-established (:continuous-isolation approved)))
                               (is (= :none (:release-authority approved)))
                               (is (= :not-issued (:operational-completion approved) (:certificate approved)))
                               (if after-approval!
                                 (after-approval! owner system)
                                 (let [closed (admission/close-admitted-for-review! owner)
                                     retirement (get-in closed [:subject :retirement])]
                                 (is (= :closed-deployment-review-required (:status closed)))
                                 (is (= subject (get-in closed [:subject :active-prefix])))
                                 (is (= (:deployment-approval approved) (get-in closed [:subject :prefix-approval])))
                                 (is (= :selected-drain-and-close-observed (:status retirement)))
                                 (is (= (get-in subject [:active-owner :activation :worker-ref]) (:worker-ref retirement)))
                                 (is (= :drained (:listener retirement)))
                                 (is (= :closed (:live retirement) (:http-admission retirement)))
                                 (is (= :returned (:native-stop retirement)))
                                 (is (= :not-established (:continuous-isolation closed)))
                                 (is (= :none (:release-authority closed)))
                                 (is (= :not-issued (:operational-completion closed) (:certificate closed)))
                                 (is (= closed (admission/request-operational-closed-review! owner)))
                                 (is (= :decision-unreadable
                                        (:custody-refusal (ex-data (problem #(admission/approve-operational-closed-review! owner))))))
                                 (let [now (Instant/now)
                                       closed-record {:format (:decision-format closed) :subject (:subject closed)
                                                      :decision :accepted :review-scope (:review-scope closed)
                                                      :observations writers :issued-at (str now)
                                                      :valid-until (str (.plusSeconds now 600))}
                                       bytes (.getBytes (wire/encode closed-record) StandardCharsets/UTF_8)]
                                   (.initSign signer (.getPrivate pair))
                                   (.update signer bytes)
                                   (with-open [out (io/output-stream closed-file)] (.write out bytes))
                                   (with-open [out (io/output-stream (str closed-file ".sig"))] (.write out (.sign signer)))
                                   (let [qualified (admission/approve-operational-closed-review! owner)]
                                     (is (= :independent-closed-review-matched (:status qualified)))
                                     (is (= (:subject closed) (:subject qualified)))
                                     (is (= :independently-qualified (:continuous-isolation qualified)))
                                     (is (= writers (:qualified-writer-premises qualified)))
                                     (is (= :none (:release-authority qualified)))
                                     (is (= :not-issued (:operational-completion qualified) (:certificate qualified)))
                                     (is (= qualified (admission/approve-operational-closed-review! owner)))
                                     (let [final (admission/finalize-operational-completion! owner)]
                                       (is (= :operational-completion-qualified (:status final)))
                                       (is (= :exact-retired-generation (:certificate-scope final)))
                                       (is (= required (:qualified-duties final)))
                                       (is (= writers (:qualified-writer-premises final)))
                                       (is (= (reduce disj required writers) (:candidate-duties final)))
                                       (is (= (:subject closed) (:closed-deployment final)))
                                       (is (= :issued (:operational-completion final) (:certificate final)))
                                       (is (= :none (:release-authority final) (:runtime-effect-permission final)))
                                       (is (= :unissued-admitted-installation
                                              (:reason (ex-data (problem #(admission/finalize-operational-completion! (with-meta owner {:copy true})))))))))
                                   (is (= :unissued-admitted-installation
                                          (:reason (ex-data (problem #(admission/approve-operational-closed-review! (with-meta owner {:copy true}))))))))
                                 (is (not (host/private-owner-active? system)))
                                 (is (= :unissued-admitted-installation
                                        (:reason (ex-data (problem #(admission/request-operational-closed-review! (with-meta owner {:copy true})))))))
                                 (is (= :private-retirement-owner-not-current
                                        (:reason (ex-data (problem #(admission/close-admitted-for-review! owner)))))))))))
                         (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))))
               (finally (boot/stop! owner)))
             (is (= :completion-owner-not-active
                    (:reason (ex-data (problem #(admission/request-operational-completion-review! owner))))))
             (is (= :completion-owner-not-active
                    (:reason (ex-data (problem #(admission/complete-admitted! owner {}))))))
             (is (some #{:local-custody-owner-not-current}
                       (reasons (problem #(database-owner/require-live! options owner observed)))))
             (is (= :writer-isolation-host-retired
                    (:reason (ex-data (problem #(host/read-in-process-writer-binding! system))))))
             (is (some #{:local-custody-owner-not-current}
                       (reasons (problem #(database-owner/require-storage-live! options owner observed)))))
             (is (= :writer-isolation-host-retired
                    (:reason (ex-data (problem #(host/read-external-writer-binding! system))))))))))}
    recovery/check-source-owned-claim-startup-with-recorded-artifact!))

(deftest fenced-mapped-owner-binds-declared-database
  (check-fenced-mapped-owner! nil))

(deftest signed-completion-refuses-intervening-protected-write
  (check-fenced-mapped-owner!
   (fn [owner system]
     (let [node (:xtdb/connectable system)
           original (first (xt/q node "SELECT * FROM requests"))
           reason (fn [f] (:reason (ex-data (problem f))))
           refuse-review! (fn []
                            (is (= :completion-projection-changed
                                   (reason #(admission/request-operational-completion-review! owner))))
                            (is (= :completion-projection-changed
                                   (reason #(admission/approve-operational-completion! owner))))
                            (is (= :completion-projection-changed
                                   (reason #(admission/close-admitted-for-review! owner))))
                            (is (= :closed-completion-not-recorded
                                   (reason #(admission/request-operational-closed-review! owner))))
                            (is (= :closed-completion-not-recorded
                                   (reason #(admission/finalize-operational-completion! owner))))
                            (is (host/private-owner-active? system)))]
       (is (= :claimed (:status original)))
       ;; Trusted test code deliberately bypasses Gesso's writer policy.
       ;; This models an invalid external premise, not an authorized writer.
       (xt/execute-tx node [[:put-docs :requests (update original :revision inc)]])
       (is (= [(update original :revision inc)] (xt/q node "SELECT * FROM requests")))
       (refuse-review!)
       (xt/execute-tx node [[:put-docs :requests original]])
       (is (= [original] (xt/q node "SELECT * FROM requests")))
       ;; Even restored logical data has a different system-from identity.
       (refuse-review!)))))
