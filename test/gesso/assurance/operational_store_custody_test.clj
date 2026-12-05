(ns gesso.assurance.operational-store-custody-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.host :as host]
            [gesso.live.outbox.local-custody :as custody]
            [xtdb.node :as xtn])
  (:import [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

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
