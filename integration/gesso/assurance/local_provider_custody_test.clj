(ns gesso.assurance.local-provider-custody-test
  "Opt-in Linux test: run as the confined non-root service in a loopback-only namespace."
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.outbox.local-custody :as custody]
            [xtdb.node :as xtn])
  (:import [java.io RandomAccessFile]
           [java.net ServerSocket InetAddress]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- directory-identity [path]
  (let [attrs (Files/readAttributes path "unix:dev,ino" (make-array LinkOption 0))]
    [(get attrs "dev") (get attrs "ino")]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest resolved-local-provider-custody
  (let [root (Files/createTempDirectory "gesso-custody-" (make-array FileAttribute 0))
        log (.resolve root "log") storage (.resolve root "storage")
        private (PosixFilePermissions/fromString "rwx------")
        attrs (Files/readAttributes root "unix:uid,gid" (make-array LinkOption 0))
        opts {:log [:local {:path (str log)}] :storage [:local {:path (str storage)}]}
        resolved (xtn/->config opts)]
    (try
      (doseq [path [log storage]]
        (Files/createDirectory path (into-array FileAttribute [(PosixFilePermissions/asFileAttribute private)])))
      (let [declaration {:root (str root) :uid (get attrs "uid") :gid (get attrs "gid")
                         :network-namespace (str (Files/readSymbolicLink (Path/of "/proc/self/ns/net" (make-array String 0))))
                         :standard-io {:stdin (directory-identity (Path/of "/dev/null" (make-array String 0)))
                                       :output (directory-identity (.toRealPath (Path/of "/proc/self/fd/1" (make-array String 0)) (make-array LinkOption 0)))}
                         :directory-identities {:root (directory-identity root) :log (directory-identity log)
                                                :storage (directory-identity storage)}}]
        (is (pos? (:uid declaration)) "Must run with the non-root service identity")
        (is (identical? resolved (custody/require-custody! resolved declaration)))
        (is (= :invalid-local-custody (reason #(custody/require-custody! resolved (assoc declaration :extra true)))))
        (is (= :local-custody-process-mismatch (reason #(custody/require-custody! resolved (update declaration :uid inc)))))
        (is (= :local-custody-provider-mismatch (reason #(custody/require-custody! (xtn/->config {}) declaration))))
        (is (= :invalid-local-custody (reason #(custody/require-custody! resolved (dissoc declaration :directory-identities)))))
        (is (= :local-custody-directory-identity-mismatch
               (reason #(custody/require-custody! resolved (update-in declaration [:directory-identities :storage 0] bit-xor 1)))))
        (is (= :invalid-local-custody (reason #(custody/require-custody! resolved (dissoc declaration :network-namespace)))))
        (doseq [invalid [nil "" "net:[0]" "net:[01]" "user:[1]" "net:[x]" 1]]
          (is (= :invalid-local-custody
                 (reason #(custody/require-custody! resolved (assoc declaration :network-namespace invalid))))))
        (let [other (if (= "net:[1]" (:network-namespace declaration)) "net:[2]" "net:[1]")]
          (is (= :local-custody-network-namespace-mismatch
                 (reason #(custody/require-custody! resolved (assoc declaration :network-namespace other))))))
        (is (= :invalid-local-custody (reason #(custody/require-custody! resolved (dissoc declaration :standard-io)))))
        (doseq [channels [nil {} {:stdin [1 2] :output [1 2]} {:stdin [1] :output [2 3]}]]
          (is (= :invalid-local-custody
                 (reason #(custody/require-custody! resolved (assoc declaration :standard-io channels))))))
        (doseq [channel [:stdin :output]]
          (is (= :local-custody-standard-io-mismatch
                 (reason #(custody/require-custody! resolved (update-in declaration [:standard-io channel 0] bit-xor 1))))))
        ;; Keep the original inode live, so the replacement cannot reuse it.
        (let [original (.resolve root "original-storage")]
          (Files/move storage original (make-array java.nio.file.CopyOption 0))
          (try
            (Files/createDirectory storage (into-array FileAttribute [(PosixFilePermissions/asFileAttribute private)]))
            (is (= :local-custody-directory-identity-mismatch
                   (reason #(custody/require-custody! resolved declaration))))
            (finally
              (Files/deleteIfExists storage)
              (Files/move original storage (make-array java.nio.file.CopyOption 0)))))
        (is (identical? resolved (custody/require-custody! resolved declaration)))
        (Files/setPosixFilePermissions storage (PosixFilePermissions/fromString "rwxr-x---"))
        (is (= :local-custody-directory-mismatch (reason #(custody/require-custody! resolved declaration))))
        (Files/delete storage)
        (is (= :local-custody-unobservable (reason #(custody/require-custody! resolved declaration))))
        (Files/createSymbolicLink storage log (make-array FileAttribute 0))
        (is (= :local-custody-directory-mismatch (reason #(custody/require-custody! resolved declaration))))
        (let [file (Files/createTempFile root "fd-control-" ".tmp" (make-array FileAttribute 0))]
          (try
            (with-open [reader (RandomAccessFile. (.toFile file) "r")]
              (is (nil? (#'custody/require-no-extra-writable-files!)))
              (is (nil? (#'custody/require-extra-handle-custody!)))
              (Files/setPosixFilePermissions file (PosixFilePermissions/fromString "---------"))
              (try
                (is (not (Files/isReadable file)))
                (is (= :local-custody-extra-regular-file-authority
                       (reason #(#'custody/require-extra-handle-custody!))))
                (is (= :local-custody-extra-regular-file-authority
                       (reason #(custody/require-custody! resolved declaration))))
                (finally
                  (Files/setPosixFilePermissions file (PosixFilePermissions/fromString "rw-------")))))
            (with-open [writer (RandomAccessFile. (.toFile file) "rw")]
              (is (= :local-custody-extra-writable-file
                     (reason #(#'custody/require-no-extra-writable-files!)))))
            (is (nil? (#'custody/require-no-extra-writable-files!)))
            (with-open [reader (RandomAccessFile. (.toFile file) "r")]
              (Files/delete file)
              (is (= :local-custody-extra-regular-file-authority
                     (reason #(#'custody/require-extra-handle-custody!)))))
            (is (nil? (#'custody/require-extra-handle-custody!)))
            (finally (Files/deleteIfExists file))))
        (with-open [entropy (RandomAccessFile. "/dev/urandom" "r")]
          (is (nil? (#'custody/require-extra-handle-custody!))))
        (with-open [device (RandomAccessFile. "/dev/zero" "r")]
          (is (= :local-custody-extra-special-handle
                 (reason #(#'custody/require-extra-handle-custody!)))))
        (is (nil? (#'custody/require-extra-handle-custody!)))
        (with-open [directory (Files/newDirectoryStream root)]
          (is (= :local-custody-extra-directory-handle
                 (reason #(#'custody/require-extra-handle-custody!))))
          (is (= :local-custody-extra-directory-handle
                 (reason #(custody/require-custody! resolved declaration)))))
        (is (nil? (#'custody/require-extra-handle-custody!)))
        ;; Socket creation can initialize a persistent JDK-internal Unix
        ;; socket, so exercise this cold-start refusal last.
        (with-open [socket (ServerSocket. 0 1 (InetAddress/getLoopbackAddress))]
          (is (pos? (.getLocalPort socket)))
          (is (= :local-custody-open-socket
                 (reason #(#'custody/require-no-open-sockets!))))))
      (finally
        (doseq [path [storage log root]] (Files/deleteIfExists path))))))

(deftest confinement-status-requires-complete-zero-capabilities
  (let [status {"Groups" "" "NoNewPrivs" "1"
                "CapInh" "0000000000000000" "CapPrm" "0000000000000000"
                "CapEff" "0000000000000000" "CapBnd" "0000000000000000"
                "CapAmb" "0000000000000000"}
        matches? #'custody/confinement-matches?]
    (is (matches? status))
    (doseq [field (keys status)]
      (is (not (matches? (dissoc status field))) field))
    (is (not (matches? (assoc status "Groups" "65533"))))
    (is (not (matches? (assoc status "NoNewPrivs" "0"))))
    (doseq [field ["CapInh" "CapPrm" "CapEff" "CapBnd" "CapAmb"]]
      (is (not (matches? (assoc status field "0000000000000001"))) field)
      (is (not (matches? (assoc status field "invalid"))) field))))

(deftest loopback-only-inventory-requires-complete-device-list
  (let [header ["Inter-|   Receive                                                |  Transmit"
                " face |bytes    packets errs drop fifo frame compressed multicast|bytes    packets errs drop fifo colls carrier compressed"]
        counters (apply str (repeat 16 " 0"))
        inventory (conj header (str "    lo:" counters))
        matches? #'custody/loopback-only-inventory?]
    (is (matches? inventory))
    (is (not (matches? (conj inventory (str "  eth0:" counters)))))
    (is (not (matches? (conj inventory (str "  gesso-down:" counters)))))
    (is (not (matches? (conj header (str "  eth0:" counters)))))
    (is (not (matches? header)))
    (is (not (matches? (assoc inventory 0 "invalid"))))
    (is (not (matches? (assoc inventory 1 "invalid"))))
    (is (not (matches? (assoc inventory 2 "lo: 0"))))
    (is (not (matches? (assoc inventory 2 (str "lo:" counters " 0")))))))

(deftest fdinfo-access-flags-require-complete-octal-evidence
  (let [writable? #'custody/writable-access?]
    (is (false? (writable? ["pos: 0" "flags:\t0100000"])))
    (is (true? (writable? ["flags:\t0100001"])))
    (is (true? (writable? ["flags:\t0102002"])))
    (doseq [invalid [[] ["flags: 8"] ["flags: 3"] ["flags: 0" "flags: 1"]]]
      (is (= :local-custody-unobservable (reason #(writable? invalid)))))))
