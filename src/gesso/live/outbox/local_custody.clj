(ns gesso.live.outbox.local-custody
  "Opt-in Linux local-provider custody check. Observes configuration and
   filesystem permissions before acquisition; not a continuous isolation proof."
  (:require [clojure.string :as str])
  (:import [java.net NetworkInterface]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute BasicFileAttributes]
           [xtdb.api Xtdb$Config]
           [xtdb.api.log LocalLog$Factory]
           [xtdb.api.storage Storage$LocalStorageFactory]))

(defn- reject! [reason]
  (throw (ex-info "Local mapped-provider custody refused."
                  {:error/type :gesso.live.outbox/invalid-host :reason reason})))

(defn- process-status [path]
  (into {} (map #(str/split % #":\s*" 2))
        (filter #(re-find #"^(Uid|Gid|Groups|CapInh|CapPrm|CapEff|CapBnd|CapAmb|NoNewPrivs):" %)
                (Files/readAllLines (Path/of path (make-array String 0))))))

(defn- identity-matches? [status uid gid]
  (and (= (repeat 4 (str uid)) (str/split (get status "Uid" "") #"\s+"))
       (= (repeat 4 (str gid)) (str/split (get status "Gid" "") #"\s+"))))

(defn- confinement-matches? [status]
  (and (contains? status "Groups") (str/blank? (get status "Groups"))
       (= "1" (get status "NoNewPrivs"))
       (every? #(re-matches #"0+" (get status % ""))
               ["CapInh" "CapPrm" "CapEff" "CapBnd" "CapAmb"])))

(defn- require-process! [uid gid]
  ;; Linux capabilities and no-new-privs are per-thread. Check both the
  ;; process leader and the actual JVM thread acquiring the provider.
  (doseq [path ["/proc/self/status" "/proc/thread-self/status"]]
    (let [status (process-status path)]
      (when-not (identity-matches? status uid gid)
        (reject! :local-custody-process-mismatch))
      (when-not (confinement-matches? status)
        (reject! :local-custody-confinement-mismatch)))))

(defn- network-namespace? [identity]
  (and (string? identity) (re-matches #"net:\[[1-9][0-9]{0,19}\]" identity)))

(defn- require-network-namespace! [expected]
  ;; The expected identity comes from trusted provisioning, not from the
  ;; acquiring JVM. Compare the leader and actual calling thread.
  (doseq [path ["/proc/self/ns/net" "/proc/thread-self/ns/net"]]
    (when-not (= expected (str (Files/readSymbolicLink (Path/of path (make-array String 0)))))
      (reject! :local-custody-network-namespace-mismatch))))

(defn- loopback-only-inventory? [lines]
  ;; procfs includes down and unaddressed devices, which a Java address
  ;; inventory alone may omit. Require the complete selected Linux format.
  (and (= 3 (count lines))
       (re-matches #"Inter-\|\s+Receive\s+\|\s+Transmit\s*" (first lines))
       (str/starts-with? (second lines) " face |")
       (re-matches #"\s*lo:\s+[0-9]+(?:\s+[0-9]+){15}\s*" (nth lines 2))))

(defn- require-loopback-topology! []
  (doseq [path ["/proc/self/net/dev" "/proc/thread-self/net/dev"]]
    (when-not (loopback-only-inventory?
               (Files/readAllLines (Path/of path (make-array String 0))))
      (reject! :local-custody-network-topology-mismatch)))
  (let [loopback (NetworkInterface/getByName "lo")
        addresses (when loopback (enumeration-seq (.getInetAddresses loopback)))]
    (when-not (and loopback (.isLoopback loopback) (.isUp loopback)
                   (seq addresses) (every? #(.isLoopbackAddress %) addresses))
      (reject! :local-custody-network-topology-mismatch))))

(defn- socket-descriptor? [target]
  (str/starts-with? target "socket:"))

(defn- require-no-open-sockets! []
  ;; An inherited socket can retain access to its original namespace even
  ;; after unshare. The selected host must acquire its own listeners only
  ;; after this check. Keep the directory stream open during observation.
  (doseq [path ["/proc/self/fd" "/proc/thread-self/fd"]]
    (with-open [entries (Files/newDirectoryStream (Path/of path (make-array String 0)))]
      (doseq [entry entries]
        (when (socket-descriptor? (str (Files/readSymbolicLink entry)))
          (reject! :local-custody-open-socket))))))

(defn- writable-access? [lines]
  ;; Linux fdinfo reports open-file status flags in octal. O_ACCMODE
  ;; occupies the low two bits; O_WRONLY and O_RDWR confer write access.
  (let [fields (filter #(str/starts-with? % "flags:") lines)
        flags (when (= 1 (count fields))
                (second (re-matches #"flags:\s+([0-7]+)\s*" (first fields))))]
    (when-not flags (reject! :local-custody-unobservable))
    (let [access (bit-and 3 (Long/parseUnsignedLong flags 8))]
      (case access
        0 false
        1 true
        2 true
        (reject! :local-custody-unobservable)))))

(defn- require-no-extra-writable-files! []
  ;; A privileged launcher can pass an already-open writable file even
  ;; when the service cannot open that pathname. Retain read-only JVM
  ;; classpath files and the selected launcher's standard I/O channels.
  (doseq [base ["/proc/self" "/proc/thread-self"]]
    (let [fds (Path/of (str base "/fd") (make-array String 0))
          infos (Path/of (str base "/fdinfo") (make-array String 0))]
      (with-open [entries (Files/newDirectoryStream fds)]
        (doseq [entry entries
                :let [name (str (.getFileName ^Path entry))]
                :when (not (#{"0" "1" "2"} name))]
          (when (and (writable-access? (Files/readAllLines (.resolve infos name)))
                     (.isRegularFile ^BasicFileAttributes
                                     (Files/readAttributes entry BasicFileAttributes
                                                           (make-array LinkOption 0))))
            (reject! :local-custody-extra-writable-file)))))))

(def ^:private directory-roles #{:root :log :storage})

(defn- directory-identity? [identity]
  (and (vector? identity) (= 2 (count identity))
       (every? #(and (integer? %) (<= Long/MIN_VALUE % Long/MAX_VALUE)) identity)))

(defn- private-directory! [^Path path uid gid expected]
  (let [attrs (Files/readAttributes path "unix:uid,gid,mode,dev,ino"
                                    (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))]
    (when-not (and (= uid (get attrs "uid")) (= gid (get attrs "gid"))
                   ;; S_IFDIR | 0700, with no special permission bits.
                   (= 16832 (get attrs "mode"))
                   (= path (.toRealPath path (make-array LinkOption 0))))
      (reject! :local-custody-directory-mismatch))
    (when-not (= expected [(get attrs "dev") (get attrs "ino")])
      (reject! :local-custody-directory-identity-mismatch))))

(defn require-custody! [^Xtdb$Config resolved declaration]
  (let [{:keys [root uid gid directory-identities network-namespace]} declaration]
    (when-not (and (map? declaration) (= #{:root :uid :gid :directory-identities :network-namespace} (set (keys declaration)))
                   (string? root) (not (str/blank? root))
                   (integer? uid) (<= 1 uid Integer/MAX_VALUE)
                   (integer? gid) (<= 1 gid Integer/MAX_VALUE)
                   (network-namespace? network-namespace)
                   (map? directory-identities) (= directory-roles (set (keys directory-identities)))
                   (every? directory-identity? (vals directory-identities))
                   (= 3 (count (set (vals directory-identities)))))
      (reject! :invalid-local-custody))
    (try
      (let [path (Path/of root (make-array String 0))
            log (.getLog resolved) storage (.getStorage resolved)]
        (when-not (and (.isAbsolute path) (= path (.normalize path))
                       (instance? LocalLog$Factory log)
                       (instance? Storage$LocalStorageFactory storage)
                       (= (.resolve path "log") (.getPath ^LocalLog$Factory log))
                       (= (.resolve path "storage") (.getPath ^Storage$LocalStorageFactory storage)))
          (reject! :local-custody-provider-mismatch))
        (require-process! uid gid)
        (require-network-namespace! network-namespace)
        (require-loopback-topology!)
        (require-no-open-sockets!)
        (require-no-extra-writable-files!)
        (doseq [[role directory] [[:root path] [:log (.resolve path "log")]
                                  [:storage (.resolve path "storage")]]]
          (private-directory! directory uid gid (get directory-identities role))))
      (catch java.io.IOException e
        (throw (ex-info "Local custody observation failed."
                        {:error/type :gesso.live.outbox/invalid-host :reason :local-custody-unobservable} e)))
      (catch NumberFormatException _ (reject! :local-custody-unobservable))
      (catch UnsupportedOperationException _ (reject! :local-custody-unobservable))
      (catch java.nio.file.InvalidPathException _ (reject! :invalid-local-custody)))
    resolved))
