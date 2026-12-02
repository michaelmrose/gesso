(ns gesso.live.outbox.local-custody
  "Opt-in Linux local-provider custody check. Observes configuration and
   filesystem permissions before acquisition; not a continuous isolation proof."
  (:require [clojure.string :as str])
  (:import [java.nio.file Files LinkOption Path]
           [xtdb.api Xtdb$Config]
           [xtdb.api.log LocalLog$Factory]
           [xtdb.api.storage Storage$LocalStorageFactory]))

(defn- reject! [reason]
  (throw (ex-info "Local mapped-provider custody refused."
                  {:error/type :gesso.live.outbox/invalid-host :reason reason})))

(defn- identity-matches? [uid gid]
  (let [status (into {} (map #(str/split % #":\s*" 2))
                     (filter #(re-find #"^(Uid|Gid):" %)
                             (Files/readAllLines (Path/of "/proc/self/status" (make-array String 0)))))]
    (and (= (repeat 4 (str uid)) (str/split (get status "Uid" "") #"\s+"))
         (= (repeat 4 (str gid)) (str/split (get status "Gid" "") #"\s+")))))

(defn- private-directory! [^Path path uid gid]
  (let [attrs (Files/readAttributes path "unix:uid,gid,mode"
                                    (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))]
    (when-not (and (= uid (get attrs "uid")) (= gid (get attrs "gid"))
                   ;; S_IFDIR | 0700, with no special permission bits.
                   (= 16832 (get attrs "mode"))
                   (= path (.toRealPath path (make-array LinkOption 0))))
      (reject! :local-custody-directory-mismatch))))

(defn require-custody! [^Xtdb$Config resolved declaration]
  (let [{:keys [root uid gid]} declaration]
    (when-not (and (map? declaration) (= #{:root :uid :gid} (set (keys declaration)))
                   (string? root) (not (str/blank? root))
                   (integer? uid) (<= 1 uid Integer/MAX_VALUE)
                   (integer? gid) (<= 1 gid Integer/MAX_VALUE))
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
        (when-not (identity-matches? uid gid)
          (reject! :local-custody-process-mismatch))
        (doseq [directory [path (.resolve path "log") (.resolve path "storage")]]
          (private-directory! directory uid gid)))
      (catch java.io.IOException e
        (throw (ex-info "Local custody observation failed."
                        {:error/type :gesso.live.outbox/invalid-host :reason :local-custody-unobservable} e)))
      (catch UnsupportedOperationException _ (reject! :local-custody-unobservable))
      (catch java.nio.file.InvalidPathException _ (reject! :invalid-local-custody)))
    resolved))
