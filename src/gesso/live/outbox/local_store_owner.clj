(ns gesso.live.outbox.local-store-owner
  "Same-process reservation for selected local provider paths. Not a cross-
   process lock, filesystem identity attestation or general writer proof."
  (:import [java.nio.file Path]
           [xtdb.api Xtdb$Config]
           [xtdb.api.log LocalLog$Factory]
           [xtdb.api.storage Storage$LocalStorageFactory]))

(defonce ^:private reservations (atom {}))

(defn- canonical-path ^Path [^Path path]
  (.toPath (.getCanonicalFile (.toFile path))))

(defn- overlaps? [^Path a ^Path b]
  (or (.startsWith a b) (.startsWith b a)))

(defn reserve!
  "Reserve the resolved local log/storage paths before provider acquisition.
   The returned idempotent release belongs to this reservation alone. The
   host must retain it until provider close and policy release succeed.
   Assumes stable pathname/mount custody and a single trusted JVM registry."
  [^Xtdb$Config config]
  (let [log (.getLog config)
        storage (.getStorage config)
        paths (cond-> #{}
                (instance? LocalLog$Factory log)
                (conj (canonical-path (.getPath ^LocalLog$Factory log)))
                (instance? Storage$LocalStorageFactory storage)
                (conj (canonical-path (.getPath ^Storage$LocalStorageFactory storage))))
        token (Object.)]
    (locking reservations
      (when (some true? (for [path paths existing (mapcat val @reservations)]
                          (overlaps? path existing)))
        (throw (ex-info "Local provider paths remain reserved by an owner."
                        {:error/type :gesso.live.outbox/invalid-host
                         :reason :local-provider-owner-outstanding})))
      (when (seq paths) (swap! reservations assoc token paths)))
    (fn [] (locking reservations (swap! reservations dissoc token)) nil)))
