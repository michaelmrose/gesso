(ns gesso.assurance.example.reservation-custody-fixture
  "Real directory identity/permissions; native observations remain separate."
  (:require [gesso.live.outbox.host :as host]
            [gesso.live.outbox.local-custody :as custody]
            [clojure.test :refer [is]]
            [xtdb.node :as xtn])
  (:import [java.nio.file Files LinkOption Path CopyOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:dynamic *selected?* false)

(defn- attrs [path]
  (Files/readAttributes ^Path path "unix:uid,gid,dev,ino" (make-array LinkOption 0)))

(defn- permissions! [path mode]
  (Files/setPosixFilePermissions path (PosixFilePermissions/fromString mode)))

(defn configure! [config dir]
  (let [root (.resolve (.toPath dir) "reservation-store")
        paths {:root root :log (.resolve root "log") :storage (.resolve root "storage")}
        a (attrs (.toPath dir)) uid (if (zero? (get a "uid")) 65533 (get a "uid"))
        gid (if (zero? (get a "gid")) 65533 (get a "gid"))]
    (doseq [path (map paths [:root :log :storage])]
      (Files/createDirectories path (make-array FileAttribute 0))
      (permissions! path "rwx------")
      (when (zero? (get (attrs path) "uid"))
        (Files/setAttribute path "unix:gid" (int gid) (make-array LinkOption 0))
        (Files/setAttribute path "unix:uid" (int uid) (make-array LinkOption 0))))
    (assoc config :xtdb-config {:log [:local {:path (str (:log paths))}]
                                :storage [:local {:path (str (:storage paths))}]}
           :local-custody {:root (str root) :uid uid :gid gid
                           :directory-identities (into {} (map (fn [[role path]]
                                                          (let [a (attrs path)] [role [(get a "dev") (get a "ino")]]))) paths)
                           :network-namespace "net:[1]" :standard-io {:stdin [1 1] :output [1 2]}})))

(defn check! [system]
  (let [r (host/read-local-store-binding! system)]
    (is (= :matched-local-store-owner (:status r)))
    (is (= :owned-publication-policy (:policy-profile r)))
    (is (= :matched (get-in r [:manifest :manifest-envelope])))
    (is (= :not-established (:initialization r) (:continuous-isolation r)))
    (is (= :none (:authority r)))
    r))

(defn problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn check-acquisition! [assembly delegate config]
  (let [starts (atom 0)
        original-start xtn/start-node
        root (get-in config [:local-custody :root])
        storage (Path/of (str root "/storage") (make-array String 0))
        saved (.resolveSibling storage "storage-original")]
    (Files/move storage saved (make-array CopyOption 0))
    (try
      (Files/createDirectory storage (make-array FileAttribute 0))
      (permissions! storage "rwx------")
      (let [a (attrs saved)]
        (when (zero? (get (attrs storage) "uid"))
          (Files/setAttribute storage "unix:gid" (int (get a "gid")) (make-array LinkOption 0))
          (Files/setAttribute storage "unix:uid" (int (get a "uid")) (make-array LinkOption 0))))
      (with-redefs [xtn/start-node (fn [& args] (swap! starts inc) (apply original-start args))]
        (let [error (problem #(let [owner (host/start! assembly delegate config)] (host/stop! owner)))]
          (is (some #{:local-custody-directory-identity-mismatch}
                    (map #(-> % ex-data :reason) (take-while some? (iterate ex-cause error)))))
          (is (= :drained (:rollback/status (ex-data error))))
          (is (zero? @starts))))
      (finally
        (Files/delete storage)
        (Files/move saved storage (make-array CopyOption 0))))))

(defn check-private-activation! [owner activate!]
  (let [root (get-in owner [host/config-key :local-custody :root])
        storage (Path/of (str root "/storage") (make-array String 0))]
    (check! owner)
    (is (= :local-custody-owner-not-current
           (:reason (ex-data (problem #(host/read-local-store-binding! (with-meta owner {:copy true})))))))
    (try
      (permissions! storage "rwxr-xr-x")
      (is (= :local-custody-directory-mismatch
             (:reason (ex-data (problem #(activate! (constantly true)))))))
      (finally (permissions! storage "rwx------")))
    (check! owner)))

(defn exercise! [f]
  ;; Deliberately replace only cold process/descriptor and active network
  ;; observations. Effective provider, directory identity, permission and
  ;; all owner checks remain real. Never claim native confinement here.
  (binding [*selected?* true]
    (with-redefs [custody/require-custody! custody/require-store!
                  custody/require-active-network! (constantly {:fixture :not-a-network-observation})]
      (f))))
