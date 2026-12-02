(ns gesso.assurance.local-provider-custody-test
  "Opt-in Linux test: run as the non-root service identity."
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.outbox.local-custody :as custody]
            [xtdb.node :as xtn])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest resolved-local-provider-custody
  (let [root (Files/createTempDirectory "gesso-custody-" (make-array FileAttribute 0))
        log (.resolve root "log") storage (.resolve root "storage")
        private (PosixFilePermissions/fromString "rwx------")
        attrs (Files/readAttributes root "unix:uid,gid" (make-array LinkOption 0))
        declaration {:root (str root) :uid (get attrs "uid") :gid (get attrs "gid")}
        opts {:log [:local {:path (str log)}] :storage [:local {:path (str storage)}]}
        resolved (xtn/->config opts)]
    (try
      (doseq [path [log storage]]
        (Files/createDirectory path (into-array FileAttribute [(PosixFilePermissions/asFileAttribute private)])))
      (is (pos? (:uid declaration)) "Must run with the non-root service identity")
      (is (identical? resolved (custody/require-custody! resolved declaration)))
      (is (= :invalid-local-custody (reason #(custody/require-custody! resolved (assoc declaration :extra true)))))
      (is (= :local-custody-process-mismatch (reason #(custody/require-custody! resolved (update declaration :uid inc)))))
      (is (= :local-custody-provider-mismatch (reason #(custody/require-custody! (xtn/->config {}) declaration))))
      (Files/setPosixFilePermissions storage (PosixFilePermissions/fromString "rwxr-x---"))
      (is (= :local-custody-directory-mismatch (reason #(custody/require-custody! resolved declaration))))
      (Files/delete storage)
      (is (= :local-custody-unobservable (reason #(custody/require-custody! resolved declaration))))
      (Files/createSymbolicLink storage log (make-array FileAttribute 0))
      (is (= :local-custody-directory-mismatch (reason #(custody/require-custody! resolved declaration))))
      (finally
        (doseq [path [storage log root]] (Files/deleteIfExists path))))))
