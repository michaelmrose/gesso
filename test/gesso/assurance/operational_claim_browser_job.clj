(ns gesso.assurance.operational-claim-browser-job
  "Fresh advanced Claim build followed by actual installed Chromium matrix.
   The ordinary JVM suite never launches this explicit job."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-browser-observation :as browser]
            [gesso.assurance.operational-browser-inventory :as contract]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.nio.file Files]))

(defn execute! []
  (let [dir (.toFile (Files/createTempDirectory "gesso-operational-browser-"
                                                (make-array java.nio.file.attribute.FileAttribute 0)))
        path (.getPath (io/file dir "claim.js"))
        verify! #(build/verify-generated-artifact!
                   (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)]
    (try
      (let [built (boot/build-browser! path)
            _ (when-not (= built (verify!))
                (throw (ex-info "Fresh Claim artifact changed before browser execution." {})))
            observed (browser/run-observation! path "matrix")
            _ (prn (:report observed))
            report (contract/compare! built (verify!) observed)
            pending (browser/run-observation! path "pending-reload")
            held (contract/compare-pending! built (verify!) pending)
            committed (browser/run-observation! path "unresolved-reload")
            missing (browser/run-observation! path "missing-reload")
            unresolved (contract/compare-unresolved! built (verify!) committed missing)
            reports {:browser report :pending-reload held :unresolved-reload unresolved}]
        (observation/emit! contract/job-id reports)
        reports)
      (finally
        (doseq [file (reverse (file-seq dir))] (io/delete-file file))))))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Claim browser job takes no arguments." {})))
  (try (execute!) (finally (shutdown-agents))))
