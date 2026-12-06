(ns gesso.assurance.operational-claim-browser-job
  "Fresh advanced Claim and Reservation builds followed by installed Chromium observations.
   The ordinary JVM suite never launches this explicit job."
  (:require [clojure.java.io :as io]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-browser-observation :as browser]
            [gesso.assurance.example.reservation-browser-observation :as reservation-browser]
            [gesso.assurance.operational-browser-inventory :as contract]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-provider-profile :as providers]
            [gesso.assurance.operational-browser-settlement :as settlement]
            [gesso.assurance.operational-browser-adapter :as adapter]
            [gesso.assurance.operational-rule-reader-job :as reader-job]
            [gesso.live.browser.chromium :as chromium]
            [gesso.assurance.operational-job-observation :as observation]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint])
  (:import [java.nio.file Files]))

(defn- stage! [id f]
  ;; A returned observer is not necessarily a passing observation. Retain
  ;; the last entered boundary even if an external call never returns.
  (prn {:operational-browser-stage id :event :started})
  (flush)
  (let [result (f)]
    (prn {:operational-browser-stage id :event :returned})
    (flush)
    result))

(defn- observe-adapter-reports! [binding]
  (let [report {:scope :reviewed-pure-browser-adapter-v1
                :run-fingerprint (:run-fingerprint binding)
                :tests (reader-job/observe-tests! adapter/required-tests)}
        settlement-report {:scope :reviewed-browser-settlement-v1
                           :run-fingerprint (:run-fingerprint binding)
                           :tests (select-keys (:tests report) settlement/required-test-ids)}]
    (when-not (and (adapter/complete-report? report binding)
                   (settlement/complete-report? settlement-report binding))
      (throw (ex-info "Incomplete browser adapter or settlement observations." {})))
    {:pure-adapter report :optimistic-settlement settlement-report}))

(defn execute! []
  (let [dir (.toFile (Files/createTempDirectory "gesso-operational-browser-"
                                                (make-array java.nio.file.attribute.FileAttribute 0)))
        path (.getPath (io/file dir "claim.js"))
        verify! #(build/verify-generated-artifact!
                   (entrypoint/compile-browser-assembly! (boot/browser-declaration)) path)]
    (try
      (let [observe-inputs! #(inputs/observe! :browser (chromium/chromium-executable))
            before (observe-inputs!)
            provider-binding (or (:binding (observation/current-context)) {:run-fingerprint "standalone"})
            compiler-provider (providers/observe! provider-binding :compiler)
            require-inputs! #(inputs/require-current! before (observe-inputs!))
            built (stage! :claim-build #(boot/build-browser! path))
            _ (require-inputs!)
            _ (when-not (= built (verify!))
                (throw (ex-info "Fresh Claim artifact changed before browser execution." {})))
            observed (stage! :matrix #(browser/run-observation! path "matrix"))
            _ (prn (:report observed))
            report (contract/compare! built (verify!) observed)
            pending (stage! :pending-reload #(browser/run-observation! path "pending-reload"))
            held (contract/compare-pending! built (verify!) pending)
            committed (stage! :unresolved-reload #(browser/run-observation! path "unresolved-reload"))
            _ (when-not (true? (:passed? committed))
                (throw (ex-info "Committed response-loss browser observation failed."
                                {:phase :unresolved-reload
                                 :counts (get-in committed [:facts :startup :counts])})))
            missing (stage! :missing-reload #(browser/run-observation! path "missing-reload"))
            unresolved (contract/compare-unresolved! built (verify!) committed missing)
            reservation (stage! :reservation-browser #(reservation-browser/build-and-execute! require-inputs!))
            binding (:binding (observation/current-context))
            adapter-reports (when (= contract/job-id (:job-id (observation/current-context)))
                              (stage! :pure-adapter #(observe-adapter-reports! binding)))
            input-report (assoc (inputs/report! before (observe-inputs!)
                                  {:claim (:artifact built) :reservation (get-in reservation [:built :artifact])}
                                  {:claim (:artifact (verify!)) :reservation (get-in reservation [:verified :artifact])})
                           :run-fingerprint (get-in (observation/current-context) [:binding :run-fingerprint]))
            reports (merge {:browser report :pending-reload held :unresolved-reload unresolved
                     :reservation-browser (:report reservation) :build-inputs input-report
                     :assembly-receipts {:claim built :reservation (:built reservation)}}
                      adapter-reports)]
        (when-not (= compiler-provider (providers/observe! provider-binding :compiler))
          (throw (ex-info "Compiler provider changed." {})))
        (observation/emit! contract/job-id (assoc reports :compiler-provider compiler-provider))
        reports)
      (finally
        (doseq [file (reverse (file-seq dir))] (io/delete-file file))))))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Claim browser job takes no arguments." {})))
  (try (execute!) (finally (shutdown-agents))))
