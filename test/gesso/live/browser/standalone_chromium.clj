(ns gesso.live.browser.standalone-chromium
  "Observe the generated standalone cljs.test page in real Chromium time."
  (:require [gesso.live.browser.chromium :as chromium]))

(def ^:private terminal-predicate
  "() => ['pass', 'fail', 'runtime-error'].includes(document.body?.getAttribute('data-gesso-test-status'))")

(def ^:private completion-timeout-ms 600000)

(defn observe!
  [executable url dump-file]
  ;; Unlike --dump-dom with a virtual-time budget, this waits for cljs.test
  ;; to report a terminal result, including when asynchronous work is pending.
  (let [harness (chromium/start! {:chromium-executable executable
                                  :launch-timeout-ms 60000
                                  :args ["--disable-gpu" "--disable-dev-shm-usage"
                                         "--allow-file-access-from-files"]})]
    (try
      (let [context (chromium/new-context! harness {:timeout-ms completion-timeout-ms
                                                    :navigation-timeout-ms 300000})]
        (try
          (let [page (chromium/new-page! context)
                dump! #(spit dump-file (chromium/evaluate page "document.documentElement.outerHTML"))]
            (try
              (chromium/navigate! page url)
              (println "Chromium awaiting terminal reporter; timeout-ms:" completion-timeout-ms)
              (flush)
              (chromium/wait-for-js! page terminal-predicate)
              (dump!)
              (println "Chromium terminal reporter observed")
              (flush)
              (catch Throwable failure
                ;; Preserve the original wait/navigation failure even if the
                ;; page crashed and can no longer supply a diagnostic dump.
                (try (dump!)
                     (catch Throwable diagnostic
                       (when-not (identical? failure diagnostic)
                         (.addSuppressed failure diagnostic))))
                ;; The parent streams stdout/stderr. Emit and flush the exact
                ;; failure and any captured progress before closing the browser.
                (try
                  (prn {:dump dump-file
                        :message (ex-message failure)
                        :data (ex-data failure)
                        :diagnostics (chromium/diagnostics context)})
                  (flush)
                  (catch Throwable diagnostic
                    (when-not (identical? failure diagnostic)
                      (.addSuppressed failure diagnostic))))
                (throw failure))))
          (finally (chromium/close-context! context))))
      (finally (chromium/stop! harness)))))

(defn -main [executable url dump-file]
  (observe! executable url dump-file))
