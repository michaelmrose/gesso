(ns gesso.live.browser.readiness-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.browser.chromium :as chromium]
            [gesso.live.browser.readiness :as readiness]))

(deftest probe-refuses-unusable-browser-and-cleans-up
  (doseq [[navigation-error document expected]
          [[nil "ready" :environment-ready]
           [(ex-info "wrapper" {} (Exception. "net::ERR_BLOCKED_BY_ADMINISTRATOR"))
            nil :managed-navigation-block]
           [(Exception. "net::ERR_CONNECTION_REFUSED") nil :navigation-failed]
           [nil "wrong" :probe-document-mismatch]]]
    (let [calls (atom [])
          url (atom nil)
          options {:args ["--disable-dev-shm-usage"]}
          result (with-redefs [chromium/start! (fn [opts]
                                                (swap! calls conj [:start opts])
                                                {:chromium-executable "test-chromium"})
                               chromium/new-context! (constantly :context)
                               chromium/new-page! (constantly :page)
                               chromium/navigate! (fn [_ target]
                                                    (reset! url target)
                                                    (swap! calls conj :navigate)
                                                    (is (re-find #"gesso-browser-probe" (slurp target)))
                                                    (when navigation-error
                                                      (throw navigation-error)))
                               chromium/evaluate (fn [& _]
                                                   (swap! calls conj :evaluate)
                                                   document)
                               chromium/close-context! (fn [_] (swap! calls conj :close))
                               chromium/stop! (fn [_] (swap! calls conj :stop))]
                   (try (readiness/preflight! {:launch-options options :error-type ::probe-error})
                        (catch clojure.lang.ExceptionInfo e
                          (is (= ::probe-error (:error/type (ex-data e))))
                          (when navigation-error (is (identical? navigation-error (ex-cause e))))
                          (ex-data e))))]
      (is (= expected (or (:status result) (:reason result))))
      (when (= :environment-ready expected)
        (is (false? (:browser-convergence-verified? result))))
      (is (= (cond-> [[:start options] :navigate]
               (not navigation-error) (conj :evaluate)
               true (into [:close :stop]))
             @calls))
      (is (thrown? java.io.IOException (slurp @url))))))
