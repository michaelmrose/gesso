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

(deftest cleanup-failures-preserve-primary-probe-diagnostic
  (doseq [navigation-fails? [true false]]
    (let [navigation-error (Exception. "net::ERR_BLOCKED_BY_ADMINISTRATOR")
          context-error (Exception. "context cleanup")
          browser-error (Exception. "browser cleanup")
          calls (atom [])
          url (atom nil)
          failure (with-redefs [chromium/start! (constantly {:chromium-executable "test"})
                                chromium/new-context! (constantly :context)
                                chromium/new-page! (constantly :page)
                                chromium/navigate! (fn [_ target]
                                                     (reset! url target)
                                                     (when navigation-fails?
                                                       (throw navigation-error)))
                                chromium/evaluate (constantly "ready")
                                chromium/close-context! (fn [_]
                                                          (swap! calls conj :close)
                                                          (throw context-error))
                                chromium/stop! (fn [_]
                                                 (swap! calls conj :stop)
                                                 (throw browser-error))]
                    (try (readiness/preflight! {:launch-options {} :error-type ::probe-error})
                         nil
                         (catch Throwable cause cause)))]
      (is (= [:close :stop] @calls))
      (is (thrown? java.io.IOException (slurp @url)))
      (if navigation-fails?
        (do (is (= :managed-navigation-block (:reason (ex-data failure))))
            (is (identical? navigation-error (ex-cause failure)))
            (is (= [context-error browser-error] (vec (.getSuppressed ^Throwable failure)))))
        (do (is (identical? context-error failure))
            (is (= [browser-error] (vec (.getSuppressed ^Throwable failure)))))))))

(deftest navigation-classification-terminates-on-repeated-cause-identity
  ;; Bound the adversarial cause accessor so a regressed classifier fails
  ;; promptly instead of hanging the entire test JVM on the cycle.
  (let [visits (atom 0)
        self (atom nil)
        cyclic (proxy [Exception] ["ordinary navigation failure"]
                 (getCause []
                   (when (> (swap! visits inc) 1)
                     (throw (AssertionError. "Repeated cause was revisited")))
                   @self))]
    (reset! self cyclic)
    (is (= :navigation-failed (readiness/navigation-failure-reason cyclic)))
    (is (= 1 @visits)))
  (let [a (Exception. "outer")
        b (Exception. "net::ERR_BLOCKED_BY_ADMINISTRATOR")]
    (.initCause a b)
    (.initCause b a)
    (is (= :managed-navigation-block (readiness/navigation-failure-reason a))))
  (let [visits (atom 0)
        a (proxy [Exception] ["outer"]
            (getCause []
              (when (> (swap! visits inc) 1)
                (throw (AssertionError. "Repeated cause was revisited")))
              (proxy-super getCause)))
        b (Exception. "inner")]
    (.initCause a b)
    (.initCause b a)
    (is (= :navigation-failed (readiness/navigation-failure-reason a)))
    (is (= 1 @visits)))
  (is (= :navigation-failed (readiness/navigation-failure-reason nil))))
