(ns gesso.live.outbox.local-store-owner-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.live.application-preflight.fixture :as fixture]
            [gesso.live.outbox.local-store-owner :as owner]
            [xtdb.node :as xtn]))

(defn- config [log storage]
  (xtn/->config {:log [:local {:path log}]
                 :storage [:local {:path storage}]}))

(defn- reserve-reason [config]
  (try (let [release! (owner/reserve! config)] (release!) :acquired-and-released)
       (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest local-paths-remain-reserved-until-exact-owner-release
  (fixture/with-temp-dir
   (fn [root]
     (let [log (str root "/log") storage (str root "/storage")
           original (config log storage)
           release! (owner/reserve! original)]
       (try
         (doseq [other [(config (str root "/./log") (str root "/other"))
                        (config (str root "/other") (str storage "/nested"))
                        (config storage log)
                        (config (str root) (str root "/other"))]]
           (is (= :local-provider-owner-outstanding (reserve-reason other))))
         (let [independent! (owner/reserve! (config (str root "/log2") (str root "/storage2")))]
           (try (is (fn? independent!)) (finally (independent!))))
         (release!)
         (let [successor! (owner/reserve! original)]
           (try
             (release!)
             (is (= :local-provider-owner-outstanding (reserve-reason original)))
             (finally (successor!))))
         (is (= :acquired-and-released (reserve-reason original)))
         (finally (release!)))))))
