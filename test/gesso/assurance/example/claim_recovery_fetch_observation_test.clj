(ns gesso.assurance.example.claim-recovery-fetch-observation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-recovery-fetch-observation :as observation]
            [gesso.live.browser.chromium :as chromium]))

(deftest completed-body-requires-the-exact-recovery-response
  (let [url "http://fixture/operations/request/claim"
        record {"url" url "requestBody" "command=exact" "status" 403
                "cacheControl" "no-store" "done" true "body" "actual response"}
        read-body (fn [records]
                    (with-redefs [chromium/wait-for-js! (fn [page predicate]
                                                         (is (= :page page))
                                                         (is (re-find #"record.done" predicate)))
                                  chromium/evaluate (fn [_ _] records)]
                      (observation/body! :page url "command=exact" 403 "no-store")))]
    (is (= "actual response" (read-body [record])))
    (doseq [records [[] [record record]
                     [(assoc record "done" false)]
                     [(assoc record "requestBody" "command=other")]
                     [(assoc record "url" "http://fixture/other")]
                     [(assoc record "status" 200)]
                     [(assoc record "cacheControl" "public")]
                     [(dissoc record "body")]
                     [(assoc record "error" "aborted")]]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did not match" (read-body records))))))
