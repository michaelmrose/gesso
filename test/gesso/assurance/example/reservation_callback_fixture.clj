(ns gesso.assurance.example.reservation-callback-fixture
  "Selected installed ingress controls at the request gate/principal handoff."
  (:require [clojure.test :refer [is]]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.outbox.read-frontier :as frontier]))

(defn- check-denial! [response status]
  (is (= status (.statusCode response)))
  (is (= "Command request not admitted." (.body response)))
  (is (= "no-store" (.orElse (.firstValue (.headers response) "cache-control") nil)))
  (is (not (.isPresent (.firstValue (.headers response) "HX-Reswap")))))

(defn check-ingress! [{:keys [node snapshot! basis writer issue! revoke-after-admission
                             admissions principals calls origins send! post! command! routes]}]
  (let [before (snapshot!)
        submitted (frontier/query-options! node)
        executed [@calls @origins]
        admitted @admissions
        resolved @principals
        captured (xtdb/capture-policy-outcomes!
                  node 8
                  (fn []
                    ;; Valid wire commands belong to exactly their declared
                    ;; route; neither the request gate nor the resolver runs.
                    (doseq [[op other] [[:slot/reserve :slot/release]
                                        [:slot/release :slot/reserve]]]
                      (check-denial! (send! writer (get-in routes [op :path]) nil) 405)
                      (check-denial! (post! writer op (command! other (str "wrong-route-" (name op)) basis)) 400))
                    (is (= admitted @admissions))
                    (is (= resolved @principals))
                    ;; Use a fresh real session for each request, revoked by
                    ;; the original admitted gate before principal acquisition.
                    (doseq [op [:slot/reserve :slot/release]]
                      (let [credential (issue! :actor/writer)
                            command (command! op (str "revoked-handoff-" (name op)) basis)
                            prior @admissions
                            identities @principals]
                        (reset! revoke-after-admission credential)
                        (try
                          (check-denial! (post! credential op command) 403)
                          (is (nil? @revoke-after-admission))
                          (is (= (conj prior {:principal :actor/writer :path (get-in routes [op :path])
                                             :command command}) @admissions))
                          (is (= (conj identities nil) @principals))
                          (finally (reset! revoke-after-admission nil)))))))]
    (when (= :threw (:outcome captured)) (throw (:error captured)))
    (is (= :matched-local-policy-outcome-window (:policy-window captured)))
    (is (xtdb/policy-capture-origin-matches? captured node))
    (is (empty? (:calls captured)))
    (is (= executed [@calls @origins]))
    (is (= submitted (frontier/query-options! node)))
    (is (= before (snapshot!)))))
