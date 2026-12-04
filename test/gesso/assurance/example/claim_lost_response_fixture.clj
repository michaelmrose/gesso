(ns gesso.assurance.example.claim-lost-response-fixture
  "Exercise the actual recovery-only HTTP control after response cancellation."
  (:require [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.xml :as xml]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.outbox.read-frontier :as frontier])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(def protected-tables
  #{:requests :request_assignments :memberships :gesso_commands
    :gesso_transition_evidence :gesso_initializations :gesso_publication_manifests})

(defn- header [response k]
  (.orElse (.firstValue (.headers response) k) nil))

(defn recover! [node page post-wire! principal original attempt expected settlement!]
  (let [control (re-find #"<button\b[^>]*id=\"claim-recover\"[^>]*>.*?</button>" (.body page))
        csrf (some-> control (.getBytes StandardCharsets/UTF_8)
                     ByteArrayInputStream. xml/parse :attrs :data-csrf)
        wire (protocol/command->wire attempt)
        submit! (fn [gate token] (post-wire! gate principal wire false true {:csrf token}))
        submitted (frontier/query-options! node)
        unauthorized-status (atom nil)
        window (xtdb/capture-policy-outcomes!
                node 8
                (fn []
                  (doseq [[gate token] [["no" csrf] ["yes" nil] ["yes" (str csrf "-wrong")]]]
                    (let [response (submit! gate token)]
                      (when (= "no" gate) (reset! unauthorized-status (.statusCode response)))
                      (is (= 403 (.statusCode response)))
                      (is (= "Command request not admitted." (.body response)))
                      (is (= "no-store" (header response "cache-control")))))
                  (let [response (submit! "yes" csrf)
                        settled (settlement! {:status (.statusCode response) :body (.body response)})]
                    (is (= 200 (.statusCode response)))
                    (is (= "no-store" (header response "cache-control")))
                    (is (= "none" (header response "hx-reswap")))
                    (is (= expected (select-keys settled [:resolution :outcome])))
                    (is (= (:command-id original) (:command-id attempt) (:command-id settled)))
                    (is (= (:execution-id attempt) (:execution-id settled)))
                    {:command original :recovery-command attempt :http-status (.statusCode response)
                     :settlement settled})))]
    (is (and (string? csrf) (not (str/blank? csrf))))
    (is (= (dissoc original :execution-id) (dissoc attempt :execution-id)))
    (is (not= (:execution-id original) (:execution-id attempt)))
    (when (= :threw (:outcome window)) (throw (:error window)))
    (is (= :matched-local-policy-outcome-window (:policy-window window)))
    (is (xtdb/policy-capture-origin-matches? window node))
    (is (empty? (:calls window)))
    (is (= submitted (frontier/query-options! node)))
    (assoc (:result window) :unauthorized-status @unauthorized-status)))
