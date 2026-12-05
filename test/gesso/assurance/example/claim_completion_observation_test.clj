(ns gesso.assurance.example.claim-completion-observation-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-completion-observation :as completion]
            [gesso.live.consistency.xtdb :as xtdb]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http])
  (:import [java.time Instant]))

(deftest completion-reader-requires-provider-verified-progression
  (let [target "request-list-l1"
        t (Instant/parse "2026-01-01T00:00:00Z")
        earlier (xtdb/basis "xtdb" 1 t)
        later (xtdb/basis "xtdb" 2 (.plusSeconds t 1))
        foreign (xtdb/basis "other" 2 (.plusSeconds t 1))
        regressing (xtdb/basis "xtdb" 3 (.minusSeconds t 1))
        minimum (progression/requirement earlier)
        encode (fn [id minimum basis advances]
                 (http/encode-response-witness
                  {:version 1 :fragment-id id :minimum minimum :basis basis :advances advances}))
        advance (fn [basis] [(progression/advance earlier basis)])
        initial (encode target nil earlier [])
        valid (encode target minimum later (advance later))
        observe #'completion/reader-progression-basis]
    (is (= earlier (observe target nil [initial])))
    (is (= earlier (observe target minimum [(encode target minimum earlier [])])))
    (is (= later (observe target minimum [valid])))
    (doseq [[label wires] [[:missing []]
                           [:duplicate [valid valid]]
                           [:malformed ["malformed"]]
                           [:foreign-target [(encode "other-target" minimum later (advance later))]]
                           [:missing-minimum [(encode target nil later [])]]
                           [:foreign-provider [(encode target minimum :opaque (advance :opaque))]]
                           [:foreign-database [(encode target minimum foreign (advance foreign))]]
                           [:regressing-time [(encode target minimum regressing (advance regressing))]]]]
      (is (nil? (observe target minimum wires)) label))
    (is (nil? (observe target (progression/requirement later)
                       [(encode target (progression/requirement later) earlier
                                [(progression/advance later earlier)])])))))
