(ns gesso.assurance.reference-reviewed-source-inventory-test
  "Check the literal reviewed-source pins without loading the provider.
   Matching bytes do not establish semantic or loaded-code correspondence."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io PushbackReader)
           (java.security MessageDigest)
           (java.util HexFormat)))

(def ^:private inventories
  ["gesso/assurance/reference_writer_classification.clj"
   "gesso/assurance/reference_source_envelope_argument.clj"
   "gesso/assurance/reference_source_write_argument.clj"
   "gesso/assurance/reference_read_only_replay_argument.clj"
   "gesso/assurance/reference_command_attribution_argument.clj"])

(defn- declared-inventories [path]
  (with-open [r (PushbackReader. (io/reader (io/resource path)))]
    (binding [*read-eval* false]
      (loop [found []]
        (let [form (read {:eof ::eof :read-cond :allow :features #{:clj}} r)]
          (cond
            (= ::eof form) found
            (and (seq? form) (= 'def (first form))
                 (= 'reviewed-sources (second form)))
            (recur (conj found (nth form 2)))
            :else (recur found)))))))

(defn- resource-digest [path]
  (when-let [resource (io/resource path)]
    (with-open [in (io/input-stream resource)]
      (.formatHex (HexFormat/of)
                  (.digest (MessageDigest/getInstance "SHA-256")
                           (.readAllBytes in))))))

(deftest reviewed-source-inventories-match-current-resources
  (doseq [owner inventories]
    (testing owner
      (let [declared (declared-inventories owner)
            pins (first declared)]
        (is (= 1 (count declared)))
        (is (and (map? pins) (seq pins)))
        (doseq [[path expected] pins]
          (is (= expected (resource-digest path))
              (str "Review the changed resource before updating its pin: " path)))))))
