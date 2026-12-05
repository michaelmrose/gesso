(ns gesso.assurance.reference-reviewed-source-inventory-test
  "Check the literal reviewed-source pins without loading the provider.
   Matching bytes do not establish semantic or loaded-code correspondence."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]])
  (:import (clojure.lang LispReader$Resolver)
           (java.io PushbackReader)
           (java.security MessageDigest)
           (java.util HexFormat)))

(def ^:private inventories
  [["gesso/assurance/reference_writer_classification.clj" 'reviewed-sources]
   ["gesso/assurance/reference_source_envelope_argument.clj" 'reviewed-sources]
   ["gesso/assurance/reference_source_write_argument.clj" 'reviewed-sources]
   ["gesso/assurance/reference_read_only_replay_argument.clj" 'reviewed-sources]
   ["gesso/assurance/reference_command_attribution_argument.clj" 'reviewed-sources]
   ["gesso/assurance/operational_reservation_writer_boundary.clj" 'reviewed-reservation-sources]])

(defn- declared-inventories [path inventory]
  (with-open [r (PushbackReader. (io/reader (io/resource path)))]
    (binding [*read-eval* false]
      (let [opts {:eof ::eof :read-cond :allow :features #{:clj}}
            declaration (read opts r)
            aliases (into {}
                          (for [clause (drop 2 declaration)
                                :when (and (seq? clause) (= :require (first clause)))
                                spec (rest clause)
                                :when (vector? spec)
                                :let [options (apply hash-map (rest spec))
                                      alias (or (:as options) (:as-alias options))]
                                :when alias]
                            [alias (first spec)]))]
        ;; Resolve reader aliases from the source declaration, without
        ;; requiring or evaluating any of its implementation namespaces.
        (binding [*reader-resolver*
                  (reify LispReader$Resolver
                    (currentNS [_] (second declaration))
                    (resolveAlias [_ sym] (get aliases sym))
                    (resolveClass [_ sym] nil)
                    (resolveVar [_ sym] nil))]
          (loop [found []]
            (let [form (read opts r)]
              (cond
                (= ::eof form) found
                (and (seq? form) (= 'def (first form))
                     (= inventory (second form)))
                (recur (conj found (nth form 2)))
                :else (recur found)))))))))

(defn- resource-digest [path]
  (when-let [resource (io/resource path)]
    (with-open [in (io/input-stream resource)]
      (.formatHex (HexFormat/of)
                  (.digest (MessageDigest/getInstance "SHA-256")
                           (.readAllBytes in))))))

(deftest reviewed-source-inventories-match-current-resources
  (doseq [[owner inventory] inventories]
    (testing owner
      (let [declared (declared-inventories owner inventory)
            pins (first declared)]
        (is (= 1 (count declared)))
        (is (and (map? pins) (seq pins)))
        (doseq [[path expected] pins]
          (is (= expected (resource-digest path))
              (str "Review the changed resource before updating its pin: " path)))))))
