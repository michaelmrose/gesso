(ns gesso.assurance.release-dependency-policy-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.release-dependency-policy :as policy]))

(defn- refusal [config]
  (try
    (policy/require-packageable! config)
    nil
    (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest temporary-dependency-blockers-are-independent
  (let [config (edn/read-string (slurp "deps.edn"))
        common 'io.netty/netty-common
        buffer 'io.netty/netty-buffer
        ;; Counterfactual only: a coordinate is not a qualified provider.
        replaced (assoc-in config [:deps 'com.biffweb/xtdb] {:mvn/version "2.0.7"})
        ;; Exercise the historical exclusion with a deliberately old pair,
        ;; not the experimental branch's newly aligned coordinates.
        old-pair (reduce #(assoc-in %1 [:deps %2] {:mvn/version "4.2.9.Final"})
                         replaced [common buffer])]
    (is (some #{"src"} (get-in config [:aliases :build :extra-paths])))
    (is (= {:reason :unpublished-biff-xtdb-adapter} (refusal config)))
    (is (= {:reason :temporary-netty-overrides :dependencies #{common buffer}}
           (refusal old-pair)))
    (doseq [[removed remaining] [[common buffer] [buffer common]]]
      (is (= {:reason :temporary-netty-overrides :dependencies #{remaining}}
             (refusal (update old-pair :deps dissoc removed)))))
    (is (= {:reason :unpublished-biff-xtdb-adapter}
           (refusal (update config :deps dissoc common buffer))))
    (is (nil? (refusal replaced)))
    (is (nil? (refusal (update old-pair :deps dissoc common buffer))))))

(deftest experimental-netty-coordinates-are-aligned
  (let [project (edn/read-string (slurp "deps.edn"))
        core? (fn [[lib _]] (and (= "io.netty" (namespace lib))
                                 (not (.startsWith (name lib) "netty-tcnative"))))
        base (into {} (filter core?) (:deps project))
        aleph (into {} (filter core?) (get-in project [:aliases :aleph-integration :extra-deps]))]
    (is (= 13 (count base)))
    (is (= 6 (count aleph)))
    (is (= #{"4.2.19.Final"} (set (map :mvn/version (vals (merge base aleph))))))
    (is (not (contains? base 'io.netty/netty-resolver-dns)))
    (is (not (contains? (:deps project) 'aleph/aleph)))))
