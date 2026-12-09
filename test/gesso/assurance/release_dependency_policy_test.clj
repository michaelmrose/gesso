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
        replaced (assoc-in config [:deps 'com.biffweb/xtdb] {:mvn/version "2.0.7"})]
    (is (some #{"src"} (get-in config [:aliases :build :extra-paths])))
    (is (= {:reason :unpublished-biff-xtdb-adapter} (refusal config)))
    (is (= {:reason :temporary-netty-overrides :dependencies #{common buffer}}
           (refusal replaced)))
    (doseq [[removed remaining] [[common buffer] [buffer common]]]
      (is (= {:reason :temporary-netty-overrides :dependencies #{remaining}}
             (refusal (update replaced :deps dissoc removed)))))
    (is (= {:reason :unpublished-biff-xtdb-adapter}
           (refusal (update config :deps dissoc common buffer))))
    (is (nil? (refusal (update replaced :deps dissoc common buffer))))))
