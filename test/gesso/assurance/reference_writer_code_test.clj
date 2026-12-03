(ns gesso.assurance.reference-writer-code-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-writer-code :as code])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest ordered-input-content-is-bound-without-attestation
  (let [original (System/getProperty "java.class.path")
        root (.toFile (Files/createTempDirectory "writer-code-test-" (make-array FileAttribute 0)))
        sources (io/file root "sources")
        source (io/file sources "rule.clj")
        dependency (io/file root "dependency.jar")
        select! (fn [& paths] (System/setProperty "java.class.path" (str/join File/pathSeparator (map str paths))))]
    (try
      (.mkdir sources)
      (spit source "original source")
      (spit dependency "original dependency")
      (select! sources dependency)
      (let [observed (code/observe!)]
        (is (= 2 (:classpath-entry-count observed)))
        (is (= :not-established (:loaded-code-attestation observed) (:writer-exclusion observed)))
        (is (= observed (code/require-current! observed)))
        (spit source "changed source!")
        (is (= :writer-code-boundary-changed (reason #(code/require-current! observed))))
        (spit source "original source")
        (spit dependency "changed dependency!")
        (is (= :writer-code-boundary-changed (reason #(code/require-current! observed))))
        (spit dependency "original dependency")
        (select! dependency sources)
        (is (= :writer-code-boundary-changed (reason #(code/require-current! observed))))
        (select! sources dependency)
        (is (= observed (code/require-current! observed)))
        (.delete dependency)
        (is (= :missing-writer-classpath-input (reason #(code/require-current! observed)))))
      (finally
        (System/setProperty "java.class.path" original)
        (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))
