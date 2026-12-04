(ns gesso.assurance.reference-writer-code-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.reference-writer-code :as code]
            [gesso.live.consistency.xtdb :as adapter]
            [com.biffweb.xtdb :as biff]
            [xtdb.api :as raw])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]))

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

(deftest full-byte-observation-with-reused-buffer
  (let [original (System/getProperty "java.class.path")
        root (.toFile (Files/createTempDirectory "writer-code-bytes-" (make-array FileAttribute 0)))
        sources (io/file root "sources")
        dependency (io/file root "dependency.jar")
        empty (io/file sources "empty.clj")
        tail (io/file sources "tail.clj")
        bytes (byte-array (map unchecked-byte (range (+ (* 128 1024) 17))))
        put! (fn [f bs] (with-open [out (io/output-stream f)] (.write out ^bytes bs)))
        sha (fn [v] (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") v)))
        fingerprint (fn [v] (sha (.getBytes (pr-str v) java.nio.charset.StandardCharsets/UTF_8)))]
    (try
      (.mkdir sources)
      (put! dependency bytes)
      (spit empty "")
      (spit tail "short")
      (System/setProperty "java.class.path"
                          (str/join File/pathSeparator (map str [dependency sources dependency])))
      (let [expected (fingerprint [[(.getCanonicalPath dependency) [:file (sha bytes)]]
                                   [(.getCanonicalPath sources)
                                    [:directory (fingerprint [["empty.clj" (sha (byte-array 0))]
                                                              ["tail.clj" (sha (.getBytes "short" java.nio.charset.StandardCharsets/UTF_8))]])]]
                                   [(.getCanonicalPath dependency) [:file (sha bytes)]]])
            observed (code/observe!)
            path (.toPath dependency)
            mtime (Files/getLastModifiedTime path (make-array java.nio.file.LinkOption 0))
            changed (aclone bytes)]
        (is (= expected (:classpath-sha256 observed)))
        (is (= 3 (:classpath-entry-count observed)))
        (aset-byte changed (dec (alength changed)) (unchecked-byte 99))
        (put! dependency changed)
        (Files/setLastModifiedTime path mtime)
        (is (= (alength bytes) (Files/size path)))
        (is (= mtime (Files/getLastModifiedTime path (make-array java.nio.file.LinkOption 0))))
        (is (= :writer-code-boundary-changed (reason #(code/require-current! observed))))
        (put! dependency bytes)
        (is (= observed (code/require-current! observed)))
        (spit empty "new contents")
        (is (= :writer-code-boundary-changed (reason #(code/require-current! observed)))))
      (finally
        (System/setProperty "java.class.path" original)
        (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))

(deftest writer-fingerprint-independent-of-diagnostic-print-bindings
  (let [original (System/getProperty "java.class.path")
        root (.toFile (Files/createTempDirectory "writer-code-print-" (make-array FileAttribute 0)))
        dependency (io/file root "dependency.jar")]
    (try
      (spit dependency "before")
      (System/setProperty "java.class.path" (str dependency))
      (let [expected (code/observe!)]
        (doseq [settings [{#'*print-length* 0}
                          {#'*print-level* 1}
                          {#'*print-readably* false}
                          {#'*print-dup* true}]]
          (with-bindings settings
            (is (= expected (code/observe!)))
            (is (= expected (code/require-current! expected)))))
        (binding [*print-length* 0]
          (let [before (code/observe!)]
            (spit dependency "after!")
            (is (= :writer-code-boundary-changed
                   (reason #(code/require-current! before)))))))
      (finally
        (System/setProperty "java.class.path" original)
        (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))

(deftest all-reviewed-adapter-roots-are-bound
  (let [original (System/getProperty "java.class.path")
        root (.toFile (Files/createTempDirectory "writer-code-roots-" (make-array FileAttribute 0)))
        dependency (io/file root "dependency.jar")
        adapter-roots [#'adapter/execute-tx! #'adapter/submit-tx!
                       #'adapter/execute-tx-from! #'adapter/submit-tx-from!
                       #'adapter/execute-tx-task #'adapter/submit-tx-task]
        roots (into adapter-roots [#'raw/execute-tx #'raw/submit-tx
                                   #'biff/execute-tx #'biff/submit-tx])]
    (try
      (spit dependency "unchanged dependency")
      (System/setProperty "java.class.path" (str dependency))
      (let [observed (code/observe!)
            legacy (assoc observed :profile :selected-in-process-writer-code-v1
                                   :selected-var-roots (vec (sort (map str (concat (take 2 adapter-roots) (drop 6 roots))))))]
        (is (= :selected-in-process-writer-code-v2 (:profile observed)))
        (is (= (vec (sort (map str roots))) (:selected-var-roots observed)))
        (is (= :writer-code-boundary-changed (reason #(code/require-current! legacy))))
        (doseq [v roots]
          (with-redefs-fn {v (fn [& _] (throw (AssertionError. "Observer invoked substituted writer")))}
            #(do (is (= :writer-code-root-replaced (reason code/observe!)) (str v))
                 (is (= :writer-code-root-replaced (reason (fn [] (code/require-current! observed)))) (str v))))
          (is (= observed (code/require-current! observed)) (str v))))
      (finally
        (System/setProperty "java.class.path" original)
        (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))
