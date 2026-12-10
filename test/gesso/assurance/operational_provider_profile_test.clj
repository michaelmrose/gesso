(ns gesso.assurance.operational-provider-profile-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-provider-profile :as providers])
  (:import [java.io File]
           [java.nio.file Files]
           [java.util.concurrent TimeUnit]))

(deftest reviewed-biff-pins-match-local-207-artifacts
  (let [binding {:run-fingerprint "selected-biff-provider-cut"}
        old-digests {:biff-core "bfa22528eb0820943f99fad6510aa79afd613ed3fe8e2378f6fb07d6ab0d178c"
                     :biff-fx "0478c3e077fe1aacb74b550b5671604b114e6f27f8c8a66dac82b19ebc9317d8"
                     :biff-graph "6de3630e2d97adcb8add8374213f29197ead2f87d658952673498524c92c6b3a"}
        host (providers/expected-report binding :host)
        aleph (providers/expected-report binding :aleph)]
    (doseq [[id old-digest] old-digests]
      (is (= "2.0.7" (get-in host [:artifacts id 0])))
      (is (= (get-in host [:artifacts id]) (get-in aleph [:artifacts id])))
      (is (nil? (#'providers/check-artifact! id)))
      (doseq [[index replacement] [[0 "2.0.2"] [2 old-digest]]]
        (is (not (providers/matches? binding :host
                                     (assoc-in host [:artifacts id index] replacement))))
        (is (not (providers/matches? binding :aleph
                                     (assoc-in aleph [:artifacts id index] replacement)))))
      (with-redefs-fn {#'providers/pins (assoc-in @#'providers/pins [id 2] old-digest)}
        #(is (= {:reason :artifact-mismatch :provider id}
                (try
                  (#'providers/check-artifact! id)
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
    (is (providers/matches? binding :host host))
    (is (providers/matches? binding :aleph aleph))
    (is (not (providers/matches? (assoc binding :run-fingerprint "foreign") :host host)))))

(deftest upgraded-host-observes-reviewed-source-adapter
  (let [binding {:run-fingerprint "selected-provider-cut"}
        host (providers/expected-report binding :host)
        aleph (providers/expected-report binding :aleph)
        adapter (:source-adapter host)]
    (doseq [id (keys (:artifacts host))]
      (is (nil? (#'providers/check-artifact! id)) (str id)))
    (is (= :reviewed-local-provider-origins-v2 (:scope host)))
    (is (= :reviewed-biff-xtdb-source-v1 (:profile adapter)))
    (is (= 7 (count (:resources adapter))))
    (is (= adapter (:source-adapter aleph)))
    (is (nil? (get-in host [:artifacts :biff-xtdb])))
    (is (nil? (#'providers/check-adapter!)))
    (is (= host (providers/observe! binding :host)))))

(def ^:private observation-binding {:run-fingerprint "fresh-adapter-origin"})

(defn -main [output]
  ;; Unexpected exceptions must fail the process, not count as refusals.
  (spit output (pr-str (try
                         {:observed (providers/observe! observation-binding :host)}
                         (catch clojure.lang.ExceptionInfo e
                           {:refused (ex-data e)}))))
  (shutdown-agents))

(defn- copy-adapter! [original root]
  (let [src (io/file root "src")]
    (doseq [^File file (file-seq original) :when (.isFile file)]
      (let [relative (.relativize (.toPath original) (.toPath file))
            target (io/file src (str relative))]
        (io/make-parents target)
        (io/copy file target)))
    (io/copy (io/file (.getParentFile original) "deps.edn")
             (io/file root "deps.edn"))
    src))

(defn- observe-child! [root label entries]
  (let [output (io/file root (str label ".edn"))
        log (io/file root (str label ".log"))
        argv [(str (io/file (System/getProperty "java.home") "bin" "java"))
              "-Xmx1024m" "-Xss2m" "--add-opens=java.base/java.nio=ALL-UNNAMED"
              "--enable-native-access=ALL-UNNAMED"
              "-Dio.netty.tryReflectionSetAccessible=true" "-Dio.netty.noUnsafe=false"
              "-cp" (str/join File/pathSeparator (map str entries))
              "clojure.main" "-m" "gesso.assurance.operational-provider-profile-test" (str output)]
        child (.start (doto (ProcessBuilder. ^java.util.List argv)
                        (.redirectErrorStream true) (.redirectOutput log)))]
    (try
      (when-not (and (.waitFor child 90 TimeUnit/SECONDS)
                     (zero? (.exitValue child)) (.isFile output))
        (throw (ex-info "Adapter observer child did not return a result."
                        {:case label :log (slurp log)})))
      (edn/read-string (slurp output))
      (finally
        (when (.isAlive child)
          (.destroyForcibly child)
          (.waitFor child 5 TimeUnit/SECONDS))))))

(deftest changed-and-shadowed-adapter-refused-in-fresh-jvms
  (let [top (io/file (io/resource "com/biffweb/xtdb.clj"))
        original (-> top .getParentFile .getParentFile .getParentFile .getCanonicalFile)
        entries (mapv #(.getCanonicalFile (io/file %))
                      (str/split (System/getProperty "java.class.path")
                                 (re-pattern (java.util.regex.Pattern/quote File/pathSeparator))))
        root (.toFile (Files/createTempDirectory "gesso-adapter-origins-"
                                                 (make-array java.nio.file.attribute.FileAttribute 0)))
        replace-source (fn [replacement]
                         (mapv #(if (= original %) replacement %) entries))
        expected (providers/expected-report observation-binding :host)
        implementation "com/biffweb/xtdb/impl/tx.clj"]
    (try
      (is (= 1 (count (filter #{original} entries))))
      (let [clean (copy-adapter! original (io/file root "clean"))
            changed (copy-adapter! original (io/file root "changed"))
            shadow (copy-adapter! original (io/file root "shadow"))
            target (io/file changed implementation)]
        (is (= {:observed expected}
               (observe-child! root "clean" (replace-source clean))))
        (spit target "\n;; changed implementation source\n" :append true)
        (is (= (slurp top) (slurp (io/file changed "com/biffweb/xtdb.clj"))))
        (is (not= (slurp (io/file original implementation)) (slurp target)))
        (is (= {:refused {:reason :adapter-source-mismatch :resource implementation}}
               (observe-child! root "changed" (replace-source changed))))
        ;; Identical bytes are still two distinct resource origins.
        (is (= (slurp top) (slurp (io/file shadow "com/biffweb/xtdb.clj"))))
        (is (= {:refused {:reason :ambiguous-adapter-resource
                          :resource "com/biffweb/xtdb.clj" :count 2}}
               (observe-child! root "shadow" (into [shadow] (replace-source clean))))))
      (finally
        (doseq [file (reverse (file-seq root))] (io/delete-file file))))))

(deftest historical-jar-observations-cannot-match-source-profile
  (doseq [lane [:host :aleph]]
    (let [current (providers/expected-report observation-binding lane)
          historical (-> current
                         (dissoc :source-adapter)
                         (assoc :scope :reviewed-local-provider-origins-v1)
                         (assoc-in [:artifacts :biff-xtdb]
                                   ["2.0.0" "com/biffweb/xtdb.clj"
                                    "2e494a62b6a32787a07522e72058286cec0960050e6dc545157fa6e8c59b3c53"]))]
      (is (providers/matches? observation-binding lane current))
      (is (not (providers/matches? observation-binding lane historical)))
      (is (not (providers/matches? observation-binding lane
                                   (assoc historical :scope (:scope current)))))
      (is (not (providers/matches? observation-binding lane
                                   (assoc current :source-adapter (:artifacts historical))))))))
