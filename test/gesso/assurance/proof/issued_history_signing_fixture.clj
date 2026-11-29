(ns gesso.assurance.proof.issued-history-signing-fixture
  "Test-only isolated process configuration for the environment-pinned
   issued-history verifiers. Never install fixture keys in the parent JVM."
  (:require [clojure.test :as t])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security KeyPairGenerator]
           [java.util Base64]
           [java.util.concurrent TimeUnit]))

(def ^:private mode-property "gesso.test.issued-history-signing-mode")
(def ^:private roles
  [["GESSO_TEST_OPERATOR_PRIVATE_KEY_B64"
    "GESSO_XTDB_HISTORY_OPERATOR_ED25519_PUBLIC_KEY_B64"]
   ["GESSO_TEST_AUDITOR_PRIVATE_KEY_B64"
    "GESSO_XTDB_HISTORY_AUDITOR_ED25519_PUBLIC_KEY_B64"]])

(defn child? []
  (contains? #{"configured" "absent"} (System/getProperty mode-property)))

(defn- encode [^java.security.Key key]
  (.encodeToString (Base64/getEncoder) (.getEncoded key)))

(defn- configure! [^ProcessBuilder builder mode]
  (let [^java.util.Map env (.environment builder)]
    (doseq [[private-name public-name] roles]
      ;; Never use an externally configured parent's signing identities.
      (.remove env private-name)
      (.remove env public-name)
      (when (= mode :configured)
        (let [pair (.generateKeyPair (KeyPairGenerator/getInstance "Ed25519"))]
          (.put env private-name (encode (.getPrivate pair)))
          (.put env public-name (encode (.getPublic pair))))))))

(defn run-isolated-test! [test-name mode]
  (let [log (Files/createTempFile "gesso-issued-history-" ".log"
                                  (make-array FileAttribute 0))
        cmd [(str (System/getProperty "java.home") "/bin/java")
             "-Xmx1024m" "-Xss2m" "-Duser.timezone=UTC"
             "--add-opens=java.base/java.nio=ALL-UNNAMED"
             "--enable-native-access=ALL-UNNAMED"
             "-Dio.netty.tryReflectionSetAccessible=true" "-Dio.netty.noUnsafe=false"
             (str "-D" mode-property "=" (name mode))
             "-cp" (System/getProperty "java.class.path")
             "clojure.main" "-m" "gesso.assurance.proof.issued-history-signing-fixture"
             (str test-name)]
        builder (ProcessBuilder. (into-array String cmd))]
    (try
      (configure! builder mode)
      (.redirectErrorStream builder true)
      (.redirectOutput builder (.toFile log))
      (let [process (.start builder)]
        (try
          (let [finished? (.waitFor process 240 TimeUnit/SECONDS)]
            (when-not finished?
              (.destroyForcibly process)
              (.waitFor process 5 TimeUnit/SECONDS))
            (let [exit (if finished? (.exitValue process) :timed-out)
                  output (slurp (.toFile log))]
              (println "Issued history signing child:" test-name mode)
              (print output)
              (t/is (= 0 exit) (str "Isolated signing test " test-name " " mode))))
          (finally
            (when (.isAlive process)
              (.destroyForcibly process)
              (.waitFor process 5 TimeUnit/SECONDS)))))
      (finally (Files/deleteIfExists log)))))

(defmacro deftest-with-signing [test-name modes & body]
  `(t/deftest ~test-name
     (if (child?)
       (do ~@body)
       (doseq [mode# ~modes]
         (run-isolated-test! '~(symbol (str (ns-name *ns*)) (name test-name)) mode#)))))

(defn -main [test-name]
  (try
    (let [configured? (= "configured" (System/getProperty mode-property))]
      (when-not (and (child?)
                     (every? #(= configured? (some? (System/getenv %)))
                             (mapcat identity roles)))
        (throw (ex-info "Incorrect isolated signing environment" {})))
      (let [sym (symbol test-name)
            _ (require (symbol (namespace sym)))
            v (resolve sym)]
        (when-not (:test (meta v))
          (throw (ex-info "Missing isolated test var" {:test test-name})))
        (let [result (binding [t/*report-counters* (ref t/*initial-report-counters*)]
                       (t/test-vars [v])
                       @t/*report-counters*)]
          (t/do-report (assoc result :type :summary))
          (System/exit (if (and (= 1 (:test result))
                                (pos? (:pass result))
                                (zero? (+ (:fail result) (:error result)))) 0 1)))))
    (catch Throwable ex
      (.printStackTrace ex)
      (System/exit 1))))
