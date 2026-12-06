(ns gesso.assurance.operational-envelope-job
  "Measure the original ten reference workloads in a fresh Linux JVM."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [gesso.assurance.operational-envelope :as envelope]
            [gesso.assurance.operational-rule-reader-job :as readers]
            [gesso.assurance.operational-rule-readers :as contract])
  (:import [java.nio.file Files]
           [java.util TimeZone]
           [java.util.concurrent TimeUnit]))

(defn -main [output]
  (try
    (let [tests (readers/observe-selected-tests! envelope/reference-tests)
          rss (with-open [f (java.io.RandomAccessFile. "/proc/self/status" "r")]
                (some #(some-> (re-matches #"VmHWM:\s+(\d+)\s+kB" %) second parse-long)
                      (take-while some? (repeatedly #(.readLine f)))))]
      (when-not (and (pos-int? rss) (contract/complete-tests? envelope/reference-test-ids tests))
        (throw (ex-info "Incomplete operating-envelope observations." {})))
      (spit output (pr-str {:tests tests :peak-rss-kib rss :java-feature (.feature (Runtime/version))
                           :os (System/getProperty "os.name") :timezone (.getID (TimeZone/getDefault))})))
    (finally (shutdown-agents))))

(defn observe! [binding]
  (let [output (Files/createTempFile "gesso-envelope-" ".edn" (make-array java.nio.file.attribute.FileAttribute 0))
        argv [(str (io/file (System/getProperty "java.home") "bin" "java"))
              "-Xmx1800m" "-Xss2m" "-Duser.timezone=America/Los_Angeles"
              "--add-opens=java.base/java.nio=ALL-UNNAMED" "--enable-native-access=ALL-UNNAMED"
              "-Dio.netty.tryReflectionSetAccessible=true" "-Dio.netty.noUnsafe=false"
              "-cp" (System/getProperty "java.class.path") "clojure.main" "-m"
              "gesso.assurance.operational-envelope-job" (str output)]]
    (try
      (let [start (System/nanoTime)
            p (.start (doto (ProcessBuilder. ^java.util.List argv) (.inheritIO)))]
        (try
          (when-not (.waitFor p (:wall-ms envelope/limits) TimeUnit/MILLISECONDS)
            (throw (ex-info "Operating-envelope process timed out." {})))
          (let [elapsed (quot (- (System/nanoTime) start) 1000000)
                report (assoc (edn/read-string (slurp (.toFile output)))
                              :scope :reviewed-reference-envelope-v1 :run-fingerprint (:run-fingerprint binding)
                              :limits envelope/limits :elapsed-ms elapsed :exit-code (.exitValue p))]
            (when-not (envelope/reference-matches? binding report)
              (throw (ex-info "Operating-envelope process did not match the reviewed limits." {:report report})))
            report)
          (finally (when (.isAlive p) (.destroyForcibly p) (.waitFor p 5 TimeUnit/SECONDS)))))
      (finally (Files/deleteIfExists output)))))
