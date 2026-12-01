(ns gesso.assurance.operational-portable-rule-job
  "Dedicated two-host acceptance job, not part of the ordinary JVM suite."
  (:require [clojure.java.io :as io]
            [clojure.test :as t]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]
            [gesso.assurance.operational-portable-rules :as contract]
            [gesso.assurance.operational-job-observation :as observation])
  (:import [java.nio.file Files]
           [java.util.concurrent TimeUnit]))

(defn- execute! [argv log seconds]
  (let [process (.start (doto (ProcessBuilder. ^java.util.List argv)
                          (.redirectErrorStream true) (.redirectOutput (io/file log))))]
    (try
      (when-not (.waitFor process seconds TimeUnit/SECONDS)
        (throw (ex-info "Portable rule subprocess timed out." {:command (first argv)})))
      {:exit (.exitValue process) :out (slurp log)}
      (finally
        (when (.isAlive process)
          (.destroyForcibly process)
          (.waitFor process 5 TimeUnit/SECONDS))))))

(defn- java-command []
  [(str (io/file (System/getProperty "java.home") "bin" "java"))
   "-Xss2m" "-cp" (System/getProperty "java.class.path") "clojure.main"])

(defn execute-corpus! []
  (let [jvm (t/run-tests 'gesso.assurance.proof.jvm-cljs-semantics-test)
        serialized (pr-str (corpus/shared-corpus-results))
        target (io/file "target")
        _ (.mkdirs target)
        dir (str "target/" (.getName (.toFile (Files/createTempDirectory (.toPath target) "portable-rule-job-" (make-array java.nio.file.attribute.FileAttribute 0)))))
        output (str dir "/runner.js")]
    (try
      (let [compiled (execute! (into (java-command)
                                     ["-m" "cljs.main" "-co"
                                      (pr-str {:target :nodejs :optimizations :none
                                               :output-dir (str dir "/out") :output-to output})
                                      "-c" "gesso.assurance.proof.portable-rule-job-runner"])
                               (str dir "/compile.log") 600)]
        (when-not (zero? (:exit compiled))
          (throw (ex-info "Portable rule compilation failed." compiled)))
        (let [node (execute! ["node" output] (str dir "/node.log") 180)
              report (contract/compare! serialized jvm compiled node)]
          (println "Portable rule job matched" (:case-count report) "cases;" (:node-summary report))
          (observation/emit! contract/job-id {:portable report})
          report))
      (finally
        (doseq [file (reverse (file-seq (io/file dir)))] (io/delete-file file true))))))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Portable rule job takes no arguments." {})))
  (execute-corpus!)
  (shutdown-agents))
