(ns gesso.assurance.operational-portable-rule-job
  "Dedicated two-host acceptance job, not part of the ordinary JVM suite."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :as t]
            [gesso.assurance.proof.jvm-cljs-semantics-test :as corpus]
            [gesso.assurance.operational-operation-rules :as operations]
            [gesso.assurance.operational-portable-rules :as contract]
            [gesso.assurance.operational-rule-reader-job :as readers]
            [gesso.assurance.operational-role-execution :as role]
            [gesso.assurance.proof.role-execution-corpus :as role-corpus]
            [gesso.assurance.operational-semantic-inventory :as semantics]
            [gesso.assurance.operational-source-inventory :as source]
            [gesso.assurance.operational-inventory :as inventory]
            [gesso.assurance.operational-build-inputs :as inputs]
            [gesso.assurance.operational-provider-profile :as providers]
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

(defn role-test-inventory []
  (let [inventory (into {} (for [ns-name role/required-namespaces
                                 :let [ns-sym (symbol ns-name) _ (require ns-sym)]]
                             [ns-name (into #{} (keep (fn [[n v]] (when (:test (meta v)) (str n))))
                                            (ns-interns ns-sym))]))
        ids (into #{} (for [[n names] inventory, name names] (str n "/" name)))]
    (when-not (role/original-ids? ids) (throw (ex-info "Original role test inventory changed." {})))
    inventory))

(defn observe-role-tests! []
  (readers/observe-tests! (role-test-inventory)))

(defn execute-corpus! []
  (let [observe-inputs! #(inputs/observe! :node nil)
        before (observe-inputs!)
        reader-report (readers/execute!)
        source-identities #(hash-map :source-fingerprint (:fingerprint (source/describe!))
                                     :inventory-fingerprint (:fingerprint (inventory/describe!)))
        original (source-identities)
        semantic-report (assoc original :scope :reviewed-semantic-inventory-v1
                               :tests (readers/observe-tests! semantics/required-tests))
        _ (when-not (and (= original (source-identities))
                         (semantics/complete-report? semantic-report (:source-fingerprint original)
                                                     (:inventory-fingerprint original)))
            (throw (ex-info "Incomplete or changed original semantic inventory." {})))
        jvm (t/run-tests 'gesso.assurance.proof.jvm-cljs-semantics-test
                         'gesso.assurance.operational-operation-rules)
        role-tests (observe-role-tests!)
        role-observations (role-corpus/observations)
        binding (or (:binding (observation/current-context)) {:run-fingerprint "standalone"})
        compiler-provider (providers/observe! binding :compiler)
        operation-cases (operations/portable-cases)
        serialized (pr-str (into (corpus/shared-corpus-results) (operations/results operation-cases)))
        target (io/file "target")
        _ (.mkdirs target)
        dir (str "target/" (.getName (.toFile (Files/createTempDirectory (.toPath target) "portable-rule-job-" (make-array java.nio.file.attribute.FileAttribute 0)))))
        output (str dir "/runner.js")
        operation-input (str dir "/operation-cases.edn")]
    (try
      (spit operation-input (pr-str operation-cases))
      (let [compiled (execute! (into (java-command)
                                     ["-m" "cljs.main" "-co"
                                      (pr-str {:target :nodejs :optimizations :none
                                               :output-dir (str dir "/out") :output-to output})
                                      "-c" "gesso.assurance.proof.portable-rule-job-runner"])
                               (str dir "/compile.log") 600)]
        (when-not (zero? (:exit compiled))
          (throw (ex-info "Portable rule compilation failed." compiled)))
        (inputs/require-current! before (observe-inputs!))
        (let [output-identities #(hash-map :runner (inputs/file-identity! output)
                                           :compiled-tree (inputs/tree-identity! (str dir "/out")))
              artifacts (output-identities)
              _ (when-not (= operation-cases (edn/read-string (slurp operation-input)))
                  (throw (ex-info "Portable operation input changed." {})))
              operation-identity (inputs/file-identity! operation-input)
              node (execute! [(get-in before [:toolchain :node :path]) output operation-input] (str dir "/node.log") 180)
              _ (inputs/require-current! operation-identity (inputs/file-identity! operation-input))
              report (assoc (contract/compare! serialized jvm compiled node)
                            :reader-regressions reader-report
                            :semantic-inventory semantic-report
                            :role-execution (role/compare! binding role-observations role-tests compiled node))
              input-report (assoc (inputs/report! before (observe-inputs!) artifacts (output-identities))
                             :run-fingerprint (get-in (observation/current-context) [:binding :run-fingerprint]))]
          (println "Portable rule job matched" (:case-count report) "cases;" (:node-summary report))
          (when-not (= compiler-provider (providers/observe! binding :compiler))
            (throw (ex-info "Compiler provider changed." {})))
          (observation/emit! contract/job-id {:portable report :build-inputs input-report
                                             :compiler-provider compiler-provider})
          (assoc report :build-inputs input-report)))
      (finally
        (doseq [file (reverse (file-seq (io/file dir)))] (io/delete-file file true))))))

(defn -main [& args]
  (when (seq args) (throw (ex-info "Portable rule job takes no arguments." {})))
  (execute-corpus!)
  (shutdown-agents))
