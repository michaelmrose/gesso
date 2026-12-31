(ns test-gesso-help
  "Check project help, task discovery and safe dispatch in a disposable checkout."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]))

(defn invoke [dir & args]
  (apply process/shell {:dir (str dir) :out :string :err :string :continue true} "bb" args))

(deftest project-help
  (fs/with-temp-dir [dir {}]
    (let [config (edn/read-string (slurp "bb.edn"))
          tasks (:tasks config)
          guarded (reduce (fn [c k]
                            (assoc-in c [:tasks k :task] '(throw (ex-info "body ran" {}))))
                          config (remove #{'help} (filter symbol? (keys tasks))))
          run (partial invoke dir)]
      (fs/create-dirs (fs/path dir "script"))
      (fs/copy "script/gesso_help.clj" (fs/path dir "script/gesso_help.clj"))
      (spit (str (fs/path dir "bb.edn")) (pr-str guarded))
      (is (str/includes? (:out (run "help")) "bb help codex"))
      (is (str/includes? (:out (run "help" "codex")) "bb codex:next --resume"))
      (is (str/includes? (:out (run "help" "assurance:collect")) "RUN.edn STOPPED-RUN-DIR"))
      (doseq [args [["help" "unknown"] ["help" "test" "unexpected"] ["help" "assurance-webjars"]]]
        (is (= 2 (:exit (apply run args)))))
      (doseq [[k spec] tasks :when (and (symbol? k) (not (:private spec)))
              :let [task (str k)]]
        (testing task
          (is (zero? (:exit (run "help" task))))
          (doseq [flag ["--help" "-h"]]
            ;; Existing detailed help paths run only for a single flag.
            (if (#{"repl" "codex:inventory" "codex:next"} task)
              (is (zero? (:exit (invoke "." task flag))))
              (let [{:keys [exit out]} (run task flag)]
                (is (zero? exit))
                (is (str/includes? out (str "bb " task))))))))
      (is (zero? (:exit (run "clean" "extra" "--help"))))
      (is (str/includes? (:err (run "clean")) "body ran")))))

(let [{:keys [fail error]} (run-tests 'test-gesso-help)]
  (when (pos? (+ fail error)) (System/exit 1)))
