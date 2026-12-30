(ns test-gesso-inventory
  "Tests Babashka inventory coverage, topic lookup, working edits and drift detection."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]))

(load-file (str (fs/path (fs/parent *file*) "gesso_inventory.clj")))
(require '[gesso-inventory :as guide])

(deftest complete-coverage
  (let [{:keys [rows index] :as data} (guide/inventory guide/root)
        tracked (str/split (:out (process/shell {:dir (str guide/root) :out :string}
                                               "git" "ls-files" "-z")) #"\x00")
        rendered (guide/render data)
        [entries topics] (str/split rendered #"\nTOPIC INDEX\n" 2)]
    (is (= (sort tracked) (keys rows)))
    (is (= (keys rows) (map second (re-seq #"(?m)^([^ \n].*?) — .+" entries))))
    (is (= (set tracked) (set (mapcat val index))))
    (is (= (str/split-lines topics)
           (for [[k paths] index]
             (str "$" k ": " (str/join ", " (sort (distinct paths)))))))
    (is (every? #(re-matches #"[a-z0-9-]+" %) (keys index)))
    (is (some #{"src/gesso/assurance/operational_database_owner.clj"}
              (index "database-ownership")))
    (is (some #{"test/gesso/assurance/operational_store_custody_test.clj"}
              (index "database-ownership")))))

(deftest local-inventory
  (fs/with-temp-dir [tmp {}]
    (let [git #(apply process/shell {:dir (str tmp)} "git" %&)
          source (fs/file tmp "worker.clj")
          file (fs/file tmp guide/guide)]
      (git "init" "-q")
      (fs/create-dirs (fs/parent file))
      (spit file "")
      (spit source "(ns demo.worker \"Starts the worker.\")")
      (spit (fs/file tmp "untracked.txt") "Ignored")
      (git "add" "worker.clj" guide/guide)
      (with-redefs [guide/root tmp]
        (spit source (str "(ns demo.worker \"Stops the worker. " (apply str (repeat 50000 "X"))
                          "\")\n(defn stop! [] nil)"))
        (is (= "worker.clj — Stops the worker. | stop! | demo.worker\n"
               (with-out-str (guide/-main "$WORKER:"))))
        (is (str/includes? (with-out-str (guide/-main "--topics")) "worker (1)"))
        (is (thrown-with-msg? Exception #"Unknown topic" (guide/-main "absent")))
        (is (thrown-with-msg? Exception #"Usage" (guide/-main "--write" "--check")))
        (is (thrown-with-msg? Exception #"Inventory changed" (guide/-main "--check")))
        (guide/-main "--write")
        (is (= (slurp file) (with-out-str (guide/-main))))
        (is (nil? (guide/-main "--check")))
        (spit source "(ns demo.worker)")
        (is (thrown-with-msg? Exception #"worker.clj" (guide/-main "--write")))
        (fs/delete source)
        (fs/create-sym-link source file)
        (is (thrown-with-msg? Exception #"regular tracked file" (guide/-main "--write")))))))

(let [{:keys [fail error]} (run-tests 'test-gesso-inventory)]
  (when (pos? (+ fail error)) (System/exit 1)))
