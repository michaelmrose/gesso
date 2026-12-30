(ns test-gesso-inventory
  "Tests Babashka inventory coverage, topic lookup, working edits and drift detection."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]))

(load-file (str (fs/path (fs/parent *file*) "gesso_inventory.clj")))
(babashka.classpath/add-classpath (str (fs/parent *file*)))
(require '[gesso-inventory :as guide] '[inventory.analysis :as analysis] '[inventory.graph :as graph]
         '[inventory.architecture :as architecture]
         '[inventory.context :as context]
         '[gesso.assurance.writer-isolation-requirements :as writer])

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

(deftest structural-source-data
  (let [text (str "(ns sample.app (:require [clojure.string :as str] (foo [bar] [baz])\n"
                  "  #?(:clj [db.jvm] :cljs [\"ui\" :as ui])))\n"
                  "(defn- internal [] nil)\n"
                  "(def ^:private key 1)\n"
                  "(defn api [] ::result)\n"
                  "#?(:clj (def jvm 1) :cljs (def browser #js {:x 1}))\n"
                  "(t/deftest check-api (is true))\n"
                  "(comment (def hidden 1))\n'(def quoted 1)\n#_(def gone 1)\n"
                  "\"(def fake 1)\"\n")
        {:keys [clj cljs]} (analysis/analyze "sample.cljc" text "cljc")]
    (is (= 'sample.app (:namespace clj) (:namespace cljs)))
    (is (= '[clojure.string foo.bar foo.baz db.jvm] (:requires clj)))
    (is (= '[clojure.string foo.bar foo.baz "ui"] (:requires cljs)))
    (is (= '[api jvm] (:provides clj)))
    (is (= '[api browser] (:provides cljs)))
    (is (= '[check-api] (:tests clj)))
    (is (= [3 4 5 6 7] (mapv :line (:definitions clj))))
    (is (= [true true false false false] (mapv :private? (:definitions clj))))))

(deftest script-and-reader-safety
  (let [script "(require '[abc :as a])\n(throw (Exception. \"never executed\"))"
        record (:clj (analysis/analyze "script.clj" script "clj"))]
    (is (nil? (:namespace record)))
    (is (= '[abc] (:requires record))))
  (doseq [source ["#=(+ 1 2)" "(ns broken"]]
    (is (thrown-with-msg? Exception #"Cannot analyze broken.clj for :clj"
                          (analysis/analyze "broken.clj" source "clj")))))

(defn- source [path text]
  {:path path :platforms (analysis/analyze path text (fs/extension path))})

(deftest platform-aware-links
  (let [files [(source "api.cljc" "(ns app.api)")
               (source "db.clj" "(ns app.db)")
               (source "view.cljs" "(ns app.view)")
               (source "macros.clj" "(ns app.macros)")
               (source "client.cljc"
                       "(ns app.client (:require [app.api] #?(:clj [app.db] :cljs [app.view])))")
               (source "dual.cljc"
                       "(ns #?(:clj dual.server :cljs dual.browser) (:require #?(:clj [app.db] :cljs [app.view])))")
               (source "ui.cljs"
                       "(ns app.ui (:require [app.db] [\"app.api\"] [app.api :include-macros true])
                           (:require-macros [app.macros]))")
               (source "test/helper.clj" "(ns test.helper (:require [app.api]))")
               (source "test/usage.clj"
                       "(ns test.usage (:require [app.api] [app.api])) (t/deftest example)")
               (source "script.clj" "(require 'app.api)")]
        linked (graph/connect files)
        info (fn [path platform] (get-in linked [path :platforms platform]))
        select #(graph/related-paths linked {"feature" ["api.cljc"]} %1 %2)]
    (is (= [["api.cljc" :clj] ["db.clj" :clj]] (:dependencies (info "client.cljc" :clj))))
    (is (= [["api.cljc" :cljs] ["view.cljs" :cljs]] (:dependencies (info "client.cljc" :cljs))))
    (is (= [["api.cljc" :clj] ["api.cljc" :cljs] ["macros.clj" :clj]]
           (:dependencies (info "ui.cljs" :cljs))))
    (is (= [['app.db :cljs] ["app.api" :cljs]] (:unresolved (info "ui.cljs" :cljs))))
    (is (= [["test/usage.clj" :clj]] (:tested-by (info "api.cljc" :clj))))
    (is (empty? (:tested-by (info "api.cljc" :cljs))))
    (is (= #{"client.cljc" "script.clj" "test/helper.clj" "test/usage.clj" "ui.cljs"}
           (select :required-by "app.api")))
    (is (= #{"db.clj"} (select :dependencies "dual.server")))
    (is (= #{"view.cljs"} (select :dependencies "dual.browser")))
    (is (= #{"api.cljc" "db.clj" "view.cljs"} (select :dependencies "client.cljc")))
    (is (= #{"test/usage.clj"} (select :tested-by "$feature:")))
    (is (= #{"test/usage.clj"} (select :tested-by "test/usage.clj")))
    (is (thrown-with-msg? Exception #"Unknown namespace" (select :tested-by "missing")))
    (is (thrown-with-msg? Exception #"Ambiguous provider"
                          (graph/connect (conj files (source "other.clj" "(ns app.api)")))))
    (is (= linked (graph/connect (reverse files))))))

(deftest writer-architecture-links
  (let [{:keys [rows index]} (guide/inventory guide/root)
        metadata (:architecture guide/metadata)
        validate #(architecture/catalog guide/root rows %)
        catalog (validate metadata)
        lookup #(with-out-str (architecture/lookup catalog index %))
        owner "src/gesso/assurance/operational_database_owner.clj"
        [linked other] (architecture/annotate catalog [{:path owner} {:path "bb.edn"}])]
    (is (= (set (map first (writer/specifications)))
           (set (map :id (:obligations catalog)))))
    (is (= ["10.07" "10.14" "11.13"] (:related-plan-sections linked)))
    (is (= 2 (count (:related-obligations linked))))
    (is (empty? (:related-obligations other)))
    (doseq [query ["database-owner-binding" "database-ownership" "10.07" "v3820" owner]]
      (is (str/includes? (lookup query) owner)))
    (is (not (str/includes? (lookup "v3810") "/external-writer-exclusion")))
    (is (thrown-with-msg? Exception #"No curated" (lookup "no-links")))
    (is (thrown-with-msg? Exception #"Untracked" (validate (assoc-in metadata [:obligations 0 :paths] ["gone"]))))
    (is (thrown-with-msg? Exception #"ledger entry" (validate (assoc-in metadata [:obligations 0 :ledger] ["v999999"]))))
    (is (thrown-with-msg? Exception #"plan section" (validate (update metadata :sections dissoc "10.07"))))
    (is (thrown-with-msg? Exception #"duplicate" (validate (update metadata :obligations conj (first (:obligations metadata))))))))

(deftest context-selection
  (let [files (graph/connect
               [(source "api.cljc" "(ns api)")
                (source "jvm.clj" "(ns jvm (:require api))")
                (source "web.cljs" "(ns web (:require api))")
                (source "suite.clj" "(ns suite (:require jvm)) (deftest t)")])
        catalog {:obligations [{:id :demo/subject :paths ["jvm.clj"] :sections ["01.01"]
                                :ledger ["v1"]}]}
        choose #(mapv vec (context/select-files files {"example" ["jvm.clj"]} catalog
                                                {:selector %1 :depth %2}))]
    (doseq [s ["jvm" "jvm.clj" "$example:" "01.01" "subject" ":demo/subject" "v1"]]
      (is (= [["jvm.clj" 0] ["api.cljc" 1] ["suite.clj" 1]] (choose s 5))))
    (is (= [["suite.clj" 0]] (choose "suite" 0)))
    (is (= [["suite.clj" 0] ["jvm.clj" 1]] (choose "suite" 1)))
    (is (= [["suite.clj" 0] ["jvm.clj" 1] ["api.cljc" 2]] (choose "suite" 2)))
    (is (thrown-with-msg? Exception #"Unknown context" (choose "../private" 1)))))

(deftest whole-file-emission
  (let [files {"b" {:contents "βeta"} "a" {:contents "alpha\r\n"}}
        emit #(context/emit! files {"both" ["b" "a" "b"]} {} (context/options (cons "both" %)))
        full (with-out-str (emit []))
        manifest (edn/read-string (with-out-str (emit ["--manifest"])))
        size (:packet-bytes manifest)
        failure (java.io.StringWriter.)]
    (is (= size (alength (.getBytes full "UTF-8"))))
    (is (= [7 5] (mapv :bytes (:files manifest))))
    (is (= full (with-out-str (emit ["--max-bytes" (str size)]))))
    (is (str/ends-with? full "--- gesso/a ---\nalpha\r\n\n--- gesso/b ---\nβeta\n"))
    (is (not (str/includes? (pr-str manifest) "βeta")))
    (is (str/ends-with? (with-out-str (emit ["--range" "2-2"])) "--- gesso/b ---\nβeta\n"))
    (is (thrown? Exception (binding [*out* failure] (emit ["--max-bytes" (str (dec size))]))))
    (is (empty? (str failure)))
    (doseq [args [["--range" "2-3"] ["--range" "2-1"] ["--range" "0-1"] ["--depth" "-1"]
                  ["--depth"] ["--manifest" "--manifest"] ["--write"]]]
      (is (thrown? Exception (emit args))))))

(deftest pinned-plan-source
  (fs/with-temp-dir [tmp {}]
    (let [git #(str/trim (:out (apply process/shell {:dir (str tmp) :out :string} "git" %&)))
          file (fs/file tmp "plan.org")
          _ (git "init" "-q")
          _ (spit file "Pinned plan\n")
          _ (git "add" "plan.org")
          _ (git "-c" "user.name=Test" "-c" "user.email=test@example.org" "commit" "-qm" "fixture")
          sha (git "rev-parse" "HEAD")
          catalog {:plan-sha sha :sections {"01.01" "plan.org"}
                   :obligations [{:id :example/duty :paths ["a"] :sections ["01.01"]}]}
          opts {:selector "duty" :depth 0 :plan-root (str tmp)}]
      (spit file "Working change")
      (let [out (with-out-str (context/emit! {"a" {:contents "Source"}} {} catalog opts))]
        (is (str/includes? out "--- gessoplan/plan.org ---\nPinned plan\n"))
        (is (not (str/includes? out "Working change")))))))

(deftest edn-export
  (let [data (edn/read-string (with-out-str (guide/-main "--edn" "$DATABASE-OWNERSHIP:")))
        files (:files data)
        owner (some #(when (= "src/gesso/assurance/operational_database_owner.clj" (:path %)) %) files)
        selected (set (map :path files))]
    (is (= [:gesso/file-inventory 1] ((juxt :format :version) data)))
    (is (= (mapv :path files) (get-in data [:topic-index "database-ownership"])))
    (is (= selected (set (mapcat val (:topic-index data)))))
    (is (= [:implementation "assurance"] ((juxt :kind :subsystem) owner)))
    (is (not-any? #(contains? % :contents) files))
    (is (pos? (:lines owner)))
    (is (some #{"v3820"} (:ledger-revisions owner)))
    (is (pos? (get-in data [:architecture :entries "v3820" :line])))
    (is (some #{["test/gesso/assurance/operational_store_custody_test.clj" :clj]}
              (get-in owner [:platforms :clj :tested-by])))
    (is (some #{["src/gesso/assurance/writer_isolation_requirements.clj" :clj]}
              (get-in owner [:platforms :clj :dependencies])))
    (is (thrown-with-msg? Exception #"Usage" (guide/-main "--requires")))
    (is (some #{'require-live!} (get-in owner [:platforms :clj :provides])))
    (is (thrown-with-msg? Exception #"Unknown topic" (guide/-main "--edn" "absent")))
    (is (thrown-with-msg? Exception #"Usage" (guide/-main "--edn" "--write")))))

(let [{:keys [fail error]} (run-tests 'test-gesso-inventory)]
  (when (pos? (+ fail error)) (System/exit 1)))
