(ns gesso-inventory
  "Builds the tracked file guide and topic index directly in Babashka."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def guide "doc/gesso-inventory.txt")
(def icons "resources/icons/lucide/")
(def root (-> *file* fs/absolutize fs/parent fs/parent))
(def metadata
  (edn/read-string (slurp (fs/file root "script/inventory.edn") :encoding "UTF-8")))

(defn- summary [text]
  (when text
    (let [sentence (-> text str/trim (str/split #"\n\n" 2) first
                       (str/replace #"(?U)\s+" " ")
                       (str/split #"(?<=\.)\s+(?=[A-Z])" 2) first)]
      (if (> (count sentence) 220)
        (str (str/replace (subs sentence 0 217) #" [^ ]*$" "") "…")
        sentence))))

(defn- component [stem parent]
  (let [component (str/replace (if (= parent "components") stem parent) "_" " ")]
    (case stem
      "attr" (str "Builds HTML attributes and classes for the " component " component.")
      "scripts" (str "Defines client interaction scripts for the " component " component.")
      "patterns" "Defines background image patterns for light and dark themes."
      (str "Renders the " component " component as Hiccup."))))

;; Preserve the original text guide's selection rules. These are navigation
;; hints, not an analysis of the dependency graph. Never evaluate a source.
(def ns-pattern #"(?m)^\(ns\s+(?:\^\{[^}]*\}\s*+)?([^\s()]+)(?:\s+\"((?:[^\"\\]|\\.)*+)\")?")
(def test-pattern #"(?mU)^\s*\((?:[\w.-]+/)?deftest\s+(?:\^\S+\s+)*([\w.!?+*-]+)")
(def def-pattern #"(?mU)^\(def(?:n|macro|protocol|record|multi|once)\s+(?:\^:[\w-]+\s+)*([\w!?+*<>.=/-]+)")

(defn- source-note [path text note stem parent]
  (let [[_ namespace doc] (re-find ns-pattern text)
        tests (->> (re-seq test-pattern text) (take 2) (map #(str/replace (second %) "-" " ")))
        description (or note (when (str/starts-with? path "vendor/") (get-in metadata [:vendor stem]))
                        (summary doc)
                        (when (str/starts-with? path "src/gesso/components/") (component stem parent)))
        defs (when-not (seq tests)
               (->> (re-seq def-pattern text) (map second) distinct (take 4)))]
    (when (or description (seq tests))
      (str description
           (when (seq tests)
             (str (when description " ") "Tests " (str/join " / " tests) "."))
           (when (seq defs) (str " | " (str/join ", " defs)))
           (when namespace (str " | " namespace))))))

(defn- python-doc [text]
  ;; Accept a leading module docstring after comments, a shebang or blanks.
  (some-> (re-find #"(?s)\A(?:\s*#[^\n]*\n)*\s*(?:[rRuU])?(\"\"\"|'''|\"|')(.*?)\1" text)
          (nth 2) summary))

(defn- describe [path file]
  (let [stem (fs/strip-ext (fs/file-name path))
        parent (some-> path fs/parent fs/file-name)
        note (get-in metadata [:notes path])
        text (delay (slurp file :encoding "UTF-8"))]
    (cond
      (str/starts-with? path icons) (str "Lucide " stem " icon for gesso.components.icon.")
      (str/starts-with? path "resources/themes/")
      (str "Defines " stem " variables for the " parent " theme axis.")
      (#{"clj" "cljs" "cljc"} (fs/extension path)) (source-note path @text note stem parent)
      note note
      (str/starts-with? path ".github/workflows/")
      (when-let [[_ title] (re-find #"(?m)^name: (.+)" @text)]
        (str "GitHub Actions workflow for " title "."))
      (str/ends-with? path ".py") (python-doc @text)
      (and (str/ends-with? path ".css") (str/starts-with? path "src/gesso/components/"))
      (str "Styles the " (str/replace parent "_" " ") " component.")
      (#{"md" "org"} (fs/extension path))
      (when-let [[_ title] (re-find #"(?im)^(?:#\+title:|#|\*)\s+(.+)" @text)]
        (str "Documents " (str/trim title) ".")))))

(def routes
  (reduce-kv (fn [by-stem topic stems]
               (reduce #(update %1 %2 (fnil conj #{}) topic)
                       by-stem (str/split stems #"\s+")))
             {} (:routes metadata)))

(def vocabulary
  #{"biff" "ansatz" "recife" "xtdb" "optimistic" "sse" "htmx" "aleph" "outbox" "acquisition"
    "replay" "recovery" "admission" "typed" "authorization" "choreo" "projection" "browser"
    "custody" "induction" "propositional" "validation" "kernel" "transaction" "assumption"
    "correspondence" "claim" "reservation" "invalidation" "writer" "command" "envelope"})

(defn- subject [stem]
  (let [words (re-seq #"[a-z0-9]+" (str/lower-case stem))
        words (if (#{"gesso" "operational" "reference" "claim" "reservation" "xtdb"} (first words))
                (rest words) words)
        words (remove #(or (#{"and" "of" "for" "the" "to"} %) (re-matches #"v[0-9]+" %)) words)]
    (when (seq words)
      (str/join "-" (take 2 (if (re-matches #"[0-9]+" (first words))
                              (cons (if (str/starts-with? stem "xtdb") "xtdb" "version") words)
                              words))))))

(defn- topics [path]
  (let [base (fs/strip-ext (fs/file-name path))
        stem (-> base (str/replace #"_test$" "") (str/replace #"^test_" ""))]
    (if (str/starts-with? path icons)
      #{(str "lucide-" (first base))}
      (let [component (second (re-find #"^(?:src|test)/gesso/components/([^./]+)" path))
            label (subject stem)]
        (cond-> (into (into (get routes base #{}) (get routes stem))
                      (filter vocabulary (str/split (str/lower-case path) #"[^a-z0-9]+")))
          label (conj label)
          (re-find #"^(?:src|test)/gesso/live/[^/]+$" path) (conj "live")
          (str/starts-with? path "vendor/biff-xtdb/") (conj "biff")
          (str/starts-with? path "integration/") (conj "integration")
          component (conj "components" (str "component-" (-> component
                                                            (str/replace #"_test$" "")
                                                            (str/replace "_" "-"))))
          (or (str/starts-with? path "resources/themes/")
              (#{"theme" "themes" "theme-utilities" "gesso-theme"} stem)) (conj "themes")
          (str/starts-with? path ".github/") (conj "ci")
          (str/starts-with? path "doc/") (conj "documentation"))))))

(defn inventory [checkout]
  (let [raw (:out (process/shell {:dir (str checkout) :out :string}
                                 "git" "ls-files" "-z" "--cached"))
        paths (sort (distinct (remove empty? (str/split raw #"\x00"))))
        rows (into (sorted-map)
                   (for [path paths :let [file (fs/file checkout path)]]
                     (do
                       (when-not (and (fs/regular-file? file {:nofollow-links true})
                                      (= (fs/real-path file) (fs/path (fs/real-path checkout) path)))
                         (throw (ex-info (str "Expected a regular tracked file: " path) {})))
                       [path (describe path file)])))
        missing (keep (fn [[path note]] (when (str/blank? note) path)) rows)]
    (when (seq missing)
      (throw (ex-info (str "Supply a purpose in script/inventory.edn for " (str/join ", " missing)) {})))
    {:rows rows
     :index (reduce (fn [idx path]
                      (reduce #(update %1 %2 (fnil conj []) path) idx
                              (or (seq (topics path)) ["other"])))
                    (sorted-map) paths)}))

(defn- entry [rows path] (str path " — " (get rows path)))

(defn render [{:keys [rows index]}]
  (let [directory #(or (some-> % fs/parent str) ".")]
    (str/join "\n"
              (concat
               ["GESSO FILE INVENTORY"
                (str (count rows) " tracked files. Paths are relative to the checkout root.")
                "Search for a path or for $topic: in the final index. Try $database-ownership: or $profile-o:."
                "List topics with bb codex:inventory --topics. Use bb codex:inventory TOPIC for current descriptions. Read the actual files before editing."
                "Descriptions use project notes, namespace documentation, representative tests and document titles."
                "Fields after | show selected definitions or the namespace. Topics are navigation hints."
                "Lucide icons are grouped by first character. Run bb codex:inventory --check to compare with this snapshot."]
               (mapcat (fn [paths] (concat ["" (str "[" (directory (first paths)) "]")]
                                           (map #(entry rows %) paths)))
                       (partition-by directory (keys rows)))
               ["" "TOPIC INDEX"]
               (for [[topic paths] index] (str "$" topic ": " (str/join ", " paths)))
               [""]))))

(defn- kind [path]
  (cond
    (re-find #"^(test/|script/test_)" path) :test
    (str/starts-with? path "integration/") :integration
    (str/starts-with? path "vendor/") :vendor
    (str/starts-with? path "examples/") :example
    (str/starts-with? path "formal/") :formal
    (re-find #"\.(md|org|txt)$" path) :documentation
    (re-find #"\.(edn|json|yml)$" path) :configuration
    (or (str/starts-with? path "resources/") (str/ends-with? path ".css")) :asset
    (or (str/starts-with? path "script/") (= path "build.clj")) :tool
    (str/starts-with? path "src/") :implementation
    :else :repository))

(defn- file-record [checkout path description analyze]
  (let [file (fs/file checkout path)
        raw (fs/read-all-bytes file)
        text (String. raw "UTF-8")
        _ (when-not (java.util.Arrays/equals raw (.getBytes text "UTF-8"))
            (throw (ex-info (str "Invalid UTF-8 in " path) {})))
        extension (fs/extension path)
        area (second (re-find #"^(?:src|test|integration)/gesso/([^/.]+)" path))]
    (cond-> {:path path :kind (kind path) :subsystem area
             :purpose (first (str/split description #" \| " 2))
             :topics (vec (sort (or (seq (topics path)) ["other"])))
             :contents text :bytes (alength raw)
             :lines (if (empty? text) 0 (count (str/split-lines text)))}
      (#{"clj" "cljc" "cljs"} extension)
      (assoc :platforms (analyze path text extension)))))

(defn- topic-paths [index arg]
  (or (index (str/replace (str/lower-case arg) #"^[$:]+|[$:]+$" ""))
      (throw (ex-info (str "Unknown topic. Search the TOPIC INDEX in " guide) {}))))

(defn- linked-files [checkout rows]
  ;; Resolve over the full checkout before narrowing to a topic. A provider
  ;; and its consumers do not necessarily share any topic labels.
  (babashka.classpath/add-classpath (str (fs/path root "script")))
  (let [analyze (requiring-resolve 'inventory.analysis/analyze)
        connect (requiring-resolve 'inventory.graph/connect)]
    (connect (mapv (fn [[path note]] (file-record checkout path note analyze)) rows))))

(defn- architecture [checkout rows]
  (babashka.classpath/add-classpath (str (fs/path root "script")))
  ((requiring-resolve 'inventory.architecture/catalog) checkout rows (:architecture metadata)))

(defn structured [checkout {:keys [rows index]} topic]
  (let [paths (if topic (topic-paths index topic) (keys rows))
        catalog (architecture checkout rows)
        files ((requiring-resolve 'inventory.architecture/annotate)
               catalog (mapv (comp #(dissoc % :contents) (linked-files checkout rows)) paths))]
    {:format :gesso/file-inventory :version 1
     :architecture catalog
     :files files
     :topic-index (reduce (fn [idx {:keys [path topics]}]
                            (reduce #(update %1 %2 (fnil conj []) path) idx topics))
                          (sorted-map) files)}))

(def queries {"--requires" :dependencies "--required-by" :required-by "--tests" :tested-by})

(def usage
  (str "Usage: bb codex:inventory [TOPIC | --edn [TOPIC] | --topics | --check | --write]\n"
       "       bb codex:inventory (--requires | --required-by | --tests) NAMESPACE-OR-PATH-OR-TOPIC\n"
       "       bb codex:inventory --architecture TOPIC-OR-PATH-OR-SECTION-OR-REVISION-OR-DUTY\n"
       "       bb codex:inventory --context SELECTOR [--depth N] [--manifest] [--range FIRST-LAST] [--max-bytes N] [--plan-root DIR]"))

(defn- validate-args! [[arg value & extra]]
  (when (or (seq extra)
            (and value (str/starts-with? value "-"))
            (cond
              (or (queries arg) (= arg "--architecture")) (str/blank? value)
              (= arg "--edn") false
              :else (or value (and arg (str/starts-with? arg "-")
                                   (not (#{"-h" "--help" "--check" "--write" "--topics"} arg))))))
    (throw (ex-info usage {}))))

(defn- query [args]
  (validate-args! args)
  (let [[arg value] args]
    (if (#{"-h" "--help"} arg)
      (println usage)
      (let [{:keys [rows index] :as data} (inventory root)
            file (fs/file root guide)]
        (case arg
          nil (print (render data))
          "--architecture" (let [catalog (architecture root rows)]
                             ((requiring-resolve 'inventory.architecture/lookup) catalog index value))
          "--edn" (prn (structured root data value))
          "--topics" (doseq [[topic paths] index] (println (str topic " (" (count paths) ")")))
          "--check" (when-not (= (slurp file :encoding "UTF-8") (render data))
                      (throw (ex-info "Inventory changed. Review bb codex:inventory and refresh with --write." {})))
          "--write" (spit file (render data) :encoding "UTF-8")
          (let [paths (if-let [relation (queries arg)]
                        (let [files (linked-files root rows)
                              related (requiring-resolve 'inventory.graph/related-paths)]
                          (related files index relation value))
                        (topic-paths index arg))]
            (doseq [path paths] (println (entry rows path)))))))))

(defn -main [& args]
  (if (= "--context" (first args))
    (do
      (babashka.classpath/add-classpath (str (fs/path root "script")))
      (let [opts ((requiring-resolve 'inventory.context/options) (rest args))
            {:keys [rows index]} (inventory root)]
        ((requiring-resolve 'inventory.context/emit!)
         (linked-files root rows) index (architecture root rows) opts)))
    (query args)))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
