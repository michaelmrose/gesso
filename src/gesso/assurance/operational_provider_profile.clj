(ns gesso.assurance.operational-provider-profile
  "Selected local provider byte origins, not executing-code attestation."
  (:require [clojure.string :as str]
            [gesso.assurance.operational-rule-readers :as readers])
  (:import [java.io File]
           [java.net JarURLConnection URL URLClassLoader]
           [java.nio.file Files LinkOption]
           [java.util.jar JarFile]
           [java.security MessageDigest]
           [java.util HexFormat]))

;; Reviewed local dependency bundle; XTDB API/core agree with the original
;; provider contract. No claim of complete transitive or upstream attestation.
;; The source adapter has a separate reviewed identity, not the old JAR.
(def ^:private pins
  {:biff-core ["2.0.7" "com/biffweb/core.clj" "7afbe5589fd701dfdab488fcbb000df74689a74fae4b1964d68a645cace5a98c"]
   :biff-fx ["2.0.7" "com/biffweb/fx.clj" "47f51fc6a49c439cce84d575c32aa7f46217e48977383762dc28c1b9e2f2cd14"]
   :biff-graph ["2.0.7" "com/biffweb/graph.clj" "298533e0535ffb222222e1fb609aa958507292eb345fc3507436dd410dd36067"]
   :xtdb-api ["2.2.1" "xtdb/api.clj" "746cd9c9bf1ee3f93e8b4221e736801fa72d65b66272209920662d8183be295a"]
   :xtdb-core ["2.2.1" "xtdb/node.clj" "d6f36e4e3a25e603edbe24807b0824ed42e82248a8fcff97822bb093b9ab19ef"]
   :xtdb-aws ["2.2.1" "xtdb/aws.clj" "b774ab454a83571619695535910e3baa7a4cf53eb55ec73d68decb8df6a51d1f"]
   :ring ["1.15.3" "ring/util/response.clj" "4d8d97098898e33e8bb78d3f0f28b0b1c8cede6d88ba3a4ec35ee58e974007bc"]
   :jetty ["0.39.2" "ring/adapter/jetty9.clj" "84cc5ff376e4b647c5f8861020184a8d44fb247cc176b3bff8ec23c667ca0157"]
   :aleph ["0.9.11" "aleph/http.clj" "9ff0418a85cca741c1f07a4883616427643741b320d478de363734dceca42b67"]
   :cljs ["1.12.145" "cljs/util.cljc" "cc8795a3f7a0238d4a7b69413b969cb12ed8ccb7a9991e9e06d107743f8d55e7"]})

(def ^:private host-ids #{:biff-core :biff-fx :biff-graph :xtdb-api :xtdb-core :xtdb-aws :ring :jetty})
(defn- ids [lane]
  (case lane :host host-ids :aleph (conj host-ids :aleph) :compiler #{:cljs}))

;; Derived from reviewed Git objects, independently of the installed files.
(def ^:private adapter-pin
  {:profile :reviewed-biff-xtdb-source-v1
   :reviewed-revision "5021de09b2ecca55d4d7d29f2fcd6ce3d7572efc"
   :deps-sha256 "abc871a7a290906a4d2313e2f96637fb2f408aa1433f72a1b2173028038c5386"
   :resources
   {"com/biffweb/xtdb.clj" "00c745503bcd999e702036887a8cb78d73f30d74281b2414a20da16dfa85153d"
    "com/biffweb/xtdb/impl/authorize.clj" "05e91d23b073c18a822a58b032b1b1d002d33b57450c5e53d5a1db92b7f2f591"
    "com/biffweb/xtdb/impl/kv.clj" "499bcfe85e5f328d976c5788a3e1fa84c36bfd3d15830aed99c8384b32a960f4"
    "com/biffweb/xtdb/impl/resolver.clj" "589ad550191c29062ca5d083907475c11a2485f7fbb3a4f1c6942fca1cc6b723"
    "com/biffweb/xtdb/impl/system.clj" "1f4a6dd97b11cb65ff5bd58499d231dfbabb277cd1403cb558dc158f0c800814"
    "com/biffweb/xtdb/impl/tx.clj" "c07f7155ba4aebfc9a0f1c0040d82d65a8309f9013d9238eec11cfe2e8259c74"
    "com/biffweb/xtdb/impl/util.clj" "ea2448d9778a4255b0665de0e7a043351a057515fc232bd7ab63b7a178f3ab78"}})

(defn expected-report [binding lane]
  (cond-> {:scope (if (= :compiler lane) :reviewed-local-provider-origins-v1
                   :reviewed-local-provider-origins-v2)
           :lane lane :run-fingerprint (:run-fingerprint binding)
           :java-feature 25 :clojure "1.12.5"
           :artifacts (select-keys pins (ids lane))}
    (contains? #{:host :aleph} lane) (assoc :source-adapter adapter-pin)))

(defn matches? [binding lane report]
  (and (string? (:run-fingerprint binding)) (= (expected-report binding lane) report)))

(defn- reject! [reason data]
  (throw (ex-info "Selected provider profile mismatch." (assoc data :reason reason))))

(defn- jar-origin! [path]
  (let [urls (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) path)))]
    (when-not (= 1 (count urls)) (reject! :ambiguous-resource {:resource path :count (count urls)}))
    (let [^URL url (first urls)]
      (when-not (= "jar" (.getProtocol url)) (reject! :nonjar-resource {:resource path}))
      (let [^JarURLConnection conn (.openConnection url)
            _ (.setUseCaches conn false)
            origin (.getJarFileURL conn)]
        (when-not (= "file" (.getProtocol origin)) (reject! :nonlocal-jar {:resource path}))
        (let [file (.getCanonicalFile (File. (.toURI origin)))]
          (when-not (.isFile file) (reject! :missing-jar {:resource path}))
          file)))))

(defn- digest [^File file]
  (with-open [in (java.io.FileInputStream. file)]
    (let [md (MessageDigest/getInstance "SHA-256") buf (byte-array 65536)]
      (loop []
        (let [n (.read in buf)]
          (when (pos? n) (.update md buf 0 n) (recur))))
      (.formatHex (HexFormat/of) (.digest md)))))

(defn- check-artifact! [id]
  (let [[_ path expected] (get pins id)]
    (when-not (= expected (digest (jar-origin! path)))
      (reject! :artifact-mismatch {:provider id}))))

(defn- adapter-resource? [path]
  (boolean (re-matches #"com/biffweb/xtdb(?:[./_$].*)?" path)))

(defn- local-url! [^URL url]
  (when-not (= "file" (.getProtocol url))
    (reject! :nonlocal-adapter-resource {:url (str url)}))
  (.getCanonicalFile (File. (.toURI url))))

(defn- adapter-origin! [path]
  (let [urls (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) path)))]
    (when-not (= 1 (count urls))
      (reject! :ambiguous-adapter-resource {:resource path :count (count urls)}))
    (local-url! (first urls))))

(defn- classpath-roots []
  (let [loaders (take-while some? (iterate #(.getParent ^ClassLoader %) (clojure.lang.RT/baseLoader)))
        urls (mapcat #(when (instance? URLClassLoader %) (.getURLs ^URLClassLoader %)) loaders)]
    (set (concat (map #(.getCanonicalFile (File. ^String %))
                      (str/split (System/getProperty "java.class.path")
                                 (re-pattern (java.util.regex.Pattern/quote File/pathSeparator))))
                 (map local-url! urls)))))

(defn- directory-resources [^File root]
  (let [parent (File. root "com/biffweb")]
    (when (and (.exists parent)
               (or (Files/isSymbolicLink (.toPath (File. root "com")))
                   (Files/isSymbolicLink (.toPath parent))))
      (reject! :unreviewed-adapter-classpath {:directory (str parent)}))
    (if-not (.isDirectory parent) []
      (with-open [paths (Files/walk (.toPath parent) (make-array java.nio.file.FileVisitOption 0))]
        (->> (iterator-seq (.iterator paths))
             (remove #(Files/isDirectory % (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
             (map #(str/replace (str (.relativize (.toPath root) %)) File/separator "/"))
             (filter adapter-resource?) vec)))))

(defn- archive-resources [^File root]
  (with-open [jar (JarFile. root)]
    ;; Refuse manifest-added roots rather than silently miss resources.
    (when-not (str/blank? (some-> (.getManifest jar) .getMainAttributes (.getValue "Class-Path")))
      (reject! :unreviewed-adapter-classpath {:archive (.getName root)}))
    (->> (enumeration-seq (.entries jar))
         (remove #(.isDirectory ^java.util.jar.JarEntry %))
         (map #(str/replace-first (.getName ^java.util.jar.JarEntry %) #"^META-INF/versions/[0-9]+/" ""))
         (filter adapter-resource?) vec)))

(defn- check-adapter! []
  (let [resources (:resources adapter-pin)
        top (adapter-origin! "com/biffweb/xtdb.clj")
        root (-> top .getParentFile .getParentFile .getParentFile)
        deps (File. (.getParentFile root) "deps.edn")
        expected (set (map #(vector root %) (keys resources)))
        observed (set (mapcat (fn [^File entry]
                                (map #(vector entry %)
                                     (cond (.isDirectory entry) (directory-resources entry)
                                           (.isFile entry) (archive-resources entry)
                                           :else [])))
                              (classpath-roots)))]
    (when-not (= expected observed)
      (reject! :adapter-resource-inventory-mismatch
               {:missing (set (remove observed expected)) :extra (set (remove expected observed))}))
    (when-not (and (.isFile deps) (= (.getCanonicalFile deps) deps)
                   (= (:deps-sha256 adapter-pin) (digest deps)))
      (reject! :adapter-manifest-mismatch {}))
    (doseq [[path expected-sha] resources]
      (let [file (adapter-origin! path)]
        (when-not (and (= (File. root path) file) (.isFile file)
                       (= expected-sha (digest file)))
          (reject! :adapter-source-mismatch {:resource path}))))))

(defn observe! [binding lane]
  (when-not (and (string? (:run-fingerprint binding)) (= 25 (.feature (Runtime/version)))
                 (= "1.12.5" (clojure-version)))
    (reject! :unsupported-host {}))
  (doseq [id (ids lane)] (check-artifact! id))
  (when (contains? #{:host :aleph} lane)
    (check-adapter!)
    (when-not (= :matched-selected-local-artifact-origins
                 (:status ((requiring-resolve 'gesso.assurance.reference-xtdb-artifact-origin/observe!))))
      (reject! :xtdb-class-origin {})))
  (expected-report binding lane))

(def required-tests
  {"gesso.assurance.operational-installation-inventory-test"
   #{"selected-claim-refuses-substituted-provider-config-before-acquisition"
     "selected-provider-config-comparison-requires-matching-maps"
     "selected-claim-refuses-remaining-startup-config-substitutions"
     "selected-deployment-config-compares-whole-map"}
   "gesso.live.outbox.host-test"
   #{"concrete-host-fails-closed-before-starting-invalid-config-test"
     "concrete-host-starts-actual-providers-and-canonical-handler-test"}
   "gesso.live.outbox.http-aleph-optin-test"
   #{"aleph-qualifier-does-not-change-default-dependency-graph-test"}})

(def required-test-ids (readers/test-ids required-tests))

(defn complete-host-report? [binding report]
  (and (= #{:origins :tests} (set (keys report)))
       (matches? binding :host (:origins report))
       (readers/complete-tests? required-test-ids (:tests report))))

(defn compiler-matches? [binding reports]
  (let [report (:compiler-provider reports)
        snapshot (get-in reports [:build-inputs :snapshot])
        [_ _ sha] (:cljs pins)]
    (and (matches? binding :compiler report)
         (= "1.12.145" (get-in snapshot [:toolchain :clojurescript]))
         (= "1.12.5" (get-in snapshot [:toolchain :clojure]))
         (= 1 (count (filter (fn [[_ [kind descriptor]]]
                              (and (= :file kind) (= sha (:sha256 descriptor))))
                            (get-in snapshot [:source :classpath])))))))
