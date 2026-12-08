(ns gesso.assurance.operational-provider-profile
  "Selected local provider byte origins, not executing-code attestation."
  (:require [gesso.assurance.operational-rule-readers :as readers])
  (:import [java.io File]
           [java.net JarURLConnection URL]
           [java.security MessageDigest]
           [java.util HexFormat]))

;; Reviewed local dependency bundle; XTDB API/core agree with the original
;; provider contract. No claim of complete transitive or upstream attestation.
;; Keep the original Biff XTDB JAR pin: the temporary vendored adapter is
;; a migration aid, not a qualified replacement. Host observation must refuse it.
(def ^:private pins
  {:biff-core ["2.0.2" "com/biffweb/core.clj" "bfa22528eb0820943f99fad6510aa79afd613ed3fe8e2378f6fb07d6ab0d178c"]
   :biff-fx ["2.0.2" "com/biffweb/fx.clj" "0478c3e077fe1aacb74b550b5671604b114e6f27f8c8a66dac82b19ebc9317d8"]
   :biff-graph ["2.0.2" "com/biffweb/graph.clj" "6de3630e2d97adcb8add8374213f29197ead2f87d658952673498524c92c6b3a"]
   :biff-xtdb ["2.0.0" "com/biffweb/xtdb.clj" "2e494a62b6a32787a07522e72058286cec0960050e6dc545157fa6e8c59b3c53"]
   :xtdb-api ["2.2.1" "xtdb/api.clj" "746cd9c9bf1ee3f93e8b4221e736801fa72d65b66272209920662d8183be295a"]
   :xtdb-core ["2.2.1" "xtdb/node.clj" "d6f36e4e3a25e603edbe24807b0824ed42e82248a8fcff97822bb093b9ab19ef"]
   :xtdb-aws ["2.2.1" "xtdb/aws.clj" "b774ab454a83571619695535910e3baa7a4cf53eb55ec73d68decb8df6a51d1f"]
   :ring ["1.15.3" "ring/util/response.clj" "4d8d97098898e33e8bb78d3f0f28b0b1c8cede6d88ba3a4ec35ee58e974007bc"]
   :jetty ["0.39.2" "ring/adapter/jetty9.clj" "84cc5ff376e4b647c5f8861020184a8d44fb247cc176b3bff8ec23c667ca0157"]
   :aleph ["0.9.11" "aleph/http.clj" "9ff0418a85cca741c1f07a4883616427643741b320d478de363734dceca42b67"]
   :cljs ["1.12.145" "cljs/util.cljc" "cc8795a3f7a0238d4a7b69413b969cb12ed8ccb7a9991e9e06d107743f8d55e7"]})

(def ^:private host-ids #{:biff-core :biff-fx :biff-graph :biff-xtdb :xtdb-api :xtdb-core :xtdb-aws :ring :jetty})
(defn- ids [lane]
  (case lane :host host-ids :aleph (conj host-ids :aleph) :compiler #{:cljs}))

(defn expected-report [binding lane]
  {:scope :reviewed-local-provider-origins-v1 :lane lane
   :run-fingerprint (:run-fingerprint binding) :java-feature 25 :clojure "1.12.5"
   :artifacts (select-keys pins (ids lane))})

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

(defn observe! [binding lane]
  (when-not (and (string? (:run-fingerprint binding)) (= 25 (.feature (Runtime/version)))
                 (= "1.12.5" (clojure-version)))
    (reject! :unsupported-host {}))
  (doseq [id (ids lane)] (check-artifact! id))
  (when (contains? #{:host :aleph} lane)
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
