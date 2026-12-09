(ns gesso.compat.nippy-dependency-test
  "Regression for the Biff 2.0.7 migration's Nippy/Encore linkage failure."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]])
  (:import [java.net JarURLConnection]))

(defn- resource-jar-name [url]
  (when (= "jar" (.getProtocol url))
    (let [connection ^JarURLConnection (.openConnection url)]
      (.getName (io/file (.toURI (.getJarFileURL connection)))))))

(deftest serialization-companion-dependencies-load-and-round-trip
  (let [manifest (edn/read-string (slurp "deps.edn"))
        recife-version (get-in manifest [:aliases :formal :extra-deps
                                        'pfeodrippe/recife :mvn/version])
        recife-jar (str "recife-" recife-version ".jar")]
    (testing "the declared companion artifacts precede any bundled Recife copies"
      (doseq [[library resource] [['com.taoensso/nippy "taoensso/nippy.clj"]
                                  ['com.taoensso/encore "taoensso/encore.cljc"]
                                  ['com.taoensso/truss "taoensso/truss.cljc"]]]
        (let [version (get-in manifest [:deps library :mvn/version])
              expected-jar (str (name library) "-" version ".jar")
              origins (vec (enumeration-seq
                            (.getResources (clojure.lang.RT/baseLoader) resource)))
              jar-names (mapv resource-jar-name origins)]
          (is (string? version) (str "Missing direct pin: " library))
          (is (= expected-jar (first jar-names)) (pr-str {:resource resource :origins origins}))
          ;; Recife 0.22.0 is an uberjar containing older unrelocated copies.
          ;; The pinned artifact must win; do not accept arbitrary duplicates.
          (is (or (= [expected-jar] jar-names)
                  (and recife-version (= [expected-jar recife-jar] jar-names)))
              (pr-str {:resource resource :origins origins})))))
    (testing "real Nippy loading and serialization of Biff KV-shaped values"
      ;; Load inside the test: compilation errors must be reported as errors.
      (require 'taoensso.nippy 'taoensso.encore 'taoensso.truss)
      (is (true? (:macro (meta (ns-resolve 'taoensso.encore 'threadlocal)))))
      (let [freeze (requiring-resolve 'taoensso.nippy/freeze)
            thaw (requiring-resolve 'taoensso.nippy/thaw)
            fast-freeze (requiring-resolve 'taoensso.nippy/fast-freeze)
            fast-thaw (requiring-resolve 'taoensso.nippy/fast-thaw)]
        (doseq [value [nil false true 42 "hello" :hello/world
                       {:a [1 nil 3] :b #{:x :y}}
                       (java.util.UUID/fromString "0d7cc3ec-b6d9-40ac-a557-f9a631ac9f32")
                       (java.util.Date. 1234)]]
          (is (= value (thaw (freeze value))))
          ;; The vendored adapter stores headerless fast-freeze payloads,
          ;; not the regular Nippy format tested above.
          (is (= value (fast-thaw (fast-freeze value)))))))))
