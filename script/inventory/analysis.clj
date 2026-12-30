(ns inventory.analysis
  "Reads top-level Clojure declarations and literal requirements for each source platform without evaluating the indexed code."
  (:require [edamame.core :as edamame]))

(def platforms {"clj" [:clj] "cljs" [:cljs] "cljc" [:clj :cljs]})

(defn- forms [text platform]
  (edamame/parse-string-all
   text {:all true :read-eval false
         :read-cond :allow :features #{platform}
         ;; Auto-resolved keywords in bodies are opaque to this analysis.
         :auto-resolve str
         :readers {'js #(tagged-literal 'js %)}}))

(defn- lib-names [spec]
  (cond
    (or (symbol? spec) (string? spec)) [spec]
    (and (sequential? spec) (or (symbol? (first spec)) (string? (first spec))))
    (if (or (nil? (second spec)) (keyword? (second spec)))
      [(first spec)]
      (for [child (rest spec) lib (lib-names child)]
        (symbol (str (first spec) "." lib))))))

(defn- targets [platform clause spec]
  (let [macro? (= clause :require-macros)
        options (when (sequential? spec) (rest spec))
        include? (and (= platform :cljs)
                      (some (fn [[k v]] (or (and (= k :include-macros) v)
                                             (= k :refer-macros)))
                            (partition 2 options)))]
    (for [lib (lib-names spec)
          target (cond macro? [:clj] include? [:cljs :clj] :else [platform])]
      [lib target])))

(defn- required [platform form]
  (case (first form)
    ns (for [clause (drop 2 form)
             :when (and (seq? clause) (#{:require :require-macros} (first clause)))
             spec (rest clause)
             target (targets platform (first clause) spec)] target)
    require (for [arg (rest form)
                  :when (and (seq? arg) (= 'quote (first arg)))
                  target (targets platform :require (second arg))] target)
    nil))

(defn- declaration [form]
  (let [[op id & tail] form]
    (when (and (symbol? op) (symbol? id))
      (let [test? (#{"deftest" "deftest-with-signing"} (name op))
            attrs (first (if (string? (first tail)) (rest tail) tail))]
        (when (or test? (#{'def 'defn 'defn- 'defonce 'defmacro 'defprotocol 'defrecord
                           'deftype 'defmulti} op))
          {:name id :form op :line (:row (meta form))
           :private? (boolean (or (= 'defn- op) (:private (meta id))
                                  (and (#{'defn 'defmacro} op) (map? attrs) (:private attrs))))
           :test? (boolean test?)})))))

(defn- platform-data [path text platform]
  (try
    (let [top (filter seq? (forms text platform))
          header (some #(when (= 'ns (first %)) %) top)
          declarations (vec (keep declaration top))
          links (vec (distinct (mapcat #(required platform %) top)))]
      {:namespace (second header)
       :requires (vec (distinct (map first links)))
       :targets links
       :provides (->> declarations (remove #(or (:private? %) (:test? %))) (map :name) distinct vec)
       :tests (mapv :name (filter :test? declarations))
       :definitions declarations})
    (catch Exception e
      (throw (ex-info (str "Cannot analyze " path " for " platform ": " (ex-message e))
                      {:path path :platform platform} e)))))

(defn analyze [path text extension]
  (into (sorted-map)
        (for [platform (platforms extension)]
          [platform (platform-data path text platform)])))
