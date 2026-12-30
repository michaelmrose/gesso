(ns inventory.graph
  "Links platform-specific literal requirements to tracked providers, reverse dependencies and directly associated tests."
  (:require [clojure.string :as str]))

(defn- providers [nodes]
  (reduce-kv
   (fn [owners [path platform] {:keys [namespace]}]
     (if-not namespace
       owners
       (let [key [namespace platform]]
         (when-let [other (owners key)]
           (throw (ex-info (str "Ambiguous provider for " namespace " on " platform
                                ": " other " and " path) {:paths [other path]})))
         (assoc owners key path))))
   {} nodes))

(defn- resolve-links [owners requirements]
  (reduce (fn [links [lib platform]]
            (if-let [path (owners [lib platform])]
              (update links :dependencies conj [path platform])
              (update links :unresolved conj [lib platform])))
          {:dependencies (sorted-set) :unresolved []} requirements))

(defn- reverse-links [outgoing]
  (reduce-kv (fn [incoming source {:keys [dependencies]}]
               (reduce #(update %1 %2 (fnil conj (sorted-set)) source)
                       incoming dependencies))
             {} outgoing))

(defn connect [files]
  (let [nodes (into (sorted-map)
                    (for [{:keys [path platforms]} files [platform info] platforms]
                      [[path platform] info]))
        owners (providers nodes)
        outgoing (into {} (for [[node info] nodes]
                            [node (resolve-links owners (:targets info))]))
        incoming (reverse-links outgoing)]
    (reduce-kv
     (fn [result [path platform :as node] {:keys [dependencies unresolved]}]
       (let [consumers (vec (incoming node))]
         (update-in result [path :platforms platform]
                    #(-> % (dissoc :targets)
                         (assoc :dependencies (vec dependencies)
                                :unresolved unresolved
                                :required-by consumers
                                :tested-by (filterv (fn [n] (seq (:tests (nodes n)))) consumers))))))
     (into (sorted-map) (map (juxt :path identity) files)) outgoing)))

(defn related-paths
  "Select direct local neighbors. Keep explicitly selected tests in test lookups."
  [files index relation selector]
  (let [paths (cond
                (contains? files selector) [selector]
                (str/starts-with? selector "$") nil
                :else (seq (for [[path file] files
                                 :when (some #(= selector (some-> % :namespace str))
                                             (vals (:platforms file)))]
                             path)))
        by-namespace? (and paths (not (contains? files selector)))
        selected (or paths (index (str/replace (str/lower-case selector) #"^[$:]+|[$:]+$" ""))
                     (throw (ex-info (str "Unknown namespace, path or topic: " selector) {})))]
    (into (sorted-set)
          (for [path selected
                [platform info] (:platforms (files path))
                :when (or (not by-namespace?) (= selector (some-> info :namespace str)))
                [target _] (cond-> (relation info)
                             (and (= relation :tested-by) (seq (:tests info)))
                             (conj [path platform]))]
            target))))
