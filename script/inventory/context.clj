(ns inventory.context
  "Selects complete tracked sources by topic, namespace, path or writer duty and emits a deterministic context packet."
  (:require [babashka.process :as process]
            [clojure.string :as str]))

(def usage
  "bb codex:inventory --context SELECTOR [--depth N] [--manifest] [--range FIRST-LAST] [--max-bytes N] [--plan-root DIR]")

(defn options [[selector & args]]
  (when (or (str/blank? selector) (str/starts-with? selector "--"))
    (throw (ex-info usage {})))
  (loop [[flag value & more :as remaining] args opts {:selector selector}]
    (if-not (seq remaining)
      (merge {:depth 1} opts)
      (let [k ({"--depth" :depth "--manifest" :manifest "--max-bytes" :max-bytes
                "--plan-root" :plan-root "--range" :range} flag)
            v (case k
                :manifest true
                :range (when-let [[_ a b] (and value (re-matches #"([1-9][0-9]*)-([1-9][0-9]*)" value))]
                         (let [start (parse-long a) end (parse-long b)]
                           (when (and start end (<= start end)) [start end])))
                :plan-root (when-not (or (str/blank? value) (str/starts-with? value "--")) value)
                (:depth :max-bytes) (when (and value (re-matches #"[0-9]+" value)) (parse-long value))
                nil)]
        (when (or (nil? v) (contains? opts k)) (throw (ex-info usage {})))
        (recur (if (= k :manifest) (next remaining) more) (assoc opts k v))))))

(defn- by-reference [catalog selector]
  (filter (fn [{:keys [id sections ledger]}]
            (or (= selector (str id)) (= selector (name id))
                (some #{selector} (concat sections ledger))))
          (:obligations catalog)))

(defn- seeds [files index catalog selector]
  (let [namespace-nodes (for [[path file] files [platform info] (:platforms file)
                              :when (= selector (some-> info :namespace str))]
                          [path platform])
        curated (mapcat :paths (by-reference catalog selector))
        paths (cond
                (contains? files selector) [selector]
                (seq namespace-nodes) nil
                (seq curated) curated
                :else (index (str/replace (str/lower-case selector) #"^[$:]+|[$:]+$" "")))
        nodes (if paths
                (for [path paths p (or (keys (:platforms (files path))) [nil])] [path p])
                namespace-nodes)]
    (when-not (seq nodes)
      (throw (ex-info (str "Unknown context selector: " selector) {})))
    (set nodes)))

(defn select-files [files index catalog {:keys [selector depth]}]
  ;; Visit platform nodes, not just paths. Merge shared files only at emission.
  (loop [front (seeds files index catalog selector) visited #{} distance 0 paths (sorted-map)]
    (let [selected (reduce #(update %1 (first %2) (fnil min distance) distance) paths front)]
      (if (or (= depth distance) (empty? front))
        (sort-by (juxt val key) selected)
        (let [seen (into visited front)
              neighbors (for [[path p] front
                              :let [info (get-in files [path :platforms p])]
                              target (concat (:dependencies info) (:required-by info))
                              :when (not (seen target))]
                          target)]
          (recur (set neighbors) seen (inc distance) selected))))))

(defn- part [info text]
  (when (or (nil? text) (str/includes? text "\u0000"))
    (throw (ex-info (str "Expected text for " (:path info)) {})))
  (let [data (.getBytes text "UTF-8")
        hash (.digest (java.security.MessageDigest/getInstance "SHA-256") data)]
    (assoc info :bytes (alength data) :sha256 (format "%064x" (java.math.BigInteger. 1 hash))
           :text text)))

(defn- plan-part [root sha path]
  (let [text (:out (process/shell {:dir root :out :string}
                                  "git" "cat-file" "blob" (str sha ":" path)))]
    (part {:repository :gessoplan :path path} text)))

(defn packet [files index catalog {:keys [selector depth plan-root max-bytes] :as opts}]
  (let [selection (select-files files index catalog opts)
        roots (set (map first (take-while #(zero? (val %)) selection)))
        links (or (seq (by-reference catalog selector))
                  (filter #(some roots (:paths %)) (:obligations catalog)))
        sections (select-keys (:sections catalog) (sort (distinct (mapcat :sections links))))
        revisions (sort (distinct (mapcat :ledger links)))
        references {:plan-sha (:plan-sha catalog) :sections (into (sorted-map) sections)
                    :ledger-path (:ledger-path catalog) :entries (mapv (:entries catalog) revisions)
                    :obligations (mapv :id links)}
        parts (into (if plan-root
                      (mapv #(plan-part plan-root (:plan-sha catalog) %) (sort (vals sections))) [])
                    (for [[path d] selection]
                      (part {:repository :gesso :path path :distance d}
                            (:contents (files path)))))
        total (count parts)
        [start end] (or (:range opts) [1 total])
        _ (when (> end total)
            (throw (ex-info (str "File range exceeds " total " selected files") {})))
        chosen (subvec parts (dec start) end)
        manifest {:format :gesso/context :version 1 :selector selector :depth depth
                  :references references :total-files total :range [start end]
                  :files (mapv #(dissoc % :text) chosen)}
        header (str (pr-str manifest) "\n")
        blocks (mapv (fn [{:keys [repository path text]}]
                       [(str "--- " (name repository) "/" path " ---\n") text "\n"]) chosen)
        chunks (cons header (mapcat identity blocks))
        size (reduce + (map #(alength (.getBytes % "UTF-8")) chunks))]
    (when (and max-bytes (> size max-bytes))
      (throw (ex-info (str "Context requires " size " bytes, limit " max-bytes
                           ". Reduce depth or select a smaller --range.") {})))
    {:manifest (assoc manifest :packet-bytes size) :chunks chunks}))

(defn emit! [files index catalog opts]
  (let [{:keys [manifest chunks]} (packet files index catalog opts)]
    (if (:manifest opts) (prn manifest) (doseq [chunk chunks] (print chunk)))))
