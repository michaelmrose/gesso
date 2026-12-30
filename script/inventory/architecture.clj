(ns inventory.architecture
  "Checks curated Profile O navigation links and finds the plan and ledger entries for each writer duty."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(def ledger "doc/claim-proof-obligation-ledger.org")

(defn- check! [ok message]
  (when-not ok (throw (ex-info message {}))))

(defn- headings [checkout]
  (->> (slurp (fs/file checkout ledger) :encoding "UTF-8")
       str/split-lines
       (keep-indexed (fn [i line]
                       (when-let [[_ rev] (re-matches #"\* (v\d+) .+" line)]
                         {:revision rev :line (inc i) :heading line})))
       (group-by :revision)))

(defn catalog [checkout rows {:keys [plan-sha sections obligations]}]
  (check! (and (seq obligations) (apply distinct? (map :id obligations)))
          "Missing or duplicate architecture obligations")
  (check! (and (contains? rows ledger) (re-matches #"[a-f0-9]{40}" plan-sha))
          "Expected the tracked obligation ledger and pinned plan revision")
  (let [entries (headings checkout)
        anchors (into (sorted-map)
                      (for [rev (distinct (mapcat :ledger obligations))
                            :let [matches (entries rev)]]
                        (do (check! (= 1 (count matches)) (str "Missing or ambiguous ledger entry " rev))
                            [rev (first matches)])))]
    (doseq [{:keys [id paths purpose] refs :sections revs :ledger} obligations]
      (check! (and (qualified-keyword? id) (not (str/blank? purpose))
                   (seq paths) (seq refs) (seq revs))
              (str "Incomplete architecture link " id))
      (doseq [path paths]
        (check! (contains? rows path) (str "Untracked architecture path " path)))
      (doseq [ref refs]
        (check! (and (re-matches #"\d\d\.\d\d" ref)
                     (str/starts-with? (get sections ref "")
                                       (str "r5-source/" (subs ref 0 2) "/" ref "-"))
                     (str/ends-with? (sections ref) ".org"))
                (str "Unknown plan section " ref))))
    {:plan-sha plan-sha :sections sections :ledger-path ledger :entries anchors
     :obligations obligations}))

(defn annotate [catalog files]
  (let [by-path (reduce (fn [out {:keys [paths] :as link}]
                          (reduce #(update %1 %2 (fnil conj []) link) out paths))
                        {} (:obligations catalog))]
    (mapv (fn [file]
            (let [links (by-path (:path file))]
              (assoc file
                     :related-obligations (mapv :id links)
                     :related-plan-sections (vec (sort (distinct (mapcat :sections links))))
                     :ledger-revisions (vec (sort (distinct (mapcat :ledger links)))))))
          files)))

(defn lookup [{:keys [sections entries obligations plan-sha ledger-path]} index selector]
  (let [topic-paths (set (index (str/replace (str/lower-case selector) #"^[$:]+|[$:]+$" "")))
        selected (filter (fn [{:keys [id paths] :as link}]
                           (or (= selector (str id)) (= selector (name id))
                               (some #{selector} (concat paths (:sections link) (:ledger link)))
                               (some topic-paths paths)))
                         obligations)]
    (check! (seq selected) (str "No curated architecture links for " selector))
    (println "Reading references for Gessoplan r5.1" plan-sha)
    (doseq [{:keys [id purpose paths] refs :sections revs :ledger} selected]
      (println id purpose)
      (doseq [ref refs] (println " " (sections ref)))
      (doseq [rev revs :let [{:keys [line heading]} (entries rev)]]
        (println " " (str ledger-path ":" line) heading))
      (doseq [path paths] (println " " path)))))
