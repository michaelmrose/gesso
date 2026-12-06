(ns gesso.assurance.operational-generation
  "Bounded two-direction same-source client recovery and incompatible request refusal (38)."
  (:require [gesso.live.browser.build :as build]
            [gesso.live.optimistic.protocol :as protocol]))

(def incompatible-version "unsupported-predecessor")

(defn- counts? [counts]
  (and (= #{:test :pass :fail :error} (set (keys counts)))
       (= 1 (:test counts)) (pos-int? (:pass counts))
       (= 0 (:fail counts) (:error counts))))

(defn- build-id? [row]
  (and (= #{:build-id :pid :receipt} (set (keys row)))
       (uuid? (:build-id row)) (pos-int? (:pid row)) (build/receipt? (:receipt row))))

(defn- direction? [from to report]
  (and (= #{:from :to :counts :resolution :retained-cut} (set (keys report)))
       (= (:artifact from) (:from report)) (= (:artifact to) (:to report))
       (counts? (:counts report)) (= :already-incorporated (:resolution report))
       (= :matched (:retained-cut report))))

(defn- file-id? [x]
  (and (= #{:size :sha256} (set (keys x))) (pos-int? (:size x))
       (string? (:sha256 x)) (boolean (re-matches #"[0-9a-f]{64}" (:sha256 x)))))

(defn- incompatible-build? [snapshot a b row]
  (let [receipt (:receipt row) cut (:snapshot row)
        source (:inputs cut) original (:inputs snapshot)
        [[location path] [kind tree]] (first (:classpath source))]
    (and (= #{:build-id :pid :receipt :snapshot} (set (keys row)))
         (build-id? (dissoc row :snapshot))
         (= incompatible-version (get-in receipt [:stamp :optimistic-wire-version]) (get-in cut [:decoder :version]))
         (= (dissoc (:stamp a) :optimistic-wire-version) (dissoc (:stamp receipt) :optimistic-wire-version))
         (not (contains? #{(:artifact a) (:artifact b)} (:artifact receipt)))
         (= #{:inputs :java :clojure :decoder} (set (keys cut)))
         (= (select-keys snapshot [:java :clojure]) (select-keys cut [:java :clojure]))
         (= #{:version :protocol :transport} (set (keys (:decoder cut))))
         (= (get-in snapshot [:decoder :transport]) (get-in cut [:decoder :transport]))
         (file-id? (get-in cut [:decoder :protocol]))
         (not= (get-in snapshot [:decoder :protocol]) (get-in cut [:decoder :protocol]))
         (= original (update source :classpath #(vec (rest %))))
         (= :external location) (string? path) (= :directory kind)
         (= #{:files :sha256} (set (keys tree))) (= 1 (:files tree))
         (string? (:sha256 tree)) (boolean (re-matches #"[0-9a-f]{64}" (:sha256 tree))))))

(defn matches? [binding browser-report report]
  (let [{:keys [old new forward reverse incompatible snapshot incompatible-build]} report
        a (:receipt old) b (:receipt new)]
    (and (= #{:scope :run-fingerprint :old :new :snapshot :forward :reverse :incompatible :incompatible-build} (set (keys report)))
         (= :reviewed-same-source-generations-v1 (:scope report))
         (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
         (build-id? old) (build-id? new)
         (not= (:pid old) (:pid new)) (not= (:build-id old) (:build-id new))
         (= a (get-in browser-report [:assembly-receipts :claim]))
         (= (:stamp a) (:stamp b)) (not= (:artifact a) (:artifact b))
         (= #{:inputs :java :clojure :decoder} (set (keys snapshot)))
         (= #{:version :protocol :transport} (set (keys (:decoder snapshot))))
         (every? file-id? ((juxt :protocol :transport) (:decoder snapshot)))
         (= protocol/version (get-in a [:stamp :optimistic-wire-version]) (get-in snapshot [:decoder :version]))
         (= (:inputs snapshot) (get-in browser-report [:build-inputs :snapshot :source]))
         (= (:java snapshot) (get-in browser-report [:build-inputs :snapshot :toolchain :java-version]))
         (= (:clojure snapshot) (get-in browser-report [:build-inputs :snapshot :toolchain :clojure]))
         (direction? a b forward) (direction? b a reverse)
         (incompatible-build? snapshot a b incompatible-build)
         (= 3 (count (set (map :pid [old new incompatible-build])))
              (count (set (map :build-id [old new incompatible-build]))))
         (= #{:from :to :counts :scope :rejected-artifact} (set (keys incompatible)))
         (= :controlled-incompatible-wire-and-request-gate (:scope incompatible))
         (= (get-in incompatible-build [:receipt :artifact]) (:rejected-artifact incompatible))
         (= (:artifact a) (:from incompatible)) (= (:artifact b) (:to incompatible))
         (counts? (:counts incompatible)))))
