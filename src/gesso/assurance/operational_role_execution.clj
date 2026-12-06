(ns gesso.assurance.operational-role-execution
  "Bounded original two-host role-local execution floor (packet 21)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [gesso.assurance.operational-rule-readers :as readers])
  (:import [java.security MessageDigest]
           [java.util HexFormat]))

(def required-namespaces
  ["gesso.choreo.machine-test" "gesso.choreo.realization-test"
   "gesso.choreo.reference-approval-test" "gesso.choreo.reference-chat-test"
   "gesso.choreo.reference-checkout-test" "gesso.choreo.typed-nominal-transition-boundary-test"
   "gesso.choreo.typed-nominal-machine-boundary-test"])

;; Independently frozen v3540 inventory: SHA-256 of sorted full var IDs,
;; joined by LF without trailing LF. Same-size substitutions cannot pass.
(def ^:private required-count 166)
(def ^:private required-digest "97fed533b46e9d5185b13b4b9d92e010b94b81fccc44815ca37bcbc320e7da9e")

(defn- digest [s]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256")
                                      (.getBytes ^String s "UTF-8"))))

(defn original-ids? [ids]
  (and (set? ids) (= required-count (count ids)) (every? string? ids)
       (= required-digest (digest (str/join "\n" (sort ids))))))

(defn- successful-tests? [rows]
  (and (map? rows) (original-ids? (set (keys rows)))
       (readers/complete-tests? (set (keys rows)) rows)))

(def corpus-counts {:identity 128 :admission 56 :suspension 256 :action 256
                    :wire 75 :binding-roundtrips 128 :binding-categories 36})

(def ^:private slots [:principal :actor :authority :host :command-id :execution-id])
(def ^:private wire-kinds [:principal :actor :authority :host :command :execution])
(def ^:private admission-ids
  (vec (concat (for [slot slots category slots] [:binding slot category])
               (for [slot [:command-id :execution-id] category slots] [:explicit slot category])
               (for [slot [:command-id :execution-id]] [:agreement slot])
               (for [slot [:command-id :execution-id]] [:conflict slot])
               [[:role-mismatch] [:unknown-option]]
               (for [slot [:command-id :execution-id]] [:raw-option slot]))))
(def ^:private wire-ids
  (vec (concat (for [kind wire-kinds raw [:keyword :string :record :vector]] [:roundtrip kind raw])
               (for [kind wire-kinds mutation [:missing-value :extra-field :wrong-type :future-version
                                                :unknown-kind :nil-value :nested-raw :missing-version]]
                 [:decode kind mutation])
               (for [k [:raw-keyword :nil :incomplete-tag]] [:encode k]))))

(defn- corpus-shape? [c]
  (and (= #{:identity :admission :suspension :action :wire :binding-wire} (set (keys c)))
       (= #{:roundtrips :categories} (set (keys (:binding-wire c))))
       (= corpus-counts (into {} (for [[k rows] (assoc (dissoc c :binding-wire)
                                                       :binding-roundtrips (get-in c [:binding-wire :roundtrips])
                                                       :binding-categories (get-in c [:binding-wire :categories]))]
                                  [k (when (vector? rows) (count rows))])))
       (= (vec (range 128)) (mapv :mask (:identity c)) (mapv :mask (get-in c [:binding-wire :roundtrips])))
       (every? (fn [[k kinds]]
                 (= (vec (for [kind kinds mask (range 128)] [kind mask]))
                    (mapv (juxt :kind :mask) (get c k))))
               [[:suspension [:receive :environment]] [:action [:send :authoritative]]])
       (= admission-ids (mapv :case (:admission c)))
       (= wire-ids (mapv :case (:wire c)))
       (= (vec (for [slot slots category slots] [slot category]))
          (mapv :case (get-in c [:binding-wire :categories])))))

(def marker "GESSO_PORTABLE_ROLE_EXECUTION ")

(defn complete-report? [report binding]
  (and (map? report)
       (= #{:scope :run-fingerprint :hosts :corpus-counts :correspondence :jvm-tests :node-tests} (set (keys report)))
       (= :reviewed-role-local-execution-v1 (:scope report))
       (string? (:run-fingerprint binding)) (= (:run-fingerprint binding) (:run-fingerprint report))
       (= #{:jvm :node} (:hosts report)) (= corpus-counts (:corpus-counts report))
       (= :equal-portable-observations (:correspondence report))
       (successful-tests? (:jvm-tests report)) (successful-tests? (:node-tests report))))

(defn compare! [binding jvm-corpus jvm-tests compiled node]
  (let [lines (filter #(str/starts-with? % marker) (str/split-lines (:out node "")))
        refuse #(throw (ex-info "Incomplete or mismatched role execution." {:reason %}))]
    (when-not (and (= 0 (:exit compiled) (:exit node)) (= 1 (count lines))) (refuse :execution))
    (let [observed (with-open [r (java.io.PushbackReader. (java.io.StringReader. (subs (first lines) (count marker))))]
                     (let [v (edn/read {:eof ::end} r)]
                       (when-not (= ::end (edn/read {:eof ::end} r)) (refuse :trailing-data)) v))
          report {:scope :reviewed-role-local-execution-v1 :run-fingerprint (:run-fingerprint binding)
                  :hosts #{:jvm :node} :corpus-counts corpus-counts :correspondence :equal-portable-observations
                  :jvm-tests jvm-tests :node-tests (:tests observed)}]
      (when-not (and (= #{:host :corpus :tests} (set (keys observed))) (= :node (:host observed))
                     (corpus-shape? jvm-corpus) (= jvm-corpus (:corpus observed))
                     (complete-report? report binding)) (refuse :correspondence))
      report)))
