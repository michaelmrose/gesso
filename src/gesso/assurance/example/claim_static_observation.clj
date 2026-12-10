(ns gesso.assurance.example.claim-static-observation
  "Source-bound selected static controls; the checker is a trusted observer."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.example.claim-settlement :as settlement]
            [gesso.assurance.subject :as subject]))

(def control-ids [:claim-control/typed-source :claim-control/typed-invalid-source])

(defn- definition! [ns-sym name kind]
  (let [portable? (= ns-sym 'gesso.assurance.example.claim-settlement)
        path (str (str/replace (str ns-sym) #"[.-]" #(if (= % ".") "/" "_"))
                  (if portable? ".cljc" ".clj"))
        read-options (cond-> {:eof ::end}
                       portable? (assoc :read-cond :allow :features #{:clj}))
        resource (or (io/resource path) (throw (ex-info "Missing Claim source" {:path path})))
        forms (binding [*ns* (the-ns ns-sym) *read-eval* false]
                (with-open [r (java.io.PushbackReader. (io/reader resource))]
                  (loop [acc []]
                    (let [f (read read-options r)]
                      (if (= ::end f) acc (recur (conj acc f)))))))
        matches (filter #(and (seq? %) (= kind (first %)) (= name (second %))) forms)]
    (when-not (= 1 (count matches))
      (throw (ex-info "Missing or duplicate Claim definition" {:path path :name name})))
    (first matches)))

(defn- literal-data? [form]
  (cond
    (map? form) (every? literal-data? (mapcat identity form))
    (or (vector? form) (set? form)) (every? literal-data? form)
    :else (or (nil? form) (boolean? form) (keyword? form)
              (string? form) (number? form) (char? form))))

(defn- surface-source! [requirements-ns]
  ;; Only the three shared portable literal constants are supported. Read
  ;; their actual source definitions; never evaluate arbitrary declarations
  ;; or substitute the already-loaded surface map for the original source.
  (let [surface-definition (definition! requirements-ns 'surface-declaration 'def)
        portable-ns 'gesso.assurance.example.claim-settlement
        allowed [['settlement/operation #'settlement/operation]
                 ['settlement/helpers #'settlement/helpers]
                 ['settlement/arguments #'settlement/arguments]]
        dependencies (mapv (fn [[reference expected-var]]
                             (let [name (:name (meta expected-var))
                                   definition (definition! portable-ns name 'def)
                                   value (last definition)]
                               (when-not (and (= expected-var (ns-resolve requirements-ns reference))
                                              (= 3 (count definition))
                                              (literal-data? value)
                                              (= value @expected-var))
                                 (throw (ex-info "Claim settlement constant differs from literal source"
                                                 {:reference reference})))
                               {:reference reference :definition definition :value value}))
                           allowed)
        constants (into {} (map (juxt :reference :value)) dependencies)
        surface (walk/postwalk #(get constants % %) (last surface-definition))]
    (when-not (and (= 3 (count surface-definition))
                   (literal-data? surface)
                   (= surface requirements/surface-declaration))
      (throw (ex-info "Claim declarations differ from loaded source" {})))
    {:surface surface
     :source-forms [surface-definition (mapv #(select-keys % [:reference :definition]) dependencies)]}))

(defn cases! []
  (let [m 'gesso.assurance.example.claim-model
        r 'gesso.assurance.example.claim-requirements
        {:keys [surface source-forms]} (surface-source! r)
        alternatives (last (definition! m 'alternatives 'def))
        alternative-id (definition! m 'alternative-id 'defn)
        surface-type '(typed.clojure/HMap
                       :mandatory {:operation typed.clojure/Kw
                                   :roles (typed.clojure/HMap
                                           :mandatory {:browser-role typed.clojure/Kw
                                                       :authority-role typed.clojure/Kw}
                                           :complete? true)}
                       :complete? false)
        ann #(list 'typed.clojure/ann-form %1 %2)
        signature '(typed.clojure/IFn [typed.clojure/Str typed.clojure/Kw -> typed.clojure/Kw])]
    (when-not (= alternatives model/alternatives)
      (throw (ex-info "Claim declarations differ from loaded source" {})))
    [{:id :operation :ns r :source-forms source-forms :positive (ann surface surface-type)
      :negative (ann (assoc surface :operation "request/claim") surface-type)}
     {:id :roles :ns r :source-forms source-forms :positive (ann surface surface-type)
      :negative (ann (assoc-in surface [:roles :authority-role] "authority") surface-type)}
     {:id :alternatives :ns m :positive (ann alternatives '(typed.clojure/Vec typed.clojure/Kw))
      :negative (ann (assoc alternatives 0 "accept") '(typed.clojure/Vec typed.clojure/Kw))}
     {:id :alternative-id :ns m :annotation (list 'typed.clojure/ann 'gesso.assurance.example.claim-model/alternative-id signature)
      :positive alternative-id
      :negative (apply list (concat (butlast alternative-id) ["not-a-keyword"]))}]))

(defn descriptor [cases]
  (mapv (fn [{:keys [id] :as c}]
          {:id id :fingerprint (:fingerprint (subject/describe-subject
                                             {:kind :operation :id (keyword "claim-static" (name id))
                                              :interface {:source (pr-str c)}}))}) cases))

(defn matches? [binding facts]
  (let [source (requirements/describe! (model/model-source))
        cases (cases!)]
    (and (= #{:source-fingerprint :cases :results} (set (keys facts)))
         (= (:application-id source) (:application-id binding))
         (= (:source-fingerprint source) (:source-fingerprint binding) (:source-fingerprint facts))
         (= (descriptor cases) (:cases facts))
         (= (mapv (fn [{:keys [id]}] {:id id :positive [] :negative [:typed.clojure/type-mismatch-error]}) cases)
            (:results facts)))))
