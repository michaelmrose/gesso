(ns gesso.assurance.example.claim-static-observation
  "Source-bound selected static controls; the checker is a trusted observer."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.assurance.subject :as subject]))

(def control-ids [:claim-control/typed-source :claim-control/typed-invalid-source])

(defn- definition! [ns-sym name kind]
  (let [path (str (str/replace (str ns-sym) #"[.-]" #(if (= % ".") "/" "_")) ".clj")
        resource (or (io/resource path) (throw (ex-info "Missing Claim source" {:path path})))
        forms (binding [*ns* (the-ns ns-sym) *read-eval* false]
                (with-open [r (java.io.PushbackReader. (io/reader resource))]
                  (loop [acc []]
                    (let [f (read {:eof ::end} r)]
                      (if (= ::end f) acc (recur (conj acc f)))))))
        matches (filter #(and (seq? %) (= kind (first %)) (= name (second %))) forms)]
    (when-not (= 1 (count matches))
      (throw (ex-info "Missing or duplicate Claim definition" {:path path :name name})))
    (first matches)))

(defn cases! []
  (let [m 'gesso.assurance.example.claim-model
        r 'gesso.assurance.example.claim-requirements
        surface (last (definition! r 'surface-declaration 'def))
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
    (when-not (and (= surface requirements/surface-declaration)
                   (= alternatives model/alternatives))
      (throw (ex-info "Claim declarations differ from loaded source" {})))
    [{:id :operation :ns r :positive (ann surface surface-type)
      :negative (ann (assoc surface :operation "request/claim") surface-type)}
     {:id :roles :ns r :positive (ann surface surface-type)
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
