(ns gesso.assurance.example.claim-bounded-observation
  "Selected depth-two TLC observations, rechecked against current Claim source.
   The actual checker execution remains a trusted observer premise."
  (:require [gesso.assurance.example.claim-bounded-case :as bounded]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]))

(def control-ids [:claim-control/bounded-original :claim-control/mutated-guard])
(def violation {:type :invariant :name :gesso.assurance.example.claim-bounded-recife-test/original-source-invariants})

(defn- replay-matches? [original mutant paths replay]
  (try
    (let [steps (bounded/replay-paths! mutant paths)
          last-step (peek steps)
          index (peek (peek paths))]
      (and (= steps replay)
           (= bounded/depth-bound (count steps))
           (= bounded/mutant-id (:operation last-step))
           (= #{:claim/ownership-and-journal} (:violated last-step))
           (every? (comp empty? :violated) (pop steps))
           (nil? (bounded/step original (:before last-step) index))
           (= (mapv :after (pop steps))
              (mapv :after (bounded/replay! original (pop (peek paths)))))))
    (catch clojure.lang.ExceptionInfo _ false)))

(defn matches? [binding facts]
  (let [source (requirements/describe! (model/model-source))
        original (bounded/source :original) mutant (bounded/source :mutant)
        {:keys [good bad paths replay]} facts]
    (and (= #{:source-fingerprint :original :mutant :good :bad :paths :replay} (set (keys facts)))
         (= (:application-id source) (:application-id binding))
         (= (:source-fingerprint source) (:source-fingerprint binding) (:source-fingerprint facts))
         (= (bounded/case-description original) (:original facts))
         (= (bounded/case-description mutant) (:mutant facts))
         (= #{:trace :trace-info :distinct-states} (set (keys good)))
         (= :ok (:trace good)) (nil? (:trace-info good))
         (integer? (:distinct-states good)) (<= 7 (:distinct-states good))
         (= {:violation violation :modes #{:mutant}} bad)
         (vector? paths) (every? vector? paths)
         (every? #(and (<= (count %) bounded/depth-bound)
                       (every? (fn [i] (and (integer? i) (<= 0 i (dec (count (bounded/operation-ids mutant)))))) %)) paths)
         (vector? replay)
         (replay-matches? original mutant paths replay))))
