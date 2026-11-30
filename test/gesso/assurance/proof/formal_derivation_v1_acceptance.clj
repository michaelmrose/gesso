(ns gesso.assurance.proof.formal-derivation-v1-acceptance
  "Finite executable shadow of the formal tracked-prefix judgment.
   Not an independent Lean build or a production admission capability."
  (:require [clojure.set :as set]
            [gesso.assurance.proof.formal-derivation-v1-decoder :as decoder]))

(defn- selected? [op formula index expected]
  (and (= op (first formula)) (integer? index)
       (<= 0 index) (< index (dec (count formula)))
       (= expected (nth formula (inc index)))))

(defn- local? [premises {:keys [rule direct conclusion index]} sources]
  (let [[p q] sources n (count sources)]
    (case rule
      :premise (and (zero? n) (some? direct) (= conclusion (get premises direct)))
      :truth-introduction (and (zero? n) (= [:true] conclusion))
      :implication-reflexivity (and (zero? n) (= :implies (first conclusion))
                                   (= (second conclusion) (nth conclusion 2)))
      :conjunction-introduction (and (<= 2 n) (= conclusion (into [:and] sources)))
      :conjunction-elimination (and (= 1 n) (selected? :and p index conclusion))
      :implication-elimination (and (= 2 n) (= p [:implies q conclusion]))
      :disjunction-introduction (and (= 1 n) (selected? :or conclusion index p))
      false)))

(defn compare-subject
  "Decode original data, then decide the formal shadow. Sets implement
   extensional membership of the Lean inherited/reached lists without
   expanding repeated paths exponentially. Decoder rejection is separate."
  [source]
  (let [decoded (try (decoder/decode! source)
                     (catch clojure.lang.ExceptionInfo e
                       {:status :outside-fragment :reason (:reason (ex-data e))}))]
    (if (= :outside-fragment (:status decoded))
      (assoc decoded :authority :none)
      (let [{:keys [lines premises premise-table step-table atom-table variables goal]} decoded
            checked (reduce (fn [prior line]
                              (let [sources (mapv prior (:references line))]
                                (if (local? premises line (mapv :conclusion sources))
                                  (assoc prior (:id line)
                                         (assoc line
                                                :inherited (into (if (some? (:direct line)) #{(:direct line)} #{})
                                                                 (mapcat :inherited sources))
                                                :reached (into #{(:id line)} (mapcat :reached sources))))
                                  (reduced {:invalid-line (:id line)}))))
                            {} lines)
            final (get checked (:id (peek lines)))
            reason (cond
                     (contains? checked :invalid-line) :invalid-local-step
                     (not= goal (:conclusion final)) :wrong-final-conclusion
                     (not= (set (range (count step-table))) (:reached final)) :unused-proof-steps
                     (not= (set (range (count premise-table))) (:inherited final)) :unused-premises)
            ;; Exact variable coverage is a production envelope condition,
            ;; not a premise of the abstract AcceptedDerivation judgment.
            variable-coverage (= (set (keys variables)) (into #{} (mapcat :readers atom-table)))]
        {:status (if reason :rejected :accepted)
         :reason reason :authority :none :variable-coverage variable-coverage
         :production-envelope-accepted? (and (nil? reason) variable-coverage)
         :open-premises (when-not reason (into #{} (map premise-table) (:inherited final)))
         :reached (when-not reason (into #{} (map step-table) (:reached final)))}))))
