(ns gesso.assurance.rule-use-sites
  "Source-owned structural use-site inventory, not proof or admission.
   Preserve original operand order, literal payloads and assignment targets.
   An inventory of what is present cannot establish what ought to be present."
  (:require [gesso.assurance.rule :as rule]
            [gesso.assurance.proof.operation-set :as operation-set]))

(defn- expression-sites [expression]
  (letfn [(walk [[op operand :as expr] path]
            (let [leaf? (#{:read :literal} op)
                  entry (cond-> {:operator op}
                          leaf? (assoc :operand operand)
                          (not leaf?) (assoc :arity (dec (count expr))))]
              (cons [path entry]
                    (when-not leaf?
                      (mapcat (fn [index] (walk (nth expr index) (conj path index)))
                              (range 1 (count expr)))))))]
    (into {} (walk expression []))))

(defn describe-rule!
  "Recheck original syntax and enumerate every operator occurrence by its
   exact operand path. Literal payloads (including sets) are atomic. Does
   not type-check, evaluate or establish any required-use completeness."
  [declaration]
  (let [checked (rule/check-rule! declaration)]
    {:syntax-version rule/rule-version
     :sites (expression-sites (:expression checked))
     :authority :none}))

(defn describe-operation-set!
  "Recheck the original typed catalog once. Enumerate initial, invariant,
   guard and replacement expression sites, retaining operation and target
   identities and exact declared frames (including empty write sets).
   Return the existing unadmitted catalog report alongside the inventory.
   Neither a report supplied by a caller nor an inferred required inventory
   is accepted as source."
  [catalog]
  (let [checked (operation-set/check-operation-set! catalog)]
    {:catalog-report checked
     :sites (into {[:initial-condition] (expression-sites (get-in catalog [:initial-condition :expression]))}
                  (concat
                   (for [[id declaration] (:invariants catalog)]
                     [[:invariants id] (expression-sites (:expression declaration))])
                   (for [{:keys [id construction]} (:operations catalog)]
                     [[:guards id] (expression-sites (get-in construction [:guard :expression]))])
                   (for [{:keys [id construction]} (:operations catalog)
                         [target expression] (:replacements construction)]
                     [[:replacements id target] (expression-sites expression)])))
     :frames (into {} (map (fn [{:keys [id construction]}] [id (:frame construction)]))
                   (:operations catalog))
     :authority :none}))

(defn operand-uses
  "Project a site inventory to counts of a leaf's immediate parent operator,
   operand position and value. This is deliberately weaker than full paths."
  [sites leaf-operator]
  (frequencies
   (for [[path {:keys [operator operand]}] sites :when (= leaf-operator operator)]
     [(if (empty? path) :root (:operator (get sites (pop path))))
      (if (empty? path) 0 (peek path)) operand])))
