(ns gesso.assurance.operational-role-execution-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-role-execution :as role]
            [gesso.assurance.operational-portable-rule-job :as job]
            [gesso.assurance.operational-rule-readers :as readers]))

(deftest two-host-comparison-refuses-omitted-or-substituted-cases
  ;; Synthetic portable observations exercise the comparator, not runtime parity.
  (let [binding {:run-fingerprint "fixture"}
        masks (mapv #(hash-map :mask %) (range 128))
        pairs (fn [kinds] (vec (for [kind kinds mask (range 128)] {:kind kind :mask mask})))
        cases #(mapv (fn [id] {:case id}) %)
        slots [:principal :actor :authority :host :command-id :execution-id]
        corpus {:identity masks :admission (cases @#'role/admission-ids)
                :suspension (pairs [:receive :environment]) :action (pairs [:send :authoritative])
                :wire (cases @#'role/wire-ids)
                :binding-wire {:roundtrips masks :categories (cases (for [a slots b slots] [a b]))}}
        rows (zipmap (readers/test-ids (job/role-test-inventory)) (repeat {:test 1 :pass 1 :fail 0 :error 0}))
        observation {:host :node :corpus corpus :tests rows}
        node (fn [o] {:exit 0 :out (str role/marker (pr-str o) "\n")})
        compare! #(role/compare! binding corpus rows {:exit 0} %)]
    (is (role/complete-report? (compare! (node observation)) binding))
    (doseq [bad [(node (assoc observation :host :jvm))
                 (node (assoc-in observation [:corpus :action 0 :result] :different))
                 (node (update observation :tests dissoc (first (keys rows))))
                 (assoc (node observation) :exit 1)
                 (update (node observation) :out str (:out (node observation)))
                 (update (node observation) :out #(str (subs % 0 (dec (count %))) " :extra\n"))]]
      (is (thrown? clojure.lang.ExceptionInfo (compare! bad))))
    (doseq [changed [(update corpus :suspension pop)
                     (assoc-in corpus [:wire 0 :case] [:substitute])
                     (assoc-in corpus [:admission 0 :case] [:substitute])
                     (assoc-in corpus [:binding-wire :categories 0 :case] [:substitute])]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (role/compare! binding changed rows {:exit 0} (node (assoc observation :corpus changed))))))))
