(ns gesso.assurance.operational-inventory-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-inventory :as inventory]
            [gesso.assurance.example.claim-profile :as claim]))

;; Independent review partition, not generated from the implementation or jobs.
(def expected
  {:operational/rules #{1 3 5}
   :operational/construction #{11 19 30}
   :operational/authority #{10 14 15}
   :operational/commit-recovery #{12 17 27}
   :operational/browser #{21 22 23 24}
   :operational/live #{26 28 29}
   :operational/host #{8 9 31}
   :operational/acceptance #{34}
   :operational/release #{35 36 37 38 39}
   :operational/execution #{59 61}
   :operational/envelope #{60}
   :operational/build #{62}})

(deftest original-operational-scope
  (let [p (inventory/describe!) rows (:capabilities p)]
    (is (= expected (into {} (map (fn [[id row]] [id (:packets row)])) rows)))
    (is (= 32 (count (set (mapcat :packets (vals rows))))))
    (is (= (:fingerprint p) (:fingerprint (inventory/describe!))))
    (doseq [[id row] rows]
      (is (= #{:packets :boundary :source :positive :negative :limit} (set (keys row))) (str id))
      (is (keyword? (:boundary row)))
      (is (some? (io/resource (:source row))) (:source row))
      (doseq [k [:positive :negative :limit]] (is (seq (get row k)) (str id k))))))

(deftest omissions-and-substitution-remain-visible
  (let [p (inventory/describe!) rows (:capabilities p)
        compare! inventory/compare-inventory!]
    (is (= :description-matched (:status (compare! rows))))
    (is (= (set (keys expected)) (:missing (compare! {}))))
    (doseq [id (keys expected)]
      (let [r (compare! (dissoc rows id))]
        (is (= #{id} (:missing r)))
        (is (= :incomplete-or-mismatched (:status r)))
        (is (= (:fingerprint p) (:fingerprint r)))))
    (doseq [[id row] rows k [:boundary :source :positive :negative :limit :packets]]
      (is (= #{id} (:mismatched (compare! (assoc rows id (dissoc row k)))))))
    (let [r (compare! (:requirements (claim/describe!)))]
      (is (= (set (keys expected)) (:missing r)))
      (is (seq (:unexpected r))))
    (is (= #{:other/capability} (:unexpected (compare! (assoc rows :other/capability {})))))
    (doseq [r [(compare! rows) (compare! {})]]
      (is (= :none (:authority r)))
      (is (= :not-issued (:certificate r)))
      (is (= :not-performed (:qualification r))))
    (doseq [bad [nil [] {:unqualified {}}]]
      (is (thrown? clojure.lang.ExceptionInfo (compare! bad))))))
