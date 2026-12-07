(ns gesso.assurance.operational-role-source-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-role-source :as role]
            [gesso.assurance.operational-application-inventory :as inventory]
            [gesso.assurance.operational-source-inventory :as source]))

(deftest independent-role-inventory-refuses-coordinated-omissions
  (let [binding {:run-fingerprint "role-source" :operational-source-fingerprint inventory/source-fingerprint}
        report (role/observe! binding)
        observed (:inventory report)]
    (is (= #{:request/claim :slot/reserve :slot/release} (set (keys (:commands observed)))))
    (is (= role/required-inventory observed))
    (is (role/matches? binding report))
    (doseq [bad [(update observed :commands dissoc :slot/reserve)
                 (update-in observed [:commands :request/claim :entry :browser] disj :execution-id)
                 (assoc-in observed [:commands :slot/release :entry :authority] #{:command-id})
                 (update-in observed [:commands :slot/reserve :reply :correlation] disj :command-id)
                 (update-in observed [:recovery :entry :browser] disj role/provisional)
                 (assoc-in observed [:recovery :policy :commit-unknown :execution-identity] :reuse)
                 (assoc-in observed [:acquisition :reservation :stream-route] "/foreign")]]
      (is (not (role/matches? binding (assoc report :inventory bad))))
      (with-redefs [role/observe-inventory! (constantly bad)]
        (is (thrown? clojure.lang.ExceptionInfo (role/observe! binding)))))
    (is (thrown? clojure.lang.ExceptionInfo (role/observe! (assoc binding :operational-source-fingerprint "foreign"))))
    (let [original (source/describe!)]
      (with-redefs [source/describe! (constantly (update original :entries dissoc (first (keys (:entries original)))))]
        (is (thrown? clojure.lang.ExceptionInfo (role/observe! binding)))))))
