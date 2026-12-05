(ns gesso.assurance.operational-reservation-writer-boundary-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.operational-reservation-writer-boundary :as boundary]
            [gesso.assurance.reference-writer-classification :as classification]))

(defn- error-data [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest selected-writer-source-inventory-requires-current-reviewed-bytes
  (let [digest @#'boundary/source-digest
        reviewed @#'boundary/reviewed-reservation-sources
        shared (classification/checked-reviewed-sources!)
        expected-paths #{"gesso/assurance/example/physical_single_node_proving.clj"
                         "gesso/assurance/example/reservation_assembly.clj"
                         "gesso/assurance/operational_writer_ingress.clj"
                         "gesso/model/tx.clj"}]
    (is (= expected-paths (set (keys reviewed))))
    (is (= (merge shared reviewed) (#'boundary/reviewed-sources!)))
    (doseq [[path expected] reviewed]
      (is (= expected (digest path)) path)
      (doseq [observed [nil "foreign-reviewed-source"]]
        (with-redefs [boundary/source-digest
                      (fn [p] (if (= path p) observed (digest p)))]
          (is (= {:reason :unreviewed-reservation-writer-source
                  :path path :expected-digest expected :observed-digest observed}
                 (error-data #'boundary/reviewed-sources!)) path))))
    ;; Replacing the shared classifier is not a route around either inventory.
    (with-redefs [classification/checked-reviewed-sources! (constantly shared)]
      (is (= :reservation-premise-boundary-replaced
             (:reason (error-data #'boundary/reviewed-sources!)))))
    (is (= (merge shared reviewed) (#'boundary/reviewed-sources!)))))
