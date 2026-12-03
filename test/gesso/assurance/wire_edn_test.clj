(ns gesso.assurance.wire-edn-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [gesso.assurance.wire-edn :as wire]))

(deftest shared-print-contract-preserves-legacy-wire-bytes
  (let [value (with-meta (array-map :job/id :job/a
                                    :job/facts ["quoted \"text\"\nline" #{1 2}]
                                    :job/empty {}) {:diagnostic true})
        legacy (binding [*print-length* nil *print-level* nil
                         *print-readably* true *print-dup* false
                         *print-meta* false *print-namespace-maps* true]
                 (pr-str value))]
    (doseq [settings [{#'*print-length* 0}
                      {#'*print-level* 1}
                      {#'*print-readably* false}
                      {#'*print-dup* true}
                      {#'*print-meta* true}
                      {#'*print-namespace-maps* false}
                      {#'*print-length* 0 #'*print-level* 0
                       #'*print-readably* false #'*print-dup* true
                       #'*print-meta* true #'*print-namespace-maps* false}]]
      (with-bindings settings
        (let [outer (select-keys (get-thread-bindings) (keys settings))]
          (is (= legacy (wire/encode value)))
          (is (= value (edn/read-string (wire/encode value))))
          (is (= legacy (wire/with-print-settings (pr-str value))))
          (is (= outer (select-keys (get-thread-bindings) (keys settings))))
          (is (thrown? Exception (wire/with-print-settings (throw (Exception. "failure")))))
          (is (= outer (select-keys (get-thread-bindings) (keys settings)))))))))
