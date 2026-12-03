(ns gesso.assurance.example.claim-static-assets-test
  (:require [clojure.test :refer [deftest is]]
            [gesso.assurance.example.claim-boot :as boot]
            [gesso.assurance.example.claim-model :as model]
            [gesso.assurance.example.claim-requirements :as requirements]
            [gesso.live.application-preflight.fixture :as fixture])
  (:import [java.nio.charset StandardCharsets]))

(deftest original-static-assets-must-match-the-selected-delegate
  (let [original (requirements/describe! (model/model-source))
        required (get-in original [:requirements :claim/reader :static-assets])
        paths #{"/claim-assets/htmx.js" "/claim-assets/sse.js" "/claim-assets/runtime.js"}
        bytes (.getBytes "generated runtime" StandardCharsets/UTF_8)
        runtime (#'boot/descriptor bytes)
        forbidden (fn [& _] (throw (ex-info "Unexpected reader or policy call" {})))
        shell (#'boot/shell {:original original} forbidden forbidden forbidden bytes)
        check #(#'boot/require-static-assets! % required runtime)]
    (is (= paths (set (keys required))))
    (doseq [invalid [nil {} (dissoc required "/claim-assets/runtime.js")]]
      (is (= :invalid-static-asset-inventory
             (:reason (fixture/error-data #(#'boot/require-static-assets! forbidden invalid runtime))))))
    (is (= paths (set (keys (check shell)))))
    (is (= runtime (get (check shell) "/claim-assets/runtime.js")))
    (doseq [path paths
            mutate [(constantly {:status 404 :body "missing"})
                    #(assoc % :body "foreign bytes")
                    #(assoc-in % [:headers "content-type"] "text/html")]]
      (let [bad (fn [ctx] (cond-> (shell ctx) (= path (:uri ctx)) mutate))
            error (fixture/error-data #(check bad))]
        (is (= ::boot/invalid-boot (:error/type error)) path)
        (is (= :served-artifact-mismatch (:reason error)) path)
        (is (= path (:path error)) path)))
    (is (= paths (set (keys (check shell)))))))
