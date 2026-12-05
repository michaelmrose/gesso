(ns gesso.assurance.example.reservation-authoring-installation
  "Opt-in installation of a publicly built Reservation artifact, without a
   browser observer or synthetic artifact receipt. Not a release gate."
  (:require [clojure.test :as t :refer [deftest is]]
            [gesso.assurance.example.reservation-assembly :as reservation]
            [gesso.assurance.example.reservation-installed-test :as installed]
            [gesso.live.browser.build :as build]
            [gesso.live.browser.entrypoint :as entrypoint]))

(def ^:dynamic *artifact-path* nil)

(deftest compiled-reservation-authoring-installation
  (let [manifest (entrypoint/compile-browser-assembly! (reservation/browser-declaration))
        verify! #(build/verify-generated-artifact! manifest *artifact-path*)
        before (verify!)]
    (is (= #{:slot/reserve :slot/release} (:required-plan-keys (:stamp before))))
    (binding [installed/*browser-artifact* *artifact-path*]
      (installed/exercise-installed!))
    (is (= before (verify!)))))

(defn -main [& args]
  (try
    (when-not (= 1 (count args))
      (throw (ex-info "Supply one built Reservation artifact path." {})))
    (let [counts (ref t/*initial-report-counters*)]
      (binding [t/*report-counters* counts *artifact-path* (first args)]
        (t/test-vars [#'compiled-reservation-authoring-installation]))
      (prn @counts)
      (when-not (and (= 1 (:test @counts)) (pos? (:pass @counts))
                     (zero? (+ (:fail @counts) (:error @counts))))
        (throw (ex-info "Reservation authoring installation failed." @counts))))
    (finally (shutdown-agents))))
