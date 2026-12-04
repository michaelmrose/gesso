(ns gesso.assurance.example.reservation-owned-host-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.example.reservation-installed-test :as installed]))

(deftest owned-reservation-bootstrap-operations-and-worker
  (binding [installed/*owned-policy?* true]
    (installed/exercise-installed!)))

(deftest owned-reservation-reclaims-lost-lease
  (binding [installed/*owned-policy?* true
            installed/*maintenance-reclaim?* true]
    (installed/exercise-installed!)))
