(ns gesso.assurance.example.reservation-owned-restart-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.example.reservation-installed-test :as installed]))

(deftest owned-reservation-retains-history-under-a-new-generation
  (binding [installed/*owned-policy?* true
            installed/*owned-reopen?* true
            installed/*selected-manifest?* true]
    (installed/exercise-installed!)))
