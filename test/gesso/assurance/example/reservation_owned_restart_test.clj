(ns gesso.assurance.example.reservation-owned-restart-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.example.reservation-installed-test :as installed]
            [gesso.assurance.example.reservation-custody-fixture :as custody-fixture]))

(deftest owned-reservation-retains-history-under-a-new-generation
  (binding [installed/*owned-policy?* true
            installed/*owned-reopen?* true
            installed/*selected-manifest?* true]
    (installed/exercise-installed!)))

(deftest provisioned-reservation-reopens-under-a-new-generation
  (binding [installed/*owned-policy?* true
            installed/*owned-reopen?* true
            installed/*selected-manifest?* true]
    (custody-fixture/exercise! installed/exercise-installed!)))

(deftest pending-reservation-publication-survives-owner-replacement
  (binding [installed/*owned-policy?* true
            installed/*owned-reopen?* true
            installed/*selected-manifest?* true
            installed/*pending-reopen?* true]
    (installed/exercise-installed!)))
