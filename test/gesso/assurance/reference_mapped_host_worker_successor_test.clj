(ns gesso.assurance.reference-mapped-host-worker-successor-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]))

(deftest assembled-command-transport-managed-successor-recovery
  (recovery/check-assembled-recovery! true true))
