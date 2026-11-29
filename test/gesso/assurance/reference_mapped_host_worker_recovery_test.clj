(ns gesso.assurance.reference-mapped-host-worker-recovery-test
  (:require [clojure.test :refer [deftest]]
            [gesso.assurance.reference-mapped-host-recovery-test :as recovery]))

(deftest assembled-command-transport-recovers-after-reopen-and-copy
  (recovery/check-assembled-recovery! true false true true false false false true))

(deftest assembled-command-transport-observed-recovery
  (recovery/check-assembled-recovery! false false))
