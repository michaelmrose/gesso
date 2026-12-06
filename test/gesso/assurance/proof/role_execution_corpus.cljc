(ns gesso.assurance.proof.role-execution-corpus
  (:require [gesso.choreo.typed-nominal-transition-boundary-test :as transition]
            [gesso.choreo.identity-test :as identity]))

(defn observations []
  {:identity (transition/portable-identity-corpus)
   :admission (transition/portable-admission-corpus)
   :suspension (transition/portable-suspension-corpus)
   :action (transition/portable-action-corpus)
   :wire (identity/portable-wire-corpus)
   :binding-wire (transition/portable-binding-wire-corpus)})
