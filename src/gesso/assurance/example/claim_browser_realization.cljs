(ns gesso.assurance.example.claim-browser-realization
  "Document-bound realization required only by the generated Claim entrypoint."
  (:require [gesso.assurance.example.claim-browser :as claim-browser]))

;; The application loads its deferred script after the managed page exists.
;; Refuse an invalid document; do not silently initialize without its floor.
(def realization-options (claim-browser/realization-options! js/document))
