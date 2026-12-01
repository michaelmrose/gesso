(ns gesso.live.browser.recovery-checkpoint
  "One outstanding command checkpoint per selected storage slot. Untrusted
   tab-local transport memory only; never a settlement or authority."
  (:require [gesso.live.browser.optimistic-htmx :as bridge]))

(defn read-command [storage slot]
  (when-let [encoded (.getItem storage slot)]
    (bridge/decode-command-edn encoded)))

(defn record-handoff!
  "Do not overwrite an unresolved identity, even with another execution of
   the same command. Recovery must be separately and explicitly authorized."
  [storage slot command]
  (when (some? (.getItem storage slot))
    (throw (ex-info "An unresolved command checkpoint already exists."
                    {:error/type ::unresolved-command})))
  (.setItem storage slot (bridge/encode-command-edn command))
  nil)

(defn record-settlement!
  "Remove only the exact original command checkpoint on a caller-qualified
   correlated outcome. The caller owns outcome qualification."
  [storage slot command settlement]
  (when (and (= command (read-command storage slot))
             (= (:command-id command) (:command-id settlement))
             (= (:execution-id command) (:execution-id settlement)))
    (.removeItem storage slot)
    true))
