(ns gesso.live.browser.recovery-checkpoint
  "One outstanding command checkpoint per selected storage slot. Untrusted
   tab-local transport memory only; never a settlement or authority."
  (:require [gesso.choreo.identity :as identity]
            [gesso.live.optimistic.protocol :as protocol]
            [gesso.live.progression :as progression]
            [gesso.live.progression.http :as http]
            [gesso.live.browser.optimistic-htmx :as bridge]))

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

(defn recovery-command
  "New attempt of the same command; the stored original remains unchanged."
  [original]
  (protocol/command (assoc (dissoc original :protocol-version)
                           :execution-id (identity/execution-id (random-uuid)))))

(defn record-recovery-settlement!
  "The caller qualifies the authoritative outcome. A stale attempt may not
   retire a replaced checkpoint or a settlement for another execution."
  [storage slot original attempt settlement]
  (when (and (= original (read-command storage slot))
             (= (dissoc original :execution-id) (dissoc attempt :execution-id))
             (not= (:execution-id original) (:execution-id attempt))
             (= (:command-id attempt) (:command-id settlement))
             (= (:execution-id attempt) (:execution-id settlement)))
    (.removeItem storage slot)
    true))

(defn read-minimum [storage slot]
  (http/decode-request-progression (.getItem storage slot)))

(defn retain-minimum!
  "Persist untrusted read debt before forgetting command identity. A failed
   read or write must propagate; absence is not inferred from storage errors."
  [storage slot requirement]
  (let [minimum (progression/compose (read-minimum storage slot)
                                     (progression/require-requirement! requirement))]
    (.setItem storage slot (http/encode-request-progression minimum))
    minimum))

(defn retain-adopted-basis!
  "Compact only requirements covered by the admitted response minimum.
   A concurrent newer requirement survives. Retain the installed basis as a
   lower bound for the next runtime, not as proof of its initial DOM."
  [storage slot minimum basis]
  (let [covered (progression/required-bases minimum)
        remaining (remove covered (progression/required-bases (read-minimum storage slot)))
        retained (progression/requirement-from-bases (conj (set remaining) basis))]
    (.setItem storage slot (http/encode-request-progression retained))
    retained))
