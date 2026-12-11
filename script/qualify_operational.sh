#!/usr/bin/env bash
# Prepare and dispatch one native managed Operational attempt, not admission.
set -euo pipefail
umask 077
fail() { printf 'Refused: %s\n' "$*" >&2; exit 1; }
usage() { printf 'Usage: bb qualify:operational [-n N]\n'; }
workers=6
case $# in
  0) ;;
  1) [[ $1 == --help ]] || { usage >&2; exit 2; }; usage; exit 0 ;;
  2) [[ $1 == -n && $2 =~ ^[1-9][0-9]{0,2}$ ]] && (( $2 <= 256 )) || { usage >&2; exit 2; }; workers=$2 ;;
  *) usage >&2; exit 2 ;;
esac
for tool in git java clojure bb shard ygg zfs; do
  command -v "$tool" >/dev/null || fail "$tool is not on PATH"
done
root=$(git rev-parse --show-toplevel)
[[ $(pwd -P) == "$root" ]] || fail 'run from the repository root'
revision=$(git rev-parse HEAD)
[[ -z $(git status --porcelain --untracked-files=all) ]] || fail 'checkout must be clean'
version=$(java -version 2>&1)
[[ "$version" =~ version\ \"25([.\"+-]) ]] || fail 'Java 25 is required'
printf 'Revision: %s\nShard: %s\nYgg: %s\n' "$revision" "$(command -v shard)" "$(command -v ygg)"
printf 'Confirm reviewed native Shard/ZFS confinement and all five actual observers (JVM, Typed, formal, Aleph, Chromium) are available. [y/N] '
read -r confirmed || fail 'confirmation required'
[[ "$confirmed" == y || "$confirmed" == Y ]] || fail 'native prerequisites not confirmed'
# Original build! and bind-checkout! independently enforce source cleanliness,
# hidden index flags, unused ignored outputs, compiler basis and receipt identity.
work=$(mktemp -d /tmp/gesso-operational.XXXXXXXX)
artifact="target/operational-${work##*.}/claim.js"
export GESSO_QUALIFICATION_DIR="$work"
printf 'Retain preparation records at %s and bound artifact %s\n' "$work" "$artifact"
cat > "$work/request.edn" <<REQUEST
{:profile-id :claim-profile/selected-qualification-v1
 :artifact-path "$artifact"
 :selected-operational-job-ids
 #{:operational-job/claim-orders :operational-job/claim-acquisition
   :operational-job/reservation-installed :operational-job/portable-rules
   :operational-job/claim-browser :operational-job/claim-recovery
   :operational-job/writer-isolation-lifecycle}
 :observers {:jvm {:status :available} :typed {:status :available}
             :formal {:status :available} :aleph {:status :available}
             :chromium {:status :available}}}
REQUEST
clojure -M:dev -m gesso.assurance.operational-release-build "$artifact"
bb assurance:plan "$work/request.edn" > "$work/plan.edn"
bb assurance:bind-run "$work/plan.edn" > "$work/run.edn"
bb assurance:managed-inventory "$work/run.edn" > "$work/inventory.edn"
clojure -M:dev:portable-rule-job -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire])) (println (wire/encode (inputs/observe! :node nil))) (shutdown-agents)' > "$work/node-inputs.edn"
clojure -M:dev:outbox-browser -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire]) (quote [gesso.live.browser.chromium :as chromium])) (println (wire/encode (inputs/observe! :browser (chromium/chromium-executable)))) (shutdown-agents)' > "$work/browser-inputs.edn"
clojure -M -e '
(require (quote [clojure.edn :as edn]) (quote [gesso.assurance.operational-release-build :as release]))
(let [read! #(edn/read-string (slurp (str (System/getenv "GESSO_QUALIFICATION_DIR") "/" %)))
      bound (read! "run.edn")
      r (release/read-current! (.getCanonicalPath (java.io.File. ".")) (:binding bound))
      jobs (:jobs (read! "inventory.edn"))]
  (when-not (and (= 18 (count jobs)) (= 18 (count (set (map :id jobs))))
                 (release/reviewed-inputs-match? (:snapshot r) (read! "node-inputs.edn") (read! "browser-inputs.edn")))
    (throw (ex-info "Compiler bases or complete managed inventory do not match" {}))))
(shutdown-agents)'
[[ $(git rev-parse HEAD) == "$revision" ]] || fail 'revision changed during preparation'
[[ -z $(git status --porcelain --untracked-files=all) ]] || fail 'checkout changed during preparation'
printf 'Dispatching the complete managed attempt. Do not clean the retained basket.\n'
# Preserve the real Shard exit status. No automatic retry, cleanup or signing.
status=0
shard run --workers "$workers" --assurance-run "$work/run.edn" || status=$?
printf '\nRun binding: %s/run.edn\nShard exit: %s\n' "$work" "$status"
printf 'After workers stop, collect the actual retained basket:\n  bb assurance:collect %q /absolute/path/to/stopped-basket > %q\n' "$work/run.edn" "$work/attempt.edn"
printf 'Retain the source, artifact and records. Follow doc/claim-profile-selection.md for independent predecessor inspection and full same-plan successor. This command does not qualify or activate a deployment.\n'
exit "$status"
