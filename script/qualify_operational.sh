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
for tool in git java clojure bb shard ygg zfs tar tee; do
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
[[ ! -L target ]] || fail 'target must not be a symlink'
git check-ignore -q -- target/gesso-operational.probe || fail 'records path must be ignored'
mkdir -p target
work=$(mktemp -d "$root/target/gesso-operational.XXXXXXXX")
artifact="target/operational-${work##*.}/claim.js"
export GESSO_QUALIFICATION_DIR="$work"
basket=
collection=not-dispatched
# An archive is a diagnostic copy, never the original custody subject.
# Preserve the primary exit status; archive failure on success is an error.
archive_on_exit() {
  local rc=$? tmp path
  trap - EXIT
  set +e
  printf '%s\n' "$rc" > "$work/launcher.exit"
  printf '%s\n' "$collection" > "$work/collection.status"
  local -a paths=("${work#"$root/"}")
  for path in "$artifact" "$artifact.gesso-artifact.edn" "$artifact.release-inputs.edn"; do
    if [[ ! -L ${artifact%/*} && -f $path && ! -L $path ]]; then paths+=("$path"); fi
  done
  if [[ -n $basket ]]; then paths+=("${basket#"$root/"}"); fi
  tmp=$(mktemp "$work.archive.XXXXXXXX")
  if [[ -n $tmp ]] && tar --one-file-system -czf "$tmp" -C "$root" -- "${paths[@]}" && mv -T -- "$tmp" "$work.tar.gz"; then
    printf '\nHandover archive: %s.tar.gz\n' "$work"
  else
    printf '\nArchive creation failed; retain records at %s (and original basket).\n' "$work" >&2
    [[ $rc != 0 ]] || rc=1
  fi
  printf 'Collection: %s. Keep the original basket and artifact; no custody or release decision issued.\n' "$collection"
  exit "$rc"
}
trap archive_on_exit EXIT
printf '%s\n' "$revision" > "$work/revision.txt"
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
collection=unresolved
# Use the supervisor's explicit path, never the most recent run or symlink.
# Preserve both pipeline exit codes, including on a failed test run.
set +e
shard run --workers "$workers" --assurance-run "$work/run.edn" 2>&1 | tee "$work/shard.log"
statuses=("${PIPESTATUS[@]}")
set -e
status=${statuses[0]}
printf '%s\n' "$status" > "$work/shard.exit"
printf '\nRun binding: %s/run.edn\nShard exit: %s\n' "$work" "$status"
[[ ${statuses[1]} == 0 ]] || fail 'could not capture Shard output'
mapfile -t candidates < <(sed -n 's/^SHARD RUN \(.*\) JOBS 18$/\1/p' "$work/shard.log")
if [[ ${#candidates[@]} == 1 ]]; then
  candidate=${candidates[0]}
  if [[ ${candidate%/*} == "$root/.ygg/runs" && ${candidate##*/} =~ ^run-[0-9]{8}-[0-9]{6}-[a-f0-9]{8}$ &&
        ! -L .ygg && ! -L .ygg/runs && -d $candidate && ! -L $candidate &&
        -f $candidate/jobs.edn && ! -L $candidate/jobs.edn ]] &&
      bb assurance:managed-manifest "$work/run.edn" "$candidate/jobs.edn" > "$work/manifest-check.edn" 2> "$work/manifest-check.stderr"; then
    basket=$candidate
    printf '%s\n' "$basket" > "$work/basket-path.txt"
  fi
fi
if [[ -z $basket ]]; then
  printf 'No unique matching managed basket; archive preparation and supervisor diagnostics only.\n' >&2
  if [[ $status != 0 ]]; then exit "$status"; else exit 1; fi
fi
# Shard emits RETAINED only after its complete report and retirement checks.
# This is a trusted stopped-run premise, NOT independent custody proof.
if [[ $status == 0 || $status == 1 ]] &&
    grep -Fxq -- "SHARD RETAINED $basket managed assurance; clean explicitly after qualification" "$work/shard.log"; then
  collection=refused
  if bb assurance:collect "$work/run.edn" "$basket" > "$work/attempt.partial.edn" 2> "$work/collection.stderr"; then
    mv -- "$work/attempt.partial.edn" "$work/attempt.edn"
    collection=collected
  fi
else
  collection=stop-not-established
fi
if [[ $collection != collected ]]; then
  printf 'Automatic collection not established; inspect and confirm worker termination before collecting:\n  bb assurance:collect %q %q > %q\n' "$work/run.edn" "$basket" "$work/attempt.edn" >&2
  if [[ $status == 0 ]]; then status=1; fi
fi
exit "$status"
