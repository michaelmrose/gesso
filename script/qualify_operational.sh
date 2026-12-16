#!/usr/bin/env bash
# Prepare and dispatch one native managed Operational attempt, not admission.
set -euo pipefail
umask 077
fail() { printf 'Refused: %s\n' "$*" >&2; exit 1; }
usage() { printf 'Usage: bb qualify:operational [-n N] [--recovery]\n  --recovery interrupts one started run, collects evidence, cleans verified clones, recollects and reruns all 18 jobs.\n'; }
workers=6
recovery=false
seen_workers=false
if [[ $# == 1 && $1 == --help ]]; then usage; exit 0; fi
while (( $# )); do
  case $1 in
    --recovery) [[ $recovery == false ]] || { usage >&2; exit 2; }; recovery=true; shift ;;
    -n)
      [[ $seen_workers == false && ${2:-} =~ ^[1-9][0-9]{0,2}$ ]] && (( $2 <= 256 )) || { usage >&2; exit 2; }
      workers=$2; seen_workers=true; shift 2 ;;
    *) usage >&2; exit 2 ;;
  esac
done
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
if [[ $recovery == true ]]; then
  ygg help | grep -F -- '--expect-status' >/dev/null ||
    fail 'recovery requires Ygg with guarded clean --expect-status (v3791 or later)'
  printf 'Recovery interrupts this run and removes its verified worker clones after collection. Requires Ygg clean --expect-status and sudo -n for ps, lsns, fuser and ZFS. After evidence preservation it reruns all 18 jobs and retains the new clones.\n'
fi
printf 'Confirm reviewed native Shard/ZFS confinement and all five actual observers (JVM, Typed, formal, Aleph, Chromium) are available. [y/N] '
read -r confirmed || fail 'confirmation required'
[[ "$confirmed" == y || "$confirmed" == Y ]] || fail 'native prerequisites not confirmed'
# Avoid an expensive build for an occupied host. Shard checks again
# under its run lock because the workspace may change during preparation.
bb -cp src "$(dirname -- "${BASH_SOURCE[0]}")/check_operational_stop.clj" --require-idle
# Original build! and bind-checkout! independently enforce source cleanliness,
# hidden index flags, unused ignored outputs, compiler basis and receipt identity.
[[ ! -L target ]] || fail 'target must not be a symlink'
git check-ignore -q -- target/gesso-operational.probe || fail 'records path must be ignored'
mkdir -p target
work=$(mktemp -d "$root/target/gesso-operational.XXXXXXXX")
artifact="target/operational-${work##*.}/claim.js"
export GESSO_QUALIFICATION_DIR="$work"
basket=
predecessor=
collection=not-dispatched
# An archive is a diagnostic copy, never the original custody subject.
# Preserve the primary exit status; archive failure on success is an error.
archive_on_exit() {
  local rc=$? tmp path
  trap - EXIT
  set +e
  printf '%s\n' "$rc" > "$work/launcher.exit"
  printf '%s\n' "$collection" > "$work/collection.status"
  if [[ $recovery == true ]]; then
    if bb -cp src "$(dirname -- "${BASH_SOURCE[0]}")/operational_summary.clj" "$work" \
        > "$work/summary.partial" 2> "$work/summary.stderr" &&
        [[ -s $work/summary.partial ]] && mv -- "$work/summary.partial" "$work/summary.txt"; then
      cat "$work/summary.txt"
    else
      printf 'Recovery summary failed. Retaining diagnostics in the archive.\n' >&2
      [[ $rc != 0 ]] || rc=1
      printf '%s\n' "$rc" > "$work/launcher.exit"
    fi
  fi
  local -a paths=("${work#"$root/"}")
  for path in "$artifact" "$artifact.gesso-artifact.edn" "$artifact.release-inputs.edn"; do
    if [[ ! -L ${artifact%/*} && -f $path && ! -L $path ]]; then paths+=("$path"); fi
  done
  if [[ -n $predecessor && $predecessor != "$basket" ]]; then paths+=("${predecessor#"$root/"}"); fi
  if [[ -n $basket ]]; then paths+=("${basket#"$root/"}"); fi
  tmp=$(mktemp "$work.archive.XXXXXXXX")
  if [[ -n $tmp ]] && tar --one-file-system -czf "$tmp" -C "$root" -- "${paths[@]}" && mv -T -- "$tmp" "$work.tar.gz"; then
    printf '\nHandover archive: %s.tar.gz\n' "$work"
  else
    printf '\nArchive creation failed; retain records at %s (and original basket).\n' "$work" >&2
    [[ $rc != 0 ]] || rc=1
  fi
  if [[ $recovery != true ]]; then
    printf 'Collection: %s. Keep the original basket and artifact; no custody or release decision issued.\n' "$collection"
  fi
  exit "$rc"
}
trap archive_on_exit EXIT

# Build once per qualification. Every attempt binds the same frozen plan.
prepare_plan() {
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
}

# Keep each run's binding, inventory, input observations and logs together.
prepare_attempt() {
  local dir=$1
  local -x GESSO_QUALIFICATION_DIR="$dir"
  bb assurance:bind-run "$work/plan.edn" > "$dir/run.edn"
  bb assurance:managed-inventory "$dir/run.edn" > "$dir/inventory.edn"
  clojure -M:dev:portable-rule-job -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire])) (println (wire/encode (inputs/observe! :node nil))) (shutdown-agents)' > "$dir/node-inputs.edn"
  clojure -M:dev:outbox-browser -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire]) (quote [gesso.live.browser.chromium :as chromium])) (println (wire/encode (inputs/observe! :browser (chromium/chromium-executable)))) (shutdown-agents)' > "$dir/browser-inputs.edn"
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
}

# Only a uniquely reported, manifest-matched basket may enter the archive.
match_basket() {
  local dir=$1 candidate
  local -a candidates
  mapfile -t candidates < <(sed -n 's/^SHARD RUN \(.*\) JOBS 18$/\1/p' "$dir/shard.log")
  if [[ ${#candidates[@]} == 1 ]]; then
    candidate=${candidates[0]}
    if [[ ${candidate%/*} == "$root/.ygg/runs" && ${candidate##*/} =~ ^run-[0-9]{8}-[0-9]{6}-[a-f0-9]{8}$ &&
          ! -L .ygg && ! -L .ygg/runs && -d $candidate && ! -L $candidate &&
          -f $candidate/jobs.edn && ! -L $candidate/jobs.edn ]] &&
        bb assurance:managed-manifest "$dir/run.edn" "$candidate/jobs.edn" > "$dir/manifest-check.edn" 2> "$dir/manifest-check.stderr"; then
      basket=$candidate
      printf '%s\n' "$basket" > "$dir/basket-path.txt"
    fi
  fi
  if [[ -z $basket ]]; then
    printf 'No unique matching managed basket; archive preparation and supervisor diagnostics only.\n' >&2
    if [[ $shard_status != 0 ]]; then exit "$shard_status"; else exit 1; fi
  fi
}

# Keep the supervisor outcome separate from the collection outcome. A
# retained failed run can still be collected without making it a success.
dispatch_attempt() {
  local dir=$1
  local -a statuses=(0 0)
  basket=
  collection=unresolved
  printf 'Dispatching the complete managed attempt. Do not clean the retained basket.\n'
  local -a command=(shard run --workers "$workers" --assurance-run "$dir/run.edn")
  if [[ $2 == interrupt ]]; then
    command=(bb "$(dirname -- "${BASH_SOURCE[0]}")/interrupt_operational.clj" "$dir" "$workers")
  fi
  "${command[@]}" 2>&1 |
    tee "$dir/shard.log" || statuses=("${PIPESTATUS[@]}")
  shard_status=${statuses[0]}
  printf '%s\n' "$shard_status" > "$dir/shard.exit"
  printf '\nRun binding: %s/run.edn\nShard exit: %s\n' "$dir" "$shard_status"
  [[ ${statuses[1]} == 0 ]] || fail 'could not capture Shard output'
  match_basket "$dir"
}

collect_attempt() {
  local dir=$1 matched=$2
  collection=refused
  if bb assurance:collect "$dir/run.edn" "$matched" > "$dir/attempt.partial.edn" 2> "$dir/collection.stderr"; then
    mv -- "$dir/attempt.partial.edn" "$dir/attempt.edn"
    collection=collected
  fi
}

collect_retained_attempt() {
  local dir=$1
  # RETAINED follows a complete report and retirement checks. It does
  # not establish independent custody, even when all jobs passed.
  if [[ $shard_status == 0 || $shard_status == 1 ]] &&
      grep -Fxq -- "SHARD RETAINED $basket managed assurance; clean explicitly after qualification" "$dir/shard.log"; then
    collect_attempt "$dir" "$basket"
  else
    collection=stop-not-established
  fi
  if [[ $collection != collected ]]; then
    printf 'Automatic collection not established; inspect and confirm worker termination before collecting:\n  bb assurance:collect %q %q > %q\n' "$dir/run.edn" "$basket" "$dir/attempt.edn" >&2
    if [[ $shard_status == 0 ]]; then return 1; fi
  fi
}

# Run while the exact checkout, release build, basket and mounts coexist.
# A diagnostic refusal must not rewrite Shard or collection outcomes.
observe_candidate() {
  local dir=$1
  printf 'Checking the retained candidate before handover.\n'
  if bb assurance:candidate "$dir/run.edn" "$dir/attempt.edn" > "$dir/candidate.partial" 2> "$dir/candidate.stderr" &&
      [[ -s $dir/candidate.partial ]]; then
    mv -- "$dir/candidate.partial" "$dir/candidate.edn"
    cat "$dir/candidate.edn"
  else
    printf 'Candidate check refused. Inspect %s/candidate.partial and candidate.stderr. Keep the original mounts.\n' "$dir" >&2
    return 1
  fi
}

prepare_plan
prepare_attempt "$work"
if [[ $recovery == true ]]; then
  dispatch_attempt "$work" interrupt
  collection=stop-not-established
  if [[ $shard_status == 143 && -s $work/interrupt-request.edn ]] &&
      grep -Fxq 'SHARD RUN INTERRUPTED; workspaces retained' "$work/shard.log"; then
    printf 'Interruption observed. Checking retained workspaces.\n'
    if [[ $(grep -Fc 'SHARD UNSAFE TO CLEAN:' "$work/shard.log") == 0 ]]; then
      if bb -cp src "$(dirname -- "${BASH_SOURCE[0]}")/recover_operational.clj" "$work" "$basket" "$workers" \
          2> "$work/recovery.stderr" &&
          [[ -s $work/recovery.status && $(<"$work/recovery.status") == adverse-preserved ]]; then
        collection=adverse-preserved
      else
        if [[ -s $work/recovery.status ]]; then collection=$(<"$work/recovery.status"); fi
        if [[ $collection == adverse-preserved ]]; then collection=recovery-failed; fi
        cat "$work/recovery.stderr" >&2
        printf 'Recovery stopped. Inspect the archive and Ygg status before proceeding.\n' >&2
      fi
    else
      printf 'Shard did not confirm safe retirement. Retain workspaces.\n' >&2
    fi
  else
    printf 'Controlled interruption unconfirmed. Retain the run for inspection.\n' >&2
  fi
  if [[ $collection != adverse-preserved ]]; then
    if [[ $shard_status == 0 ]]; then exit 1; fi
    exit "$shard_status"
  fi

  predecessor=$basket
  successor="$work/successor"
  checker="$(dirname -- "${BASH_SOURCE[0]}")/check_operational_successor.clj"
  collection=successor-preparation-failed
  mkdir -- "$successor"
  prepare_attempt "$successor"
  bb -cp src "$checker" "$work" "$predecessor"
  printf 'Dispatching fresh successor on the original plan and artifact.\n'
  dispatch_attempt "$successor" complete
  collect_retained_attempt "$successor"
  if [[ $shard_status != 0 ]]; then
    printf 'Successor failed. Keep its basket and workspaces for inspection.\n' >&2
    exit "$shard_status"
  fi
  collection=successor-verification-failed
  bb -cp src "$checker" "$work" "$predecessor" "$basket"
  collection=successor-passed
  observe_candidate "$successor"
else
  dispatch_attempt "$work" complete
  collect_retained_attempt "$work"
  if [[ $shard_status == 0 ]]; then observe_candidate "$work"; fi
fi
exit "$shard_status"
