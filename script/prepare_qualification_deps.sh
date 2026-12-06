#!/usr/bin/env bash
# Retry dependency preparation only. Never retry a compiler or acceptance test.
set -euo pipefail
if [[ $# != 2 ]]; then
  echo 'Usage: prepare_qualification_deps.sh -M:ALIASES evidence-directory' >&2
  exit 2
fi
lane=$1
dir=$2
case "$lane" in
  -M:dev:outbox-browser|-M:outbox-browser|-M:dev:test) ;;
  *) echo "Unsupported qualification lane: $lane" >&2; exit 2 ;;
esac
mkdir -p "$dir"
# Distinct logs for each lane and attempt, retained with the qualification.
stem="$dir/prepare-${lane#-M:}"
for attempt in 1 2 3 4; do
  log="$stem-$attempt.log"
  test ! -e "$log"
  set +e
  clojure -P "$lane" 2>&1 | tee "$log"
  statuses=("${PIPESTATUS[@]}")
  set -e
  printf '%s\n' "${statuses[0]}" > "$stem-$attempt.exit"
  if [[ ${statuses[1]} != 0 ]]; then exit "${statuses[1]}"; fi
  if [[ ${statuses[0]} == 0 ]]; then exit 0; fi
  if [[ $attempt == 4 ]] || ! grep -Eq 'Could not transfer artifact .* from/to central \(https://repo\.maven\.apache\.org/maven2/\): status code: 429([, ]|$)' "$log"; then
    exit "${statuses[0]}"
  fi
  delay=$((15 * (1 << (attempt - 1))))
  echo "Maven Central rate limited $lane; retrying preparation in ${delay}s." >&2
  sleep "$delay"
done
