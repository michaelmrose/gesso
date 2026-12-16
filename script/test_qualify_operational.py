"""Exercise launcher orchestration, not native qualification."""
import os
from pathlib import Path
import shutil
import subprocess
import tarfile
import tempfile
import unittest

SCRIPT = Path(__file__).with_name('qualify_operational.sh').resolve()
RUN = 'run-20261211-120000-deadbeef'
STUB = r'''#!/bin/bash
set -eu
name=${0##*/}
printf '%s %s\n' "$name" "$*" >> "$STUB_LOG"
case "$name" in
java) echo 'openjdk version "25.0.2"' >&2;;
clojure)
  if [[ ${CHANGED_INPUTS:-0} == 1 && $1 == -M && $GESSO_QUALIFICATION_DIR == */successor ]]; then
    exit 19
  fi
  if [[ ${FAIL_PHASE:-} == "$1" ]]; then exit 19; fi
  if [[ $1 == -M:dev ]]; then
    # The build path is the fourth argument: -M:dev -m namespace path.
    mkdir -p "${4%/*}"
    for suffix in '' .gesso-artifact.edn .release-inputs.edn; do echo fixture > "$4$suffix"; done
  fi
  echo '{}';;
bb)
  if [[ $1 == -cp && $3 == */check_operational_stop.clj ]]; then
    exec "$REAL_BB" -cp "${3%/*}/../src" "${@:3}"
  fi
  if [[ $1 == -cp && $3 == */operational_summary.clj ]]; then
    if [[ ${SUMMARY_FAIL:-0} == 1 ]]; then echo partial; exit 29; fi
    exec "$REAL_BB" -cp "${3%/*}/../src" "${@:3}"
  fi
  if [[ $1 == -cp && $3 == */recover_operational.clj ]]; then
    if [[ ${PRESERVED:-0} == 1 ]]; then
      echo "${EVIDENCE_STATUS:-adverse-preserved}" > "$4/recovery.status"
      echo '{:attempt-input {:supervisor-report {:jobs [{:status :ready} {:status :claimed-without-result}]}}}' > "$4/adverse-attempt.edn"
      exit "${RECOVERY_EXIT:-0}"
    fi
    exec "$REAL_BB" -cp "${3%/*}/../src" "${@:3}"
  fi
  if [[ $1 == -cp && $3 == */check_operational_successor.clj ]]; then
    if [[ $# == 5 ]]; then exit "${BINDING_EXIT:-0}"; else exit "${VERIFY_EXIT:-0}"; fi
  fi
  if [[ $1 == */interrupt_operational.clj ]]; then exec "$REAL_BB" "$@"; fi
  if [[ $1 == assurance:bind-run ]]; then echo '{:binding {:run-id "owned"}}'; exit; fi
  if [[ $1 == assurance:managed-manifest && ${FOREIGN:-0} == 0 ]]; then
    echo '{:status :inventory-matched :binding {:run-id "owned"} :inventory-sha256 "digest"}'
    exit
  fi
  if [[ ${FAIL_PHASE:-} == "$1" ]]; then exit 22; fi
  if [[ $1 == assurance:managed-manifest && ${FOREIGN:-0} == 1 ]]; then exit 20; fi
  if [[ $1 == assurance:collect && ${COLLECT_FAIL:-0} == 1 ]]; then echo partial; exit 21; fi
  if [[ $1 == assurance:collect && $2 == */successor/run.edn && ${SHARD_EXIT:-0} == 1 ]]; then
    echo '{:attempt-input {:supervisor-report {:jobs [{:id "claim-job-aleph" :status :failed :log "private-log"}]}} :execution-summary {:combined-selected {:status :blocked}}}'
    exit
  fi
  echo '{}';;
ygg)
  if [[ $1 == status && $2 == --edn ]]; then
    case ${YGG_STATE:-idle} in
      ready) echo "{:version 1 :status :ready :source-path \"$PWD\" :run-id \"20261211-115959-cafebabe\" :clones [{}]}";;
      error) echo "cannot inspect ZFS" >&2; exit 2;;
      foreign) echo '{:version 1 :status :idle :source-path "/elsewhere" :source-dataset "tank/test" :clones []}';;
      malformed) echo '{:status :idle} {}';;
      idle) echo "{:version 1 :status :idle :source-path \"$PWD\" :source-dataset \"tank/test\" :clones []}";;
    esac
    exit
  fi
  if [[ $1 == help && ${OLD_YGG:-0} == 0 ]]; then echo 'ygg clean [--expect-status EDN]'; fi;;
shard)
  mode=${SHARD_MODE:-complete}
  if [[ $1 == report ]]; then
    digest=digest
    [[ $mode != changed ]] || digest=wrong
    echo "{:format :shard/report :inventory-sha256 \"$digest\" :overall :incomplete :total 18 :jobs ["
    echo '{:id "selected" :status :claimed-without-result'
    if [[ $mode != prepared ]]; then
      echo ':start-evidence {:worker-id "worker" :started-at "2026-12-11T12:00:01Z"}'
    fi
    echo '}'
    for i in {1..17}; do echo '{:status :ready}'; done
    echo ']}'
    exit 1
  fi
  basket="$PWD/.ygg/runs/run-20261211-120000-deadbeef"
  if [[ ${5:-} == */successor/run.edn ]]; then
    basket="$PWD/.ygg/runs/run-20261211-120500-cafefeed"
    MONITOR=no
  fi
  if [[ $mode == no-basket ]]; then exit "${SHARD_EXIT:-1}"; fi
  mkdir -p "$basket/results"
  echo '{}' > "$basket/jobs.edn"
  echo '{}' > "$basket/source.edn"
  echo '{}' > "$basket/results/job.edn"
  if [[ $mode == symlink ]]; then
    mv "$basket" "$basket-other"
    ln -s "$basket-other" "$basket"
  fi
  echo "SHARD RUN $basket JOBS 18"
  if [[ $mode == ambiguous ]]; then echo "SHARD RUN $PWD/.ygg/runs/run-20261211-120001-feedbeef JOBS 18"; fi
  if [[ ${MONITOR:-} == yes ]]; then
    retire() {
      echo "TERM $$" >> "$STUB_LOG"
      echo "SHARD RUN INTERRUPTED; workspaces retained"
      if [[ $mode == unsafe ]]; then echo "SHARD UNSAFE TO CLEAN: missing retirement" >&2; fi
      if [[ $mode == late-foreign ]]; then echo "SHARD RUN $PWD/.ygg/runs/run-20261211-120001-feedbeef JOBS 18"; fi
      exit 143
    }
    trap retire TERM
    echo "PID $$" >> "$STUB_LOG"
    mkdir -p "$basket/logs" "$basket/claims/selected"
    if [[ $mode != no-session ]]; then
      echo '{:format :shard/job-session :version 1 :pid 1}' > "$basket/claims/selected/session.edn"
    fi
    if [[ $mode == delayed ]]; then
      sleep 0.8
      echo output-started >> "$STUB_LOG"
    fi
    if [[ $mode != silent ]]; then echo running > "$basket/logs/selected.log"; fi
    if [[ $mode == finished ]]; then echo '{}' > "$basket/results/selected.edn"; fi
    for i in {1..25}; do sleep 0.05; done
  fi
  if [[ $mode == foreign-retained ]]; then basket="$basket-other"; fi
  if [[ $mode != interrupted ]]; then echo "SHARD RETAINED $basket managed assurance; clean explicitly after qualification"; fi
  exit "${SHARD_EXIT:-0}";;
esac
'''


class QualifyOperationalTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        self.repo = base / 'repo with spaces'
        self.repo.mkdir()
        bin_dir = base / 'bin'
        bin_dir.mkdir()
        subprocess.run(['git', 'init', '-q', str(self.repo)], check=True)
        (self.repo / '.gitignore').write_text('/target\n/.ygg/\n')
        subprocess.run(['git', '-C', str(self.repo), 'add', '.gitignore'], check=True)
        subprocess.run(['git', '-C', str(self.repo), '-c', 'user.name=test',
                        '-c', 'user.email=test@example.test', 'commit',
                        '-qm', 'fixture'], check=True)
        self.log = base / 'log'
        self.env = dict(os.environ, PATH=str(bin_dir) + os.pathsep + os.environ['PATH'],
                        STUB_LOG=str(self.log), REAL_BB=shutil.which('bb'))
        for name in ('java', 'clojure', 'bb', 'shard', 'ygg', 'zfs'):
            path = bin_dir / name
            path.write_text(STUB)
            path.chmod(0o755)
        self.basket = self.repo / '.ygg' / 'runs' / RUN

    def launch(self, *args, answer='y\n', **env):
        return subprocess.run(['bash', str(SCRIPT), *args], cwd=self.repo,
                              input=answer, text=True, capture_output=True,
                              env=dict(self.env, **env), timeout=15)

    def calls(self):
        return self.log.read_text().splitlines() if self.log.exists() else []

    def assert_not_dispatched(self):
        self.assertFalse(any(x.startswith('shard ') for x in self.calls()))

    def assert_not_collected(self):
        self.assertFalse(any(x.startswith('bb assurance:collect ') for x in self.calls()))

    def archive(self, result, expected, *, basket, attempt):
        files = list((self.repo / 'target').glob('gesso-operational.*.tar.gz'))
        self.assertEqual(len(files), 1, result.stdout + result.stderr)
        path = files[0]
        self.assertIn(f'Handover archive: {path}', result.stdout)
        work = path.with_suffix('').with_suffix('')
        self.assertEqual((work / 'collection.status').read_text().strip(), expected)
        self.assertEqual((work / 'attempt.edn').is_file(), attempt)
        with tarfile.open(path) as archive:
            names = set(archive.getnames())
            prefix = str(work.relative_to(self.repo))
            self.assertIn(prefix + '/request.edn', names)
            self.assertIn(prefix + '/launcher.exit', names)
            if 'Operational recovery |' in result.stdout:
                summary = (work / 'summary.txt').read_text()
                self.assertIn(summary, result.stdout)
                self.assertEqual(archive.extractfile(prefix + '/summary.txt').read().decode(), summary)
                self.assertIn('No custody, admission or release decision issued.', summary)
            else:
                self.assertNotIn(prefix + '/summary.txt', names)
            self.assertEqual(prefix + '/attempt.edn' in names, attempt)
            self.assertEqual(f'.ygg/runs/{RUN}/results/job.edn' in names, basket)
            self.assertFalse(any('workers/' in n for n in names))
            self.assertFalse(any(n.startswith('.ygg/runs/run-20261211-115959-') for n in names))
        self.assertEqual(path.stat().st_mode & 0o777, 0o600)
        if basket:
            self.assertTrue((self.basket / 'results/job.edn').is_file())
        return work, names

    def test_dispatch(self):
        # A historical and a latest pointer must never be substituted for
        # the basket emitted by this invocation.
        runs = self.basket.parent
        old = runs / 'run-20261211-115959-cafebabe'
        old.mkdir(parents=True)
        (runs / 'latest').symlink_to(old, target_is_directory=True)
        result = self.launch('-n', '8')
        self.assertEqual(result.returncode, 0, result.stderr)
        work, names = self.archive(result, 'collected', basket=True, attempt=True)
        self.assertIn(f'shard run --workers 8 --assurance-run {work}/run.edn', self.calls())
        self.assertIn(f'bb assurance:collect {work}/run.edn {self.basket}', self.calls())
        self.assertIn(f'bb assurance:managed-manifest {work}/run.edn {self.basket}/jobs.edn', self.calls())
        self.assertIn(':operational-job/claim-recovery', (work / 'request.edn').read_text())
        self.assertIn(f'target/operational-{work.name.split(".")[-1]}/claim.js.release-inputs.edn', names)
        self.assertFalse(any(x.startswith('ygg clean') for x in self.calls()))

    def test_single_attempt_uses_one_plan_and_binding(self):
        result = self.launch()
        self.assertEqual(result.returncode, 0, result.stderr)
        work, _ = self.archive(result, 'collected', basket=True, attempt=True)
        self.assertEqual([line for line in self.calls() if line.startswith(('bb ', 'shard '))], [
            f'bb -cp src {SCRIPT.parent}/check_operational_stop.clj --require-idle',
            f'bb assurance:plan {work}/request.edn',
            f'bb assurance:bind-run {work}/plan.edn',
            f'bb assurance:managed-inventory {work}/run.edn',
            f'shard run --workers 6 --assurance-run {work}/run.edn',
            f'bb assurance:managed-manifest {work}/run.edn {self.basket}/jobs.edn',
            f'bb assurance:collect {work}/run.edn {self.basket}',
            f'bb assurance:candidate {work}/run.edn {work}/attempt.edn',
        ])
        self.assertEqual(sum(line.startswith('clojure -M:dev -m ') for line in self.calls()), 1)

    def test_candidate_failure_preserves_collection_and_mounts(self):
        result = self.launch(FAIL_PHASE='assurance:candidate')
        self.assertEqual(result.returncode, 1)
        work, names = self.archive(result, 'collected', basket=True, attempt=True)
        self.assertIn('Candidate check refused', result.stderr)
        self.assertIn(str(work.relative_to(self.repo) / 'candidate.stderr'), names)
        self.assertFalse((work / 'candidate.edn').exists())
        self.assertFalse(any(x.startswith('ygg clean') for x in self.calls()))

    def test_inventory_failure_stops_before_dispatch(self):
        result = self.launch(FAIL_PHASE='assurance:managed-inventory')
        self.assertEqual(result.returncode, 22)
        self.archive(result, 'not-dispatched', basket=False, attempt=False)
        self.assert_not_dispatched()

    def test_retirement_must_match_this_basket(self):
        result = self.launch(SHARD_MODE='foreign-retained')
        self.assertEqual(result.returncode, 1)
        work, _ = self.archive(result, 'stop-not-established', basket=True, attempt=False)
        self.assertEqual((work / 'shard.exit').read_text().strip(), '0')
        self.assertEqual((work / 'launcher.exit').read_text().strip(), '1')
        self.assert_not_collected()

    def test_failed_log_capture_prevents_collection(self):
        tee = self.log.parent / 'bin' / 'tee'
        tee.write_text('#!/bin/bash\ncat > "$1"\nexit 17\n')
        tee.chmod(0o755)
        result = self.launch()
        self.assertEqual(result.returncode, 1)
        self.assertIn('could not capture Shard output', result.stderr)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assert_not_collected()

    def test_failed_jobs_collected(self):
        result = self.launch(SHARD_EXIT='1')
        self.assertEqual(result.returncode, 1)
        self.archive(result, 'collected', basket=True, attempt=True)

    def test_interrupted_not_collected(self):
        result = self.launch(SHARD_EXIT='23', SHARD_MODE='interrupted')
        self.assertEqual(result.returncode, 23)
        self.archive(result, 'stop-not-established', basket=True, attempt=False)
        self.assert_not_collected()

    def test_collection_failure(self):
        result = self.launch(COLLECT_FAIL='1')
        self.assertEqual(result.returncode, 1)
        self.archive(result, 'refused', basket=True, attempt=False)

    def test_foreign_manifest(self):
        result = self.launch(FOREIGN='1')
        self.assertEqual(result.returncode, 1)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assert_not_collected()

    def test_ambiguous_baskets(self):
        result = self.launch(SHARD_MODE='ambiguous')
        self.assertEqual(result.returncode, 1)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assert_not_collected()

    def test_symlink_basket(self):
        result = self.launch(SHARD_MODE='symlink')
        self.assertEqual(result.returncode, 1)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assert_not_collected()

    def test_no_basket(self):
        result = self.launch(SHARD_MODE='no-basket', SHARD_EXIT='7')
        self.assertEqual(result.returncode, 7)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assert_not_collected()

    def test_refusal(self):
        self.assertEqual(self.launch(answer='n\n').returncode, 1)
        self.assertFalse(any(x.startswith(('shard ', 'clojure ', 'bb '))
                             for x in self.calls()))

    def test_retained_clones_block_both_modes_before_build(self):
        for args in [(), ('--recovery',)]:
            with self.subTest(args=args):
                result = self.launch(*args, YGG_STATE='ready')
                self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
                self.assertIn('run-20261211-115959-cafebabe', result.stderr)
                self.assertIn('ygg status --edn', result.stderr)
                self.assertFalse((self.repo / 'target').exists())
        self.assert_not_dispatched()
        self.assertFalse(any(c.startswith(('clojure ', 'bb assurance:', 'ygg clean', 'ygg reset'))
                             for c in self.calls()))

    def test_unknown_or_foreign_workspace_blocks_preparation(self):
        for state in ['error', 'foreign', 'malformed']:
            with self.subTest(state=state):
                result = self.launch('--recovery', YGG_STATE=state)
                self.assertEqual(result.returncode, 2)
                self.assertIn('ygg status --edn', result.stderr)
                self.assertFalse((self.repo / 'target').exists())
        self.assert_not_dispatched()

    def test_workspace_race_still_preserves_shard_refusal(self):
        result = self.recovery('no-basket', SHARD_EXIT='2')
        self.assertEqual(result.returncode, 2)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assertIn('Inspect shard.log', result.stdout)
        self.assertNotIn('recovery.stderr', result.stdout)
        self.assert_not_collected()

    def test_build_failure(self):
        result = self.launch(FAIL_PHASE='-M:dev')
        self.assertEqual(result.returncode, 19)
        self.archive(result, 'not-dispatched', basket=False, attempt=False)
        self.assert_not_dispatched()

    def test_basis_failure(self):
        result = self.launch(FAIL_PHASE='-M')
        self.assertEqual(result.returncode, 19)
        self.archive(result, 'not-dispatched', basket=False, attempt=False)
        self.assert_not_dispatched()

    def test_dirty(self):
        (self.repo / 'dirty').write_text('x')
        self.assertEqual(self.launch().returncode, 1)
        self.assert_not_dispatched()

    def recovery(self, mode, **env):
        real_bb = shutil.which('bb')
        self.assertIsNotNone(real_bb, 'Recovery tests require Babashka on PATH')
        return self.launch('-n', '2', '--recovery', REAL_BB=real_bb,
                           SHARD_MODE=mode, MONITOR='yes', **env)

    def test_recovery_requires_guard_before_preparation(self):
        result = self.recovery('complete', OLD_YGG='1')
        self.assertEqual(result.returncode, 1)
        self.assertIn('--expect-status', result.stderr)
        self.assert_not_dispatched()
        self.assertFalse((self.repo / 'target').exists())

    def test_controlled_interruption(self):
        result = self.recovery('delayed')
        self.assertEqual(result.returncode, 143, result.stdout + result.stderr)
        calls = self.calls()
        pid, = [line.split()[1] for line in calls if line.startswith('PID ')]
        self.assertLess(calls.index('output-started'), calls.index(f'TERM {pid}'))
        self.assertIn('Interruption observed', result.stdout)
        work, _ = self.archive(result, 'stop-not-established', basket=True, attempt=False)
        self.assertIn(f'shard run --workers 2 --assurance-run {work}/run.edn', calls)
        self.assertIn('Wrong recovery basket or binding', (work / 'recovery.stderr').read_text())
        self.assertFalse((work / 'stop-check.edn').exists())
        self.assertIn(':job "selected"', (work / 'interrupt-request.edn').read_text())
        self.assertEqual((work / 'shard.exit').read_text().strip(), '143')
        self.assert_not_collected()
        self.assertFalse(any(line.startswith('ygg clean') for line in calls))

    def test_candidate_refusal_preserves_successor_result(self):
        result = self.recovery('complete', PRESERVED='1', FAIL_PHASE='assurance:candidate')
        self.assertEqual(result.returncode, 1)
        work, names = self.archive(result, 'successor-passed', basket=True, attempt=False)
        self.assertIn('Inspect successor/candidate.partial and successor/candidate.stderr', result.stdout)
        self.assertIn(str(work.relative_to(self.repo) / 'successor/candidate.partial'), names)
        self.assertEqual((work / 'successor/shard.exit').read_text().strip(), '0')

    def test_successor_uses_original_plan_and_keeps_both_baskets(self):
        result = self.recovery('complete', PRESERVED='1')
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        work, names = self.archive(result, 'successor-passed', basket=True, attempt=False)
        self.assertIn('Operational recovery | successor passed | exit 0', result.stdout)
        self.assertIn('evidence matched after cleanup', result.stdout)
        self.assertIn('Predecessor | Shard exit 143', result.stdout)
        self.assertIn('Successor | Shard exit 0', result.stdout)
        self.assertIn('basket run-20261211-120000-deadbeef', result.stdout)
        self.assertIn('basket run-20261211-120500-cafefeed', result.stdout)
        successor = work / 'successor'
        calls = self.calls()
        self.assertEqual([c for c in calls if c.startswith('bb assurance:candidate ')],
                         [f'bb assurance:candidate {successor}/run.edn {successor}/attempt.edn'])
        self.assertIn(str(successor.relative_to(self.repo) / 'candidate.edn'), names)
        self.assertEqual(calls.count(f'bb assurance:bind-run {work}/plan.edn'), 2)
        self.assertEqual(sum(c.startswith('clojure -M:dev -m ') for c in calls), 1)
        for alias in ('-M:dev:portable-rule-job', '-M:dev:outbox-browser', '-M'):
            self.assertEqual(sum(c.startswith(f'clojure {alias} -e ') for c in calls), 2)
        self.assertEqual([c for c in calls if c.startswith('shard run ')], [
            f'shard run --workers 2 --assurance-run {work}/run.edn',
            f'shard run --workers 2 --assurance-run {successor}/run.edn'])
        self.assertEqual(sum(c.startswith('TERM ') for c in calls), 1)
        self.assertIn('.ygg/runs/run-20261211-120500-cafefeed/results/job.edn', names)
        self.assertIn(str(successor.relative_to(self.repo) / 'attempt.edn'), names)
        self.assertEqual((work / 'shard.exit').read_text().strip(), '143')
        self.assertEqual((successor / 'shard.exit').read_text().strip(), '0')
        self.assertFalse(any(c.startswith('ygg clean') for c in calls))

    def test_unsafe_retirement_vetoes_recovery(self):
        result = self.recovery('unsafe', PRESERVED='1')
        self.assertEqual(result.returncode, 143)
        self.archive(result, 'stop-not-established', basket=True, attempt=False)
        self.assertFalse(any('recover_operational.clj' in c for c in self.calls()))
        self.assert_not_collected()

    def test_foreign_basket_reported_during_shutdown(self):
        result = self.recovery('late-foreign', PRESERVED='1')
        self.assertEqual(result.returncode, 143)
        self.archive(result, 'unresolved', basket=False, attempt=False)
        self.assertFalse(any('recover_operational.clj' in c for c in self.calls()))
        self.assert_not_collected()

    def test_changed_compiler_inputs_prevent_successor(self):
        result = self.recovery('complete', PRESERVED='1', CHANGED_INPUTS='1')
        self.assertEqual(result.returncode, 19)
        self.assertEqual(sum(c.startswith('shard run ') for c in self.calls()), 1)
        self.archive(result, 'successor-preparation-failed', basket=True, attempt=False)

    def test_successor_collect_refusal_overrides_zero_exit(self):
        result = self.recovery('complete', PRESERVED='1', COLLECT_FAIL='1')
        self.assertEqual(result.returncode, 1)
        work, _ = self.archive(result, 'refused', basket=True, attempt=False)
        self.assertFalse((work / 'successor/attempt.edn').exists())
        self.assertNotIn('successor passed', result.stdout)

    def test_changed_binding_prevents_successor_dispatch(self):
        result = self.recovery('complete', PRESERVED='1', BINDING_EXIT='16')
        self.assertEqual(result.returncode, 16)
        self.assertEqual(sum(c.startswith('shard run ') for c in self.calls()), 1)
        self.archive(result, 'successor-preparation-failed', basket=True, attempt=False)

    def test_failed_recovery_cannot_authorize_successor_by_marker(self):
        result = self.recovery('complete', PRESERVED='1', RECOVERY_EXIT='17')
        self.assertEqual(result.returncode, 143)
        self.assertEqual(sum(c.startswith('shard run ') for c in self.calls()), 1)
        self.archive(result, 'recovery-failed', basket=True, attempt=False)

    def test_failed_successor_stays_failed_after_collection(self):
        result = self.recovery('complete', PRESERVED='1', SHARD_EXIT='1')
        self.assertEqual(result.returncode, 1)
        work, _ = self.archive(result, 'collected', basket=True, attempt=False)
        self.assertTrue((work / 'successor/attempt.edn').exists())
        self.assertIn('Operational recovery | successor failed | exit 1 | stage collected', result.stdout)
        self.assertNotIn('successor passed', result.stdout)
        self.assertIn('Successor | Shard exit 1 | 1 failed', result.stdout)
        self.assertIn('Unsuccessful jobs claim-job-aleph', result.stdout)
        self.assertIn('Combined checks blocked', result.stdout)
        self.assertNotIn('private-log', result.stdout)

    def test_summary_reports_mismatch_without_a_successor(self):
        result = self.recovery('complete', PRESERVED='1', EVIDENCE_STATUS='evidence-mismatch',
                               RECOVERY_EXIT='1')
        self.assertEqual(result.returncode, 143)
        self.archive(result, 'evidence-mismatch', basket=True, attempt=False)
        self.assertIn('1 claimed-without-result, 1 ready', result.stdout)
        self.assertIn('MISMATCH after cleanup', result.stdout)
        self.assertIn('Successor | not started', result.stdout)
        self.assertIn('Inspect adverse-attempt.edn and adverse-recollected.edn', result.stdout)

    def test_summary_failure_preserves_archive(self):
        result = self.recovery('complete', PRESERVED='1', SUMMARY_FAIL='1')
        self.assertEqual(result.returncode, 1)
        self.assertIn('Recovery summary failed', result.stderr)
        work, names = self.archive(result, 'successor-passed', basket=True, attempt=False)
        self.assertEqual((work / 'launcher.exit').read_text().strip(), '1')
        self.assertTrue((work / 'successor/attempt.edn').exists())

    def test_summary_failure_preserves_original_failure(self):
        result = self.recovery('complete', SUMMARY_FAIL='1')
        self.assertEqual(result.returncode, 143)
        self.archive(result, 'stop-not-established', basket=True, attempt=False)

    def test_successor_verification_failure_overrides_pass(self):
        result = self.recovery('complete', PRESERVED='1', VERIFY_EXIT='18')
        self.assertEqual(result.returncode, 18)
        self.archive(result, 'successor-verification-failed', basket=True, attempt=False)

    def assert_uninterrupted(self, mode, **env):
        result = self.recovery(mode, **env)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertFalse(any(line.startswith('TERM ') for line in self.calls()))
        self.assert_not_collected()
        work, = (self.repo / 'target').glob('gesso-operational.????????')
        self.assertEqual((work / 'shard.exit').read_text().strip(), '0')
        self.assertFalse((work / 'interrupt-request.edn').exists())

    def test_preparation_alone_cannot_trigger_interruption(self):
        self.assert_uninterrupted('prepared')

    def test_start_without_output_cannot_trigger_interruption(self):
        self.assert_uninterrupted('silent')

    def test_missing_session_cannot_trigger_interruption(self):
        self.assert_uninterrupted('no-session')

    def test_foreign_run_cannot_trigger_interruption(self):
        self.assert_uninterrupted('complete', FOREIGN='1')

    def test_changed_report_cannot_trigger_interruption(self):
        self.assert_uninterrupted('changed')

    def test_completed_job_cannot_trigger_interruption(self):
        self.assert_uninterrupted('finished')

    def test_ambiguous_run_cannot_trigger_interruption(self):
        self.assert_uninterrupted('ambiguous')

    def test_recovery_options(self):
        for args in [('--recovery', '--recovery'), ('-n', '2', '-n', '3'),
                     ('--recovery', '-n'), ('--recovery', '-n', '0')]:
            self.assertEqual(self.launch(*args).returncode, 2)
        self.assertEqual(self.launch('--recovery', '-n', '3', answer='n\n').returncode, 1)
        self.assert_not_dispatched()

    def test_invalid_workers(self):
        for n in ('0', '257', '-1', 'abc'):
            self.assertEqual(self.launch('-n', n).returncode, 2)
        self.assert_not_dispatched()


if __name__ == '__main__':
    unittest.main(verbosity=2)
