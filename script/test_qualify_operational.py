"""Exercise launcher orchestration, not native qualification."""
import os
from pathlib import Path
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
  if [[ ${FAIL_PHASE:-} == "$1" ]]; then exit 19; fi
  if [[ $1 == -M:dev ]]; then
    # The build path is the fourth argument: -M:dev -m namespace path.
    mkdir -p "${4%/*}"
    for suffix in '' .gesso-artifact.edn .release-inputs.edn; do echo fixture > "$4$suffix"; done
  fi
  echo '{}';;
bb)
  if [[ ${FAIL_PHASE:-} == "$1" ]]; then exit 22; fi
  if [[ $1 == assurance:managed-manifest && ${FOREIGN:-0} == 1 ]]; then exit 20; fi
  if [[ $1 == assurance:collect && ${COLLECT_FAIL:-0} == 1 ]]; then echo partial; exit 21; fi
  echo '{}';;
shard)
  mode=${SHARD_MODE:-complete}
  basket="$PWD/.ygg/runs/run-20261211-120000-deadbeef"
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
                        STUB_LOG=str(self.log))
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
            f'bb assurance:plan {work}/request.edn',
            f'bb assurance:bind-run {work}/plan.edn',
            f'bb assurance:managed-inventory {work}/run.edn',
            f'shard run --workers 6 --assurance-run {work}/run.edn',
            f'bb assurance:managed-manifest {work}/run.edn {self.basket}/jobs.edn',
            f'bb assurance:collect {work}/run.edn {self.basket}',
        ])
        self.assertEqual(sum(line.startswith('clojure -M:dev -m ') for line in self.calls()), 1)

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

    def test_invalid_workers(self):
        for n in ('0', '257', '-1', 'abc'):
            self.assertEqual(self.launch('-n', n).returncode, 2)
        self.assert_not_dispatched()


if __name__ == '__main__':
    unittest.main(verbosity=2)
