"""Exercise the launcher with controlled exits, not native qualification."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).with_name('qualify_operational.sh').resolve()
STUB = '''#!/bin/bash
set -eu
name=${0##*/}
printf '%s %s\\n' "$name" "$*" >> "$STUB_LOG"
case "$name" in
java) echo 'openjdk version "25.0.2"' >&2;;
mktemp) mkdir "$STUB_WORK"; echo "$STUB_WORK";;
clojure) if [[ ${FAIL_PHASE:-} == "$1" ]]; then exit 19; fi; echo '{}';;
bb) echo '{}';;
shard) exit "${SHARD_EXIT:-0}";;
esac
'''


class QualifyOperationalTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        self.repo = base / 'repo'
        self.repo.mkdir()
        bin_dir = base / 'bin'
        bin_dir.mkdir()
        subprocess.run(['git', 'init', '-q', str(self.repo)], check=True)
        subprocess.run(['git', '-C', str(self.repo), '-c', 'user.name=test',
                        '-c', 'user.email=test@example.test', 'commit',
                        '--allow-empty', '-qm', 'fixture'], check=True)
        self.log = base / 'log'
        self.work = base / 'gesso-operational.fixture'
        self.env = dict(os.environ, PATH=str(bin_dir) + os.pathsep + os.environ['PATH'],
                        STUB_LOG=str(self.log), STUB_WORK=str(self.work))
        for name in ('java', 'clojure', 'bb', 'shard', 'ygg', 'zfs', 'mktemp'):
            path = bin_dir / name
            path.write_text(STUB)
            path.chmod(0o755)

    def launch(self, *args, answer='y\n', **env):
        return subprocess.run(['bash', str(SCRIPT), *args], cwd=self.repo,
                              input=answer, text=True, capture_output=True,
                              env=dict(self.env, **env), timeout=10)

    def calls(self):
        return self.log.read_text().splitlines() if self.log.exists() else []

    def assert_not_dispatched(self):
        self.assertFalse(any(x.startswith('shard ') for x in self.calls()))

    def test_dispatch(self):
        result = self.launch('-n', '8')
        self.assertEqual(result.returncode, 0, result.stderr)
        calls = self.calls()
        self.assertEqual(sum(x.startswith('shard run ') for x in calls), 1)
        self.assertIn(f'shard run --workers 8 --assurance-run {self.work}/run.edn', calls)
        self.assertIn('bb assurance:collect', result.stdout)
        self.assertIn(':operational-job/claim-recovery',
                      (self.work / 'request.edn').read_text())
        self.assertFalse(any(x.startswith('ygg clean') for x in calls))

    def test_refusal(self):
        self.assertEqual(self.launch(answer='n\n').returncode, 1)
        self.assertFalse(any(x.startswith(('shard ', 'clojure ', 'bb '))
                             for x in self.calls()))

    def test_build_failure(self):
        self.assertEqual(self.launch(FAIL_PHASE='-M:dev').returncode, 19)
        self.assert_not_dispatched()

    def test_basis_failure(self):
        self.assertEqual(self.launch(FAIL_PHASE='-M').returncode, 19)
        self.assert_not_dispatched()

    def test_shard_failure(self):
        result = self.launch(SHARD_EXIT='23')
        self.assertEqual(result.returncode, 23)
        self.assertIn('bb assurance:collect', result.stdout)
        self.assertTrue((self.work / 'run.edn').exists())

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
