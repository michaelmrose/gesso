"""Exercise the actual CI preparation script with controlled CLI exits."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).with_name('prepare_qualification_deps.sh').resolve()
RATE_LIMIT = ('Could not transfer artifact org.clojure:clojure:pom:1.12.5 '
              'from/to central (https://repo.maven.apache.org/maven2/): '
              'status code: 429, reason phrase: Too Many Requests (429)')


class PrepareQualificationDepsTest(unittest.TestCase):
    def run_script(self, outcomes, lane='-M:dev:outbox-browser', tee_failure=False):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bin_dir = root / 'bin'
            bin_dir.mkdir()
            cli = bin_dir / 'clojure'
            cli.write_text('''#!/usr/bin/env python3
import json, os, pathlib, sys
root = pathlib.Path(os.environ['FIXTURE'])
calls = root / 'calls'
index = len(calls.read_text().splitlines()) if calls.exists() else 0
with calls.open('a') as log:
    print(json.dumps(sys.argv[1:]), file=log)
code, message = json.loads(os.environ['OUTCOMES'])[index]
print(message)
sys.exit(code)
''')
            sleeper = bin_dir / 'sleep'
            sleeper.write_text('#!/bin/bash\necho "$1" >> "$FIXTURE/delays"\n')
            if tee_failure:
                tee = bin_dir / 'tee'
                tee.write_text('#!/bin/bash\ncat >/dev/null\nexit 9\n')
                tee.chmod(0o755)
            for executable in (cli, sleeper):
                executable.chmod(0o755)
            import json
            evidence = root / 'evidence'
            result = subprocess.run(['bash', str(SCRIPT), lane, str(evidence)],
                                    env={**os.environ, 'PATH': str(bin_dir) + os.pathsep + os.environ['PATH'],
                                         'FIXTURE': str(root), 'OUTCOMES': json.dumps(outcomes)},
                                    capture_output=True, text=True, timeout=10)
            calls = [json.loads(line) for line in (root / 'calls').read_text().splitlines()] if (root / 'calls').exists() else []
            delays = (root / 'delays').read_text().splitlines() if (root / 'delays').exists() else []
            logs = {p.name: p.read_text() for p in evidence.glob('*')}
            return result.returncode, calls, delays, logs

    def test_rate_limit_then_success(self):
        rc, calls, delays, logs = self.run_script([(1, RATE_LIMIT), (0, 'ready')])
        self.assertEqual(0, rc)
        self.assertEqual([['-P', '-M:dev:outbox-browser']] * 2, calls)
        self.assertEqual(['15'], delays)
        self.assertEqual('1\n', logs['prepare-dev-outbox-browser-1.exit'])
        self.assertEqual('0\n', logs['prepare-dev-outbox-browser-2.exit'])
        self.assertIn(RATE_LIMIT, logs['prepare-dev-outbox-browser-1.log'])

    def test_exhaustion_preserves_failure(self):
        rc, calls, delays, logs = self.run_script([(7, RATE_LIMIT)] * 4)
        self.assertEqual(7, rc)
        self.assertEqual(4, len(calls))
        self.assertEqual(['15', '30', '60'], delays)
        self.assertEqual('7\n', logs['prepare-dev-outbox-browser-4.exit'])

    def test_other_failures_are_not_retried(self):
        for message in ('invalid dependency', 'HTTP 429', RATE_LIMIT.replace('429', '404'),
                        RATE_LIMIT.replace('central', 'foreign')):
            with self.subTest(message=message):
                rc, calls, delays, _ = self.run_script([(3, message)])
                self.assertEqual((3, 1, []), (rc, len(calls), delays))

    def test_other_lanes_and_invalid_lane(self):
        for lane in ('-M:outbox-browser', '-M:dev:test'):
            rc, calls, delays, _ = self.run_script([(0, 'ready')], lane)
            self.assertEqual((0, [['-P', lane]], []), (rc, calls, delays))
        rc, calls, delays, _ = self.run_script([], '-M:build')
        self.assertEqual((2, [], []), (rc, calls, delays))

    def test_artifact_names_are_safe_and_distinct_across_lanes(self):
        seen = set()
        for lane, lane_id in (('-M:dev:outbox-browser', 'dev-outbox-browser'),
                              ('-M:outbox-browser', 'outbox-browser'),
                              ('-M:dev:test', 'dev-test')):
            rc, calls, delays, logs = self.run_script([(1, RATE_LIMIT), (0, 'ready')], lane)
            self.assertEqual((0, [['-P', lane]] * 2, ['15']), (rc, calls, delays))
            self.assertEqual({f'prepare-{lane_id}-{n}.{ext}'
                              for n in (1, 2) for ext in ('log', 'exit')}, set(logs))
            for name in logs:
                self.assertRegex(name, r'^[a-z0-9.-]+$')
                self.assertNotIn(name, seen)
                seen.add(name)
        self.assertEqual(12, len(seen))

    def test_logging_failure_is_fatal(self):
        rc, calls, delays, _ = self.run_script([(0, 'ready')], tee_failure=True)
        self.assertEqual((9, 1, []), (rc, len(calls), delays))


if __name__ == '__main__':
    unittest.main()
