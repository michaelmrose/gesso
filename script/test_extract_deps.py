"""Exercise actual Babashka exporter with a controlled CLI, not Maven resolution."""
import json
import os
import pathlib
import shutil
import subprocess
import tarfile
import tempfile
import unittest

SCRIPT = pathlib.Path(__file__).with_name('extract_deps.clj').resolve()
ALIASES = ['', ':test', ':test:formal', ':typed', ':aleph-integration',
           ':outbox-browser', ':dev:outbox-browser', ':dev:portable-rule-job',
           ':dev', ':gesso-cljs-test', ':dev:test', ':typed:ansatz']


class ExtractDepsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        self.repo = self.root / 'project'
        self.repo.mkdir()
        shutil.copy(SCRIPT.parent.parent / 'deps.edn', self.repo / 'deps.edn')
        self.output = self.root / 'bundle.tgz'
        self.cli = self.root / 'fake-clojure'
        self.cli.write_text('''#!/usr/bin/env python3
import json, os, pathlib, sys
root = pathlib.Path(__file__).parent
args = sys.argv[1:]
if args == ['-Sdescribe']:
    print('{}')
    sys.exit(0)
assert args[0] == '-Spath', args
with (root / 'calls.jsonl').open('a') as log:
    print(json.dumps(args), file=log)
alias = next((arg[2:] for arg in args if arg.startswith('-A')), '')
common = str(root / 'common.jar')
other = str(root / 'other.jar')
if alias == ':test:formal' and os.getenv('MISSING_ENTRY'):
    other = str(root / 'missing.jar')
paths = ['src', common, other] if alias != ':typed' else ['src', other, common]
print(os.pathsep.join(paths))
''')
        self.cli.chmod(0o755)
        (self.root / 'common.jar').write_bytes(b'common')
        (self.root / 'other.jar').write_bytes(b'other')

    def run_export(self, *args, missing=False):
        return subprocess.run(['bb', str(SCRIPT), '--clojure', str(self.cli),
                               '--output', str(self.output), *args], cwd=self.repo,
                              env={**os.environ, 'MISSING_ENTRY': '1' if missing else ''},
                              capture_output=True, text=True, timeout=60)

    def test_independent_lanes_share_storage_not_classpath_order(self):
        result = self.run_export('--selected-lanes')
        self.assertEqual(0, result.returncode, result.stderr)
        calls = [json.loads(line) for line in (self.root / 'calls.jsonl').read_text().splitlines()]
        self.assertEqual(ALIASES, [next((a[2:] for a in c if a.startswith('-A')), '') for c in calls])
        with tarfile.open(self.output) as archive:
            read = lambda name: archive.extractfile('./metadata/' + name).read().decode()
            self.assertIn(':gesso.dependency-lanes/v1', read('lanes.edn'))
            base = read('lanes/base/relocated-classpath.txt').strip().split(os.pathsep)
            typed = read('lanes/typed/relocated-classpath.txt').strip().split(os.pathsep)
            self.assertEqual(['src', 'deps/1/common.jar', 'deps/2/other.jar'], base)
            self.assertEqual([base[0], base[2], base[1]], typed)
            self.assertEqual(2, sum(m.isfile() and m.name.startswith('./deps/') for m in archive))
            framework = calls[ALIASES.index(':gesso-cljs-test')]
            self.assertEqual(['-Spath', '-Sdeps'], framework[:2])
            self.assertEqual(framework[2], read('lanes/framework-browser/sdeps.edn').strip())
            self.assertNotIn(':main-opts', framework[2])
            self.assertIn('target/gesso-test/generated-src', framework[2])
            self.assertIn('aliases=:test:formal\n', read('lanes/formal/info.txt'))

    def test_missing_lane_refuses_archive(self):
        result = self.run_export('--selected-lanes', missing=True)
        self.assertNotEqual(0, result.returncode)
        self.assertIn('Missing classpath entries for lane :formal', result.stderr)
        self.assertFalse(self.output.exists())
        self.assertFalse(list((self.repo / 'target').glob('extract-selected-deps-*')))

    def test_explicit_merged_aliases_cannot_masquerade_as_selected_lanes(self):
        result = self.run_export('--selected-lanes', '--aliases', ':dev:test:build')
        self.assertNotEqual(0, result.returncode)
        self.assertIn('mutually exclusive', result.stderr)
        self.assertFalse(self.output.exists())
        self.assertFalse((self.root / 'calls.jsonl').exists())

    def test_legacy_single_lane_layout(self):
        result = self.run_export('--aliases', ':dev:test', '--strict')
        self.assertEqual(0, result.returncode, result.stderr)
        with tarfile.open(self.output) as archive:
            self.assertIn('./metadata/relocated-classpath.txt', archive.getnames())
            self.assertNotIn('./metadata/lanes.edn', archive.getnames())
            self.assertIn(b'aliases=:dev:test\n', archive.extractfile('./metadata/info.txt').read())


if __name__ == '__main__':
    unittest.main()
