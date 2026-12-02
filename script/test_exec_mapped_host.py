"""Direct subprocess controls for the selected pre-exec guard (Linux)."""
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest

from exec_mapped_host import SELECTED_ENV, provision_launch


class LaunchGuardTest(unittest.TestCase):
    def probe(self, *, extra=False, wrong_output=False, wrong_input=False, wrong_digest=False, relative=False):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            selected = root / 'selected'
            actual = root / 'alternate' if wrong_output else selected
            marker = root / 'executed'
            with selected.open('wb') as output, actual.open('wb') as stream, \
                    open('/dev/null', 'rb') as spare, open('/dev/zero' if wrong_input else '/dev/null', 'rb') as input_stream:
                null = os.stat('/dev/null')
                log = os.fstat(output.fileno())
                command, digest = provision_launch([sys.executable, '-I', '-S', '-c',
                    'import os,pathlib,sys; pathlib.Path(sys.argv[1]).write_text(str(sorted(os.environ.items())))',
                    str(marker)])
                if wrong_digest:
                    digest = '0' * 64
                if relative:
                    command[0] = pathlib.Path(command[0]).name
                result = subprocess.run(
                    [sys.executable, '-I', '-S', str(pathlib.Path(__file__).with_name('exec_mapped_host.py')),
                     *map(str, (null.st_dev, null.st_ino, log.st_dev, log.st_ino)),
                     digest, *command],
                    env={**SELECTED_ENV, "JAVA_TOOL_OPTIONS": "-XX:GessoUnexpectedOption", "GESSO_UNSELECTED": "1"},
                    stdin=input_stream, stdout=stream, stderr=subprocess.STDOUT,
                    pass_fds=(spare.fileno(),) if extra else (), timeout=10)
            if marker.exists():
                self.assertEqual(str(sorted(SELECTED_ENV.items())), marker.read_text())
            return result.returncode, marker.exists(), actual.read_text()

    def test_clean_launch_executes(self):
        self.assertEqual((0, True, ''), self.probe())

    def test_extra_descriptor_refused(self):
        code, executed, output = self.probe(extra=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: extra descriptor', output)

    def test_wrong_output_refused(self):
        code, executed, output = self.probe(wrong_output=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: standard I/O mismatch', output)

    def test_digest_mismatch_refused(self):
        code, executed, output = self.probe(wrong_digest=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: executable digest mismatch', output)

    def test_relative_executable_refused(self):
        code, executed, output = self.probe(relative=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: absolute canonical executable required', output)
        with self.assertRaisesRegex(ValueError, 'absolute executable required'):
            provision_launch(['python3'])

    def test_wrong_input_refused(self):
        code, executed, output = self.probe(wrong_input=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: standard I/O mismatch', output)


if __name__ == '__main__':
    unittest.main()
