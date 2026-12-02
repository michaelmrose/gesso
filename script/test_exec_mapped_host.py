"""Direct subprocess controls for the selected pre-exec guard (Linux)."""
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest


class LaunchGuardTest(unittest.TestCase):
    def probe(self, *, extra=False, wrong_output=False, wrong_input=False):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            selected = root / 'selected'
            actual = root / 'alternate' if wrong_output else selected
            marker = root / 'executed'
            with selected.open('wb') as output, actual.open('wb') as stream, \
                    open('/dev/null', 'rb') as spare, open('/dev/zero' if wrong_input else '/dev/null', 'rb') as input_stream:
                null = os.stat('/dev/null')
                log = os.fstat(output.fileno())
                result = subprocess.run(
                    [sys.executable, '-I', '-S', str(pathlib.Path(__file__).with_name('exec_mapped_host.py')),
                     *map(str, (null.st_dev, null.st_ino, log.st_dev, log.st_ino)),
                     sys.executable, '-I', '-S', '-c', 'import pathlib,sys; pathlib.Path(sys.argv[1]).touch()', str(marker)],
                    stdin=input_stream, stdout=stream, stderr=subprocess.STDOUT,
                    pass_fds=(spare.fileno(),) if extra else (), timeout=10)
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

    def test_wrong_input_refused(self):
        code, executed, output = self.probe(wrong_input=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: standard I/O mismatch', output)


if __name__ == '__main__':
    unittest.main()
