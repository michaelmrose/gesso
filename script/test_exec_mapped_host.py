"""Direct subprocess controls for the selected pre-exec guard (Linux)."""
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest

from exec_mapped_host import (SELECTED_ENV, MAPPED_MAIN, launch_digest,
                              provision_launch, selected_java_classpath)


class LaunchGuardTest(unittest.TestCase):
    def probe(self, *, extra=False, wrong_output=False, wrong_input=False, wrong_digest=False, relative=False, wrong_argument=False):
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
                if wrong_argument:
                    command[3] += " # altered"
                result = subprocess.run(
                    [sys.executable, '-I', '-S', str(pathlib.Path(__file__).with_name('exec_mapped_host.py')),
                     *map(str, (null.st_dev, null.st_ino, log.st_dev, log.st_ino)),
                     digest, str(len(command)), *command],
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
        self.assertIn('PREEXEC-REFUSED: launch digest mismatch', output)

    def test_relative_executable_refused(self):
        code, executed, output = self.probe(relative=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: absolute canonical executable required', output)
        with self.assertRaisesRegex(ValueError, 'absolute executable required'):
            provision_launch(['python3'])

    def test_changed_argument_refused(self):
        code, executed, output = self.probe(wrong_argument=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: launch digest mismatch', output)

    def test_java_classpath_inventory(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp).resolve()
            java = root / 'java'
            java.write_bytes(b'java-placeholder')
            jar = root / 'example.jar'
            jar.write_bytes(b'jar')
            classes = root / 'classes'
            classes.mkdir()
            source = classes / 'source.clj'
            source.write_bytes(b'original')
            command = [str(java), '-cp', os.pathsep.join(map(str, (classes, jar))), *MAPPED_MAIN]
            _, original = provision_launch(command)
            self.assertEqual(original, launch_digest(command))
            source.write_bytes(b'changed')
            self.assertNotEqual(original, launch_digest(command))
            source.write_bytes(b'original')
            self.assertEqual(original, launch_digest(command))
            jar.write_bytes(b'other-jar')
            self.assertNotEqual(original, launch_digest(command))
            jar.write_bytes(b'jar')
            (classes / 'extra.clj').write_bytes(b'extra')
            self.assertNotEqual(original, launch_digest(command))
            (classes / 'extra.clj').unlink()
            (classes / 'alias').symlink_to(source)
            with self.assertRaisesRegex(ValueError, 'unsupported classpath tree entry'):
                launch_digest(command)
            with self.assertRaisesRegex(ValueError, 'unselected JVM option'):
                selected_java_classpath([command[0], '-javaagent:unselected.jar', *command[1:]])
            with self.assertRaisesRegex(ValueError, 'direct selected Java command required'):
                selected_java_classpath(['/bin/sh', *command[1:]])

    def test_wrong_input_refused(self):
        code, executed, output = self.probe(wrong_input=True)
        self.assertEqual(78, code)
        self.assertFalse(executed)
        self.assertIn('PREEXEC-REFUSED: standard I/O mismatch', output)


if __name__ == '__main__':
    unittest.main()
