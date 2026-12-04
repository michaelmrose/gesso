"""Focused closed-store controls, with actual distinct-UID subprocesses."""
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest

from check_mapped_host_closed_store import OBSERVER, closed_store_identities, observe_closed_store
from check_mapped_host_process_custody import SERVICE_ID


@unittest.skipUnless(os.geteuid() == 0, "requires privileged fixture launcher")
class ClosedStoreTest(unittest.TestCase):
    def fixture(self, root):
        for role in ("log", "storage"):
            directory = root / role
            directory.mkdir(mode=0o700)
            path = directory / "data"
            path.write_bytes(role.encode())
            path.chmod(0o600)
            for entry in (directory, path):
                os.chown(entry, SERVICE_ID, SERVICE_ID)
        os.chown(root, SERVICE_ID, SERVICE_ID)

    def test_actual_denial_and_original_identities(self):
        with tempfile.TemporaryDirectory() as name:
            root = pathlib.Path(name)
            self.fixture(root)
            before = closed_store_identities(root)
            self.assertEqual(before, observe_closed_store(root))
            for role in ("log", "storage"):
                self.assertEqual(role.encode(), (root / role / "data").read_bytes())
            path = root / "storage" / "data"
            saved = path.with_name("saved")
            path.rename(saved)
            path.write_bytes(saved.read_bytes())
            path.chmod(0o600)
            os.chown(path, SERVICE_ID, SERVICE_ID)
            saved.unlink()
            self.assertNotEqual(before, closed_store_identities(root))
            path.chmod(0o644)
            with self.assertRaisesRegex(RuntimeError, "Unexpected service ownership/mode"):
                closed_store_identities(root)

    def test_observer_refuses_accessible_directory(self):
        with tempfile.TemporaryDirectory() as name:
            control = pathlib.Path(name)
            path = control / "control"
            path.write_bytes(b"control")
            for entry in (control, path):
                os.chown(entry, 65534, 65534)
            result = subprocess.run(
                ["setpriv", "--reuid", "65534", "--regid", "65534", "--clear-groups",
                 "--bounding-set=-all", "--inh-caps=-all", "--ambient-caps=-all",
                 "--no-new-privs", sys.executable, "-I", "-S", "-c", OBSERVER],
                input=json.dumps([name, str(pathlib.Path("/proc/self/ns/net").readlink()),
                                  [name], []]), text=True, capture_output=True, timeout=10)
            self.assertNotEqual(0, result.returncode)
            self.assertIn("Closed-store access unexpectedly allowed", result.stderr)
            self.assertNotIn("PASS:", result.stdout)

    def test_observer_refuses_writable_unlistable_directory(self):
        with tempfile.TemporaryDirectory() as name:
            control = pathlib.Path(name)
            (control / "control").write_bytes(b"control")
            target = control / "target"
            target.mkdir(mode=0o300)
            for entry in (control, control / "control", target):
                os.chown(entry, 65534, 65534)
            # The control directory must have precisely one entry. Place the
            # writable target under a separate directory instead.
            with tempfile.TemporaryDirectory() as other:
                outer = pathlib.Path(other)
                os.chown(outer, 65534, 65534)
                target.rename(outer / "target")
                target = outer / "target"
                result = subprocess.run(
                    ["setpriv", "--reuid", "65534", "--regid", "65534", "--clear-groups",
                     "--bounding-set=-all", "--inh-caps=-all", "--ambient-caps=-all",
                     "--no-new-privs", sys.executable, "-I", "-S", "-c", OBSERVER],
                    input=json.dumps([name, str(pathlib.Path("/proc/self/ns/net").readlink()),
                                      [str(target)], []]), text=True, capture_output=True, timeout=10)
                self.assertNotEqual(0, result.returncode)
                self.assertIn("Closed-store access unexpectedly allowed", result.stderr)
                self.assertNotIn("PASS:", result.stdout)
                self.assertEqual([], list(target.iterdir()))


if __name__ == "__main__":
    unittest.main()
