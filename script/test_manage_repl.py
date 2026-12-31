"""Run with python3 script/test_manage_repl.py on Linux."""
import contextlib
import io
import json
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import manage_repl as repl


class ManagedReplTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        cwd = Path.cwd()
        os.chdir(tmp.name)
        self.addCleanup(os.chdir, cwd)
        cache = patch.dict(os.environ, XDG_CACHE_HOME=tmp.name)
        cache.start()
        self.addCleanup(cache.stop)
        Path("deps.edn").write_text("{}")
        self.path = repl.STATE / "jvm.json"
        # Keep child handles for cleanup even if an assertion fails.
        popen = subprocess.Popen

        def spawn(*args, **kwargs):
            child = popen(*args, **kwargs)
            if kwargs.get("start_new_session"):
                self.addCleanup(child.wait, 5)
                self.addCleanup(child.terminate)
            return child

        mock = patch.object(subprocess, "Popen", spawn)
        mock.start()
        self.addCleanup(mock.stop)

    def invoke(self, action, result=0):
        output = io.StringIO()
        with contextlib.redirect_stdout(output), contextlib.redirect_stderr(output):
            code = repl.main({"jvm": self.spec}, action)
        self.assertEqual(result, code, output.getvalue())
        return output.getvalue()

    def server(self, port):
        code = ("import socket,time; s=socket.socket(); "
                "s.bind(('127.0.0.1',__GESSO_PORT__)); s.listen(); time.sleep(60)")
        self.spec = dict(port=port, command=[sys.executable, "-c", code])

    def test_unmanaged_listener_survives_stale_record(self):
        with socket.socket() as listener:
            for port in range(20000, 30000):
                try:
                    listener.bind(("127.0.0.1", port))
                    break
                except OSError:
                    continue
            listener.listen()
            self.server(listener.getsockname()[1])
            self.assertIn("unmanaged", self.invoke("status"))
            record = dict(repl.identity(os.getpid()), mode="jvm", instance="wrong")
            self.path.write_text(json.dumps(record))
            with patch.object(repl.signal, "pidfd_send_signal") as send:
                self.invoke("stop")
                started = self.invoke("restart")
                send.assert_not_called()
            assigned = json.loads(self.path.read_text())["port"]
            self.assertGreater(assigned, port)
            self.assertEqual(0, (assigned - port) % 100)
            self.assertIn(f"{assigned} started", started)
            self.assertIn(f"{assigned} running", self.invoke("status"))
            self.assertIn(f"{assigned} running", self.invoke("start"))
            self.assertTrue(repl.listening(os.getpid(), port))
        self.assertIn(f"{assigned} started", self.invoke("restart"))
        self.invoke("stop")

    def test_bounded_search_and_reservation(self):
        self.assertEqual([32700, 32500, 32600], list(repl.candidates(32500, 32700)))
        self.assertEqual([32700], list(repl.candidates(32700, 7888)))
        self.server(32700)
        locks = Path("gesso/repl")
        locks.mkdir(parents=True)
        with (locks / "32700.lock").open("a") as lock:
            repl.fcntl.flock(lock, repl.fcntl.LOCK_EX)
            self.assertIn("no available port", self.invoke("start", 1))
        self.assertFalse(self.path.exists())

    def test_reuse_restart_and_configuration_drift(self):
        self.server(10000)
        self.invoke("start")
        first = json.loads(self.path.read_text())
        self.assertIn("running", self.invoke("all"))
        self.assertEqual(first, json.loads(self.path.read_text()))
        for key, value in (("start", "0"), ("mode", "other"), ("cwd", "/elsewhere")):
            self.assertFalse(repl.owned({**first, key: value}, "jvm"))
        Path("deps.edn").write_text("{:paths []}")
        self.assertIn("configuration changed", self.invoke("status"))
        self.invoke("start", 1)
        self.invoke("restart")
        self.assertFalse(repl.owned(first, "jvm"))
        self.assertIn("running", self.invoke("status"))
        self.invoke("stop")
        self.assertFalse(self.path.exists())
        self.assertIn("stopped", self.invoke("stop"))


if __name__ == "__main__":
    unittest.main()
