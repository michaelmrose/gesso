"""Test native Babashka launch, checkout identity and resume using a local model fixture."""
import json
import multiprocessing
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest
from http.server import ThreadingHTTPServer

import pexpect

from test_codex_shared import Responses


def serve(channel):
    with ThreadingHTTPServer(("127.0.0.1", 0), Responses) as http:
        channel.send(http.server_port)
        http.serve_forever()


class Native(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name).resolve()
        self.env = dict(PATH=os.environ["PATH"], HOME=str(root), CODEX_HOME=str(root),
                        TERM="xterm-256color", LANG="C.UTF-8")
        ctx = multiprocessing.get_context("spawn")
        parent, child = ctx.Pipe()
        server = ctx.Process(target=serve, args=(child,))
        server.start()
        self.addCleanup(server.join, 5)
        self.addCleanup(server.terminate)
        child.close()
        with parent:
            self.assertTrue(parent.poll(5))
            port = parent.recv()
        self.a, self.b = root / "a", root / "b"
        config = f"""model_provider = "fixture"
model = "gpt-5.4"
project_doc_max_bytes = 0
check_for_update_on_startup = false
[model_providers.fixture]
name = "Fixture"
base_url = "http://127.0.0.1:{port}/v1"
wire_api = "responses"
"""
        for checkout in (self.a, self.b):
            subprocess.run(["git", "init", "-q", str(checkout)], check=True, env=self.env)
            config += f'[projects.{json.dumps(str(checkout))}]\ntrust_level = "trusted"\n'
            (checkout / "script").mkdir()
            for name in ("bb.edn", "script/codex_native.py"):
                shutil.copyfile(name, checkout / name)
        (root / "config.toml").write_text(config)

    def command(self, checkout, *args, failure=False):
        run = subprocess.run(["bb", "codex:native", *args], cwd=checkout, env=self.env,
                             text=True, capture_output=True, timeout=12)
        self.assertEqual(failure, run.returncode != 0, run.stderr)
        return run.stderr if failure else json.loads(run.stdout)

    def open(self, checkout, *args):
        terminal = pexpect.spawn("bb", ["codex:native", *args], cwd=str(checkout), env=self.env,
                                 dimensions=(45, 135), encoding="utf8", codec_errors="replace", timeout=12)
        self.addCleanup(terminal.close, force=True)
        while terminal.expect_exact(["\x1b[6n", "OpenAI Codex"]) == 0:
            terminal.send("\x1b[1;1R")
        for _ in range(10):
            info = self.command(checkout, "--status")
            if info["status"] == "idle":
                self.assertEqual(str(checkout), info["checkout"])
                return terminal, info["thread"]
            time.sleep(.1)
        self.fail(str(info))

    def close(self, terminal):
        terminal.send("/quit")
        time.sleep(.2)
        terminal.send("\r")
        terminal.expect(pexpect.EOF)
        terminal.close()
        self.assertEqual(0, terminal.exitstatus, terminal.before[-700:])

    def test_concurrent_checkouts(self):
        self.assertIn("No saved thread", self.command(self.a, "--resume", failure=True))
        first, a = self.open(self.a)
        second, b = self.open(self.b)
        self.assertNotEqual(a, b)
        self.assertEqual("gpt-5.4", self.command(self.a, "--status")["model"])
        self.assertIn("already running", self.command(self.a, failure=True))
        first.send("seed")
        # Wait for the composer to render before Enter to avoid paste grouping.
        first.expect_exact("seed")
        time.sleep(.2)
        first.send("\r")
        first.expect_exact("SeedReceived")
        for _ in range(10):
            if self.command(self.a, "--status")["saved"] == a:
                break
            time.sleep(.1)
        else:
            self.fail("Completed turn was not remembered while connected")
        self.close(first)
        self.assertEqual(a, self.command(self.a, "--status")["saved"])
        self.assertEqual(b, self.command(self.b, "--status")["thread"])
        self.close(second)
        self.assertIn("different checkout", self.command(self.b, "--resume", a, failure=True))
        resumed, thread = self.open(self.a, "--resume")
        self.assertEqual(a, thread)
        resumed.expect_exact("SeedReceived")
        self.close(resumed)
        empty, _ = self.open(self.a)
        self.close(empty)
        self.assertEqual(a, self.command(self.a, "--status")["saved"])


if __name__ == "__main__":
    unittest.main()
