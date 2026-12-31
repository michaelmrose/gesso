"""Exercise bb codex from onboarding through verified local publication and resumption."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

from test_codex_server import PEER


SOURCE = Path(__file__).resolve().parents[1]
BRANCH = "application-assurance"
LEDGER = "doc/claim-proof-obligation-ledger.org"
TEST = "test/gesso/assurance/operational_store_custody_test.clj"


def write(path, text, executable=False):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    if executable:
        path.chmod(0o755)


class Terminal(unittest.TestCase):
    def command(self, *args, cwd=None, stdin=None):
        run = subprocess.run(args, cwd=cwd or self.checkout, input=stdin, text=True,
                             env=self.env, capture_output=True, timeout=240)
        self.assertEqual(0, run.returncode, run.stderr[-2000:] + run.stdout[-1000:])
        return run.stdout.strip()

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.checkout = root / "gesso"
        self.history = root / "gessohistory"
        self.remote = root / "remotes/gesso.git"
        self.env = dict(PATH=str(root / "bin") + os.pathsep + os.environ["PATH"],
                        HOME=str(root), GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
                        GIT_ALLOW_PROTOCOL="file", GIT_TERMINAL_PROMPT="0",
                        GIT_AUTHOR_NAME="fixture", GIT_AUTHOR_EMAIL="fixture@example.org",
                        GIT_COMMITTER_NAME="fixture", GIT_COMMITTER_EMAIL="fixture@example.org")

        # Use working copies, including edits to the controller under test.
        for raw in self.command("git", "ls-files", "-z", cwd=SOURCE).split("\0"):
            if raw:
                dst = self.checkout / raw
                dst.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(SOURCE / raw, dst, follow_symlinks=False)
        write(self.checkout / "script/gesso_test.clj",
              '(ns test-gate "Disposable quick gate.")\n'
              '(assert (= ["quick"] (vec *command-line-args*)))\n'
              '(spit "../gates" "quick\\n" :append true)\n'
              '(when (.exists (java.io.File. "../fail")) (System/exit 1))\n')
        write(self.history / ".gitignore", "/.local/\n")
        for name in ("README", "SKILL", "gesso-git-workflow", "workflow", "git-commit",
                     "handover", "application-assurance-context"):
            write(root / "gessoskill" / (name + ".md"), "Fixture guidance\n")
        plan = root / "gessoplan"
        write(plan / "README.md", "Fixture plan\n")
        for n in range(1, 13):
            write(plan / f"gesso-unified-design-canonical-r4-{n:02}-fixture.org", f"Part {n}\n")
        for section in ("10.07", "10.14", "11.13"):
            write(plan / "r5-source" / section[:2] / (section + "-fixture.org"), section)
        write(root / "ygg/README.md", "Fixture")
        for name in ("gesso", "gessoskill", "gessoplan", "ygg", "gessohistory"):
            repo = root / name
            branch = {"gesso": BRANCH, "gessoplan": "r5.1"}.get(name, "main")
            self.command("git", "init", "-qb", branch, cwd=repo)
            self.command("git", "add", "-f", ".", cwd=repo)
            self.command("git", "commit", "-qm", "Fixture (v9)", cwd=repo)
            self.command("git", "clone", "-q", "--bare", ".", str(root / "remotes" / (name + ".git")), cwd=repo)
            self.command("git", "remote", "add", "origin", "https://github.com/michaelmrose/" + name + ".git", cwd=repo)
        # Resolve transport to bare local fixtures. Git refuses all non-file protocols.
        self.env["REAL_GIT"] = shutil.which("git")
        write(root / "bin/git", """#!/bin/sh
case "$1" in
  ls-remote|push|fetch) exec "$REAL_GIT" -c "url.$HOME/remotes/.insteadOf=https://github.com/michaelmrose/" "$@" ;;
  *) exec "$REAL_GIT" "$@" ;;
esac
""", True)
        write(root / "bin/codex", "#!/usr/bin/env python3\nimport sys\n"
              "assert sys.argv[1:] == ['app-server']\nsys.argv[1] = 'terminal'\n" + PEER, True)

    def test_terminal_and_gate_refusal(self):
        root = self.checkout.parent
        first = self.command("bb", "codex", stdin="priorities?\n/next\nwhat changed?\n/quit\n")
        self.assertIn("Answer priorities?", first)
        self.assertIn("Answer Controller verified publication through", first)
        head = self.command("git", "rev-parse", "HEAD")
        self.assertEqual(head, self.command("git", "rev-parse", BRANCH, cwd=self.remote))
        self.assertEqual("Exercise terminal (v10)", self.command("git", "log", "-1", "--format=%s"))
        self.assertEqual("", self.command("git", "status", "--porcelain"))
        (root / "fail").touch()
        second = self.command("bb", "codex", "--resume", "session-1",
                              stdin="/run 2\nwhy?\n/quit\n")
        self.assertIn("Batch stopped", second)
        self.assertIn("Operator question: why?", second)
        self.assertEqual(head, self.command("git", "rev-parse", BRANCH, cwd=self.remote))
        self.assertEqual(head, self.command("git", "rev-parse", "HEAD"))
        self.assertEqual({LEDGER, TEST}, set(self.command("git", "diff", "--name-only").splitlines()))
        self.assertEqual("", self.command("git", "diff", "--cached", "--name-only"))
        self.assertEqual(["quick", "quick"], (root / "gates").read_text().splitlines())
        archive, = self.history.rglob("chat-session-1.jsonl")
        latest = json.loads((archive.parent / "latest.json").read_text())
        self.assertEqual(("blocked", "testing"), (latest["status"], latest["phase"]))
        events = [json.loads(line) for line in archive.read_text().splitlines()]
        self.assertEqual([head], [e["sha"] for e in events if e["kind"] == "verified"])
        self.assertEqual(1, sum(e.get("stage") == "onboarding 1/1" for e in events))
        self.assertEqual("", self.command("git", "status", "--porcelain", cwd=self.history))


if __name__ == "__main__":
    unittest.main()
