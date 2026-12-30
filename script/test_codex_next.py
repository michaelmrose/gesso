"""Disposable Git integration tests. No credentials, model calls or native suite."""
import argparse
import contextlib
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import codex_next as c


class Controller(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.addCleanup(os.chdir, Path.cwd())
        os.chdir(root)
        env = patch.dict(os.environ, PATH=str(root) + os.pathsep + os.environ["PATH"],
                         GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
                         GIT_AUTHOR_NAME="test", GIT_AUTHOR_EMAIL="test@example.org",
                         GIT_COMMITTER_NAME="test", GIT_COMMITTER_EMAIL="test@example.org")
        env.start()
        os.environ.pop("GESSO_REMOTE", None)
        self.addCleanup(env.stop)
        origins = patch.object(c, "ORIGINS", (str(root) + "/",))
        origins.start()
        self.addCleanup(origins.stop)
        c.git("init", "-q", "--bare", "gesso.git")
        Path("checkout").mkdir()
        os.chdir("checkout")
        c.git("init", "-q", "-b", c.BRANCH)
        c.git("remote", "add", "origin", str(root / "gesso.git"))
        Path("doc").mkdir()
        Path("test").mkdir()
        Path(c.LEDGER).write_text("* v9 — first\n")
        Path(".gitignore").write_text("/.gesso-codex/\n")
        c.git("add", ".")
        c.git("commit", "-qm", "Start (v9)")
        c.git("push", "-q", "origin", c.BRANCH)
        self.base = c.baseline()
        c.STATE.mkdir()
        self.gate = root / "bb"
        self.gate.write_text('#!/bin/sh\ntest "$1" = test:quick\n')
        self.gate.chmod(0o755)

    def edit(self):
        Path("test/t.clj").write_text("true")
        with Path(c.LEDGER).open("a") as f:
            f.write("* v10 — check\n- covered\n")
        return dict(status="ready", files=["test/t.clj", c.LEDGER], subject="Check (v10)",
                    body="Explain.", tests="Focused checks.", next_task="Continue.")

    def test_compact_restore_is_scoped_and_rejects_tampering(self):
        packet = Path("packet")
        packet.write_text("Reference code\nController request: next. One revision.")
        marker = c.hashlib.sha256(packet.read_bytes()).hexdigest()
        with patch.dict(os.environ, GESSO_CODEX_CONTEXT=marker, GESSO_CODEX_PACKET=str(packet)):
            with patch.object(c, "git", return_value="Trusted instructions"):
                with contextlib.redirect_stdout(io.StringIO()) as out:
                    c.restore()
                content = json.loads(out.getvalue())["hookSpecificOutput"]["additionalContext"]
                self.assertIn("One revision", content)
                self.assertNotIn("Reference code", content)
            packet.write_text("Changed")
            with contextlib.redirect_stdout(io.StringIO()) as out:
                c.restore()
            self.assertFalse(json.loads(out.getvalue())["continue"])

    def test_nested_invocation_stays_in_callers_worktree(self):
        home = Path.cwd().parent
        other = home / "proj/clojure/gesso"
        other.parent.mkdir(parents=True)
        c.git("worktree", "add", "-q", "-b", "other", str(other))
        here = Path.cwd()
        for root in (here, other):
            nested = root / "src/gesso/assurance"
            nested.mkdir(parents=True)
            os.chdir(nested)
            if root == here:
                c.enter_checkout()
            else:
                with self.assertRaisesRegex(RuntimeError, "other"):
                    c.enter_checkout()
            self.assertEqual(root, Path.cwd())
            self.assertFalse((nested / c.STATE).exists())
        self.assertEqual("other", c.git("branch", "--show-current"))
        self.assertEqual(c.BRANCH, c.git("branch", "--show-current", cwd=here))

    def test_companion_layout_and_override(self):
        home = Path.cwd().parent
        with patch.dict(os.environ, {"HOME": str(home)}, clear=True):
            for repo in ("gessoskill", "gessohistory"):
                (home / "proj" / repo / ".git").mkdir(parents=True)
                (home / repo / ".git").mkdir(parents=True)
                self.assertEqual(home / "proj" / repo, c.companion(repo))
            (home / "proj/clojure/ygg/.git").mkdir(parents=True)
            self.assertEqual(home / "proj/clojure/ygg", c.companion("ygg"))
            (home / "gessoplan/.git").mkdir(parents=True)
            self.assertEqual(home / "gessoplan", c.companion("gessoplan"))
            os.environ["GESSOHISTORY_ROOT"] = "~/gessohistory"
            self.assertEqual(home / "gessohistory", c.companion("gessohistory"))

    def test_plan_preview_and_live_use_distinct_trees(self):
        root = Path.cwd().parent
        upstream = root / "gessoplan.git"
        local = root / "plan"
        c.git("init", "-q", "-b", "main", str(upstream))
        name = "10/10.07-writer-coverage-beyond-http.org"
        source = upstream / "src" / name
        source.parent.mkdir(parents=True)
        source.write_text("Local edition\n")
        source.with_name("10.07-r4-preservation-audit.md").write_text("Audit")
        c.git("add", ".", cwd=upstream)
        c.git("commit", "-qm", "Local layout", cwd=upstream)
        c.git("clone", "-q", "--single-branch", str(upstream), str(local))
        c.git("switch", "-qc", "r5.1", cwd=upstream)
        (upstream / "src").rename(upstream / "r5-source")
        (upstream / "r5-source" / name).write_text("Accepted edition\n")
        c.git("add", "-A", cwd=upstream)
        c.git("commit", "-qm", "Plan edition", cwd=upstream)
        accepted = c.git("rev-parse", "HEAD", cwd=upstream)
        working = local / "src" / name
        working.write_text("Uncommitted local edit\n")
        with patch.object(c, "remote", side_effect=AssertionError("offline preview")):
            info, label, body = c.plan_section(local, preview=True)
        self.assertIn("gessoplan main", info)
        self.assertEqual(str(working), label)
        self.assertEqual(working.read_text(), body)
        info, label, body = c.plan_section(local, preview=False)
        self.assertIn(accepted, info)
        self.assertIn(accepted + ":r5-source/" + name, label)
        self.assertEqual("Accepted edition\n", body)
        self.assertEqual("main", c.git("branch", "--show-current", cwd=local))
        self.assertEqual("Uncommitted local edit\n", working.read_text())
        self.assertEqual("", c.git("branch", "-r", "--list", "origin/r5.1", cwd=local))

    def test_plan_rejects_missing_or_ambiguous_sections(self):
        root = Path.cwd()
        with self.assertRaisesRegex(RuntimeError, "expected one tracked"):
            c.plan_section(root, preview=True)
        for directory in ("src", "r5-source"):
            path = root / directory / "10/10.07-writer-coverage-beyond-http.org"
            path.parent.mkdir(parents=True)
            path.write_text(directory)
            c.git("add", str(path))
        with self.assertRaisesRegex(RuntimeError, "expected one tracked"):
            c.plan_section(root, preview=True)

    def test_changed_branch_and_remote(self):
        c.git("switch", "-q", "-c", "other")
        with self.assertRaisesRegex(RuntimeError, "branch"):
            c.baseline()
        c.git("switch", "-q", c.BRANCH)
        c.git("remote", "set-url", "--push", "origin", "/wrong")
        with self.assertRaisesRegex(RuntimeError, "origin"):
            c.baseline()

    def test_preview_without_remote_or_state(self):
        c.git("remote", "remove", "origin")
        c.STATE.rmdir()
        with patch.object(sys, "argv", ["codex_next.py", "--preview"]), \
             patch.object(c, "remote", side_effect=AssertionError("remote lookup")), \
             patch.object(c, "context", return_value="packet") as context, \
             contextlib.redirect_stdout(io.StringIO()) as output:
            c.main()
        context.assert_called_once_with(self.base, 10, [], None, True)
        self.assertEqual("packet", output.getvalue().strip())
        self.assertFalse(c.STATE.exists())

    def test_explicit_remote_for_local_clone(self):
        c.git("remote", "rename", "origin", "github")
        c.git("remote", "add", "origin", "/local/checkout")
        with self.assertRaisesRegex(RuntimeError, "origin fetch"):
            c.baseline()
        with patch.dict(os.environ, GESSO_REMOTE="github"):
            self.assertEqual(self.base, c.baseline())
            sha = c.publish(self.base, 10, self.edit())
            self.assertEqual(sha, c.baseline())
            c.git("remote", "set-url", "--push", "github", "/unrelated")
            with self.assertRaisesRegex(RuntimeError, "github push"):
                c.baseline()
        self.assertEqual("/local/checkout", c.git("remote", "get-url", "origin"))

    def test_unreported_change(self):
        report = self.edit()
        Path("extra").touch()
        with self.assertRaisesRegex(RuntimeError, "inventory"):
            c.publish(self.base, 10, report)

    def test_gate_failure_leaves_edits(self):
        self.gate.write_text("#!/bin/sh\nexit 1\n")
        with self.assertRaises(subprocess.CalledProcessError):
            c.publish(self.base, 10, self.edit())
        self.assertEqual(self.base, c.remote("gesso", c.BRANCH, "."))
        self.assertTrue(Path("test/t.clj").exists())

    def test_gate_mutation(self):
        self.gate.write_text("#!/bin/sh\necho changed >>test/t.clj\n")
        with self.assertRaisesRegex(RuntimeError, "during tests"):
            c.publish(self.base, 10, self.edit())

    def test_wrong_revision_and_ledger(self):
        report = self.edit()
        with self.assertRaisesRegex(RuntimeError, "subject"):
            c.candidate(self.base, 11, report)
        Path(c.LEDGER).write_text("* v10 — replaced\n")
        with self.assertRaisesRegex(RuntimeError, "ledger"):
            c.candidate(self.base, 10, report)

    def test_blocked(self):
        with self.assertRaisesRegex(RuntimeError, "blocked"):
            c.publish(self.base, 10, dict(status="blocked", body="blocked"))

    def test_two_turns_then_budget_stop(self):
        fake = self.gate.with_name("codex")
        fake.write_text("""#!/usr/bin/env python3
import json,sys
from pathlib import Path
args=sys.argv
n=int(sys.stdin.read())
assert args[-1]=='-' and (('resume' in args) == (n==11))
if n==11: assert args[-2]=='fixture-id'
with open('doc/claim-proof-obligation-ledger.org','a') as f:
 f.write(f'* v{n} — update\\n- tested\\n')
Path('test/t.clj').write_text(str(n))
data=dict(status='ready',files=['test/t.clj','doc/claim-proof-obligation-ledger.org'],
          subject=f'Check (v{n})',body='Why',tests='Focused checks.',next_task='Continue')
Path(args[args.index('-o')+1]).write_text(json.dumps(data))
print(json.dumps(dict(type='thread.started',thread_id='fixture-id')))
print(json.dumps(dict(type='turn.completed',usage=dict(input_tokens=19,output_tokens=1))))
""")
        fake.chmod(0o755)
        args = argparse.Namespace(until_blocked=True, n=1, preview=False, token_budget=40,
                                  session_size=5, next_revision=None, include=[])
        with patch.object(c, "context", lambda parent, n, *rest: str(n)), contextlib.redirect_stdout(io.StringIO()):
            c.run(args)
        self.assertEqual("Check (v11)\nCheck (v10)", c.git("log", "-2", "--format=%s"))
        self.assertEqual(c.baseline(), c.git("rev-parse", "HEAD"))


if __name__ == "__main__":
    unittest.main()
