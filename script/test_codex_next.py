"""Disposable Git integration tests. No credentials, model calls or native suite."""
import os
from pathlib import Path
import subprocess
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
        self.addCleanup(env.stop)
        Path("checkout").mkdir()
        os.chdir("checkout")
        c.git("init", "-q", "-b", c.BRANCH)
        Path("doc").mkdir()
        Path("test").mkdir()
        Path(c.LEDGER).write_text("* v9 — first\n")
        Path(".gitignore").write_text("/.gesso-codex/\n")
        c.git("add", ".")
        c.git("commit", "-qm", "Start (v9)")
        self.base = c.local_baseline()
        self.gate = root / "bb"
        self.gate.write_text('#!/bin/sh\ntest "$1" = test:quick\n')
        self.gate.chmod(0o755)

    def edit(self):
        Path("test/t.clj").write_text("true")
        with Path(c.LEDGER).open("a") as f:
            f.write("* v10 — check\n- covered\n")
        return dict(status="ready", files=["test/t.clj", c.LEDGER], subject="Check (v10)",
                    body="Explain.", tests="Focused checks.", next_task="Continue.")

    def test_companion_layout_and_override(self):
        home = Path.cwd().parent
        with patch.dict(os.environ, {"HOME": str(home)}, clear=True):
            for repo in ("gessoskill", "gessohistory"):
                (home / "proj" / repo / ".git").mkdir(parents=True)
                (home / repo / ".git").mkdir(parents=True, exist_ok=True)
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
        info, label, body = c.plan_section(local, preview=True)
        self.assertEqual(working.read_text(), body)
        with self.assertRaisesRegex(RuntimeError, "Missing or conflicting"):
            c.plan_section(local)
        c.git("fetch", "-q", "origin", "r5.1:r5.1", cwd=local)
        info, label, body = c.plan_section(local, preview=False)
        self.assertIn(accepted, info)
        self.assertIn(accepted + ":r5-source/" + name, label)
        self.assertEqual("Accepted edition\n", body)
        self.assertEqual("main", c.git("branch", "--show-current", cwd=local))
        self.assertEqual("Uncommitted local edit\n", working.read_text())
        c.git("update-ref", "refs/remotes/origin/r5.1", "HEAD", cwd=local)
        with self.assertRaisesRegex(RuntimeError, "Missing or conflicting"):
            c.plan_section(local)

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

    def deletion(self):
        source = Path("src/obsolete.clj")
        source.parent.mkdir()
        source.write_text("old")
        c.git("add", str(source))
        c.git("commit", "-qm", "Seed deletion")
        parent = c.local_baseline()
        report = self.edit()
        source.unlink()
        report["files"].append(str(source))
        return parent, report, source

    def test_tested_deletion_is_committed(self):
        parent, report, source = self.deletion()
        sha = c.test_and_commit(parent, 10, report)
        self.assertEqual(sha, c.local_baseline())
        self.assertEqual("", c.git("ls-tree", sha, "--", str(source)))

    def test_reappearing_deletion_cannot_be_committed(self):
        parent, report, source = self.deletion()
        with self.assertRaisesRegex(RuntimeError, "Staged"):
            c.test_and_commit(parent, 10, report, lambda: source.write_text("untested replacement"))
        self.assertEqual(parent, c.git("rev-parse", "HEAD"))
        self.assertEqual("untested replacement", source.read_text())

    def test_executable_change_after_gate_cannot_be_committed(self):
        report = self.edit()
        with self.assertRaisesRegex(RuntimeError, "Staged"):
            c.test_and_commit(self.base, 10, report, lambda: Path("test/t.clj").chmod(0o755))
        self.assertEqual(self.base, c.git("rev-parse", "HEAD"))

    def test_unreported_change(self):
        report = self.edit()
        Path("extra").touch()
        with self.assertRaisesRegex(RuntimeError, "inventory"):
            c.test_and_commit(self.base, 10, report)

    def test_gate_failure_leaves_edits(self):
        self.gate.write_text("#!/bin/sh\nexit 1\n")
        with self.assertRaises(subprocess.CalledProcessError):
            c.test_and_commit(self.base, 10, self.edit())
        self.assertEqual(self.base, c.git("rev-parse", "HEAD"))
        self.assertTrue(Path("test/t.clj").exists())

    def test_gate_mutation(self):
        self.gate.write_text("#!/bin/sh\necho changed >>test/t.clj\n")
        with self.assertRaisesRegex(RuntimeError, "during tests"):
            c.test_and_commit(self.base, 10, self.edit())

    def test_append_must_preserve_the_previous_line_ending(self):
        report = self.edit()
        ledger = Path(c.LEDGER)
        ledger.write_bytes(ledger.read_bytes().replace(b"\n* v10", b"* v10"))
        with self.assertRaisesRegex(RuntimeError, "ledger"):
            c.candidate(self.base, 10, report)

    def test_wrong_revision_and_ledger(self):
        report = self.edit()
        with self.assertRaisesRegex(RuntimeError, "subject"):
            c.candidate(self.base, 11, report)
        Path(c.LEDGER).write_text("* v10 — replaced\n")
        with self.assertRaisesRegex(RuntimeError, "ledger"):
            c.candidate(self.base, 10, report)

    def test_blocked(self):
        with self.assertRaisesRegex(RuntimeError, "blocked"):
            c.test_and_commit(self.base, 10, dict(status="blocked", body="blocked"))

    def test_reading_ranges_and_continuation(self):
        chunks = list(c.batches([("one", "α\nb\nc\n".encode()), ("two", b"d")], 4))
        self.assertEqual(3, len(chunks))
        self.assertIn("one lines 2-3", chunks[1])
        self.assertTrue(chunks[1].endswith("b\nc\n"))
        with self.assertRaisesRegex(RuntimeError, "Oversized"):
            list(c.batches([("one", b"abcdefgh")], 3))
        with patch.object(c, "plan_sources", return_value=([("plan", b"a")], [("duty", b"b")])), \
             patch.object(c, "owner_sources", return_value=[("owner", b"c")]):
            info = "gessoplan r5.1 abc /plan"
            first = list(c.reading_stages(info, False, []))
            self.assertEqual(2, len(first))
            self.assertIn("owner lines", first[1][2])
            self.assertNotEqual(first, list(c.reading_stages(info+"2", False, [])))


if __name__ == "__main__":
    unittest.main()
