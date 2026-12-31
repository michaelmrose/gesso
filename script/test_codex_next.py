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
        self.history = root / "gessohistory"
        c.git("init", "-q", "-b", "main", str(self.history))
        c.git("remote", "add", "origin", str(root / "gessohistory.git"), cwd=self.history)
        (self.history / ".gitignore").write_text("/.local/\n")
        c.git("add", ".gitignore", cwd=self.history)
        c.git("commit", "-qm", "Ignore unreviewed exports", cwd=self.history)
        os.environ["GESSOHISTORY_ROOT"] = str(self.history)
        self.gate = root / "bb"
        self.gate.write_text('#!/bin/sh\ntest "$1" = test:quick\n')
        self.gate.chmod(0o755)

    def edit(self):
        Path("test/t.clj").write_text("true")
        with Path(c.LEDGER).open("a") as f:
            f.write("* v10 — check\n- covered\n")
        return dict(status="ready", files=["test/t.clj", c.LEDGER], subject="Check (v10)",
                    body="Explain.", tests="Focused checks.", next_task="Continue.")

    def interactive(self, commands, blocked=False, control=None, thread="same-thread", wait=False):
        import asyncio
        import codex_chat as chat

        calls = []
        checkout = self

        original = chat.BatchControls
        class Controls(original):
            def __enter__(self):
                self.session.controls = self
                return self

            def before_stage(self):
                if control == "testing":
                    self.command("/pause")
                super().before_stage()
                if control == "publication":
                    self.command("/pause")

        class Peer:
            def __init__(self):
                self.thread = thread

            def request_pause(self):
                pass
            checkout = Path.cwd()

            async def __aenter__(self):
                return self

            async def __aexit__(self, *_):
                pass

            async def discuss(self, text, display, **options):
                calls.append(("question", text))

            async def edit(self, text, display, schema):
                n = int(text.splitlines()[0])
                calls.append(("edit", n))
                if control in ("quota", "drift", "pause-wait") and len(calls) == 1:
                    Path("test/t.clj").write_text("partial")
                    raise c.UsageLimit(None)
                if control == "/pause":
                    Path("test/t.clj").write_text("partial")
                    self.controls.command(control)
                    raise chat.TurnInterrupted("paused")
                if control == "/stop" and n == 10:
                    self.controls.command(control)
                checkout.assertEqual(c.SCHEMA, schema)
                report = dict(status="blocked", body="Need guidance.", subject="",
                              tests="", files=[], next_task="")
                if not blocked:
                    Path("test/t.clj").write_text(str(n))
                    if f"* v{n} " not in Path(c.LEDGER).read_text():
                        with Path(c.LEDGER).open("a") as ledger:
                            ledger.write(f"* v{n} — test\n- covered\n")
                    report.update(status="ready", files=["test/t.clj", c.LEDGER],
                                  subject=f"Check (v{n})", tests="Focused.", next_task="Continue")
                display("thread/tokenUsage/updated", {"tokenUsage": {"last": {"totalTokens": 20}}})
                display("item/completed", {"item": {"type": "agentMessage",
                                                     "text": json.dumps(report)}})

        async def wait_fixture(session, exc, attempt, controls):
            self.assertEqual("paused", c.open_journal().read()["status"])
            if control == "drift":
                Path("test/t.clj").write_text("external")
            if control == "pause-wait":
                controls.command("/pause")

        def packet(parent, number, extra, previous, **kwargs):
            if number > 10:
                self.assertEqual(parent, previous["sha"])
            return str(number)

        with patch.object(chat, "wait_for_usage", wait_fixture), \
             patch.object(chat, "BatchControls", Controls), \
             patch.object(chat, "Session", return_value=Peer()), patch.object(chat, "context", packet), \
             patch("builtins.input", side_effect=commands + ["after", "/quit"]), \
             contextlib.redirect_stdout(io.StringIO()) as out:
            asyncio.run(chat.chat(None, [], wait=wait, journal=c.open_journal()))
        kind, followup = calls.pop()
        self.assertEqual("question", kind)
        self.assertTrue(followup.endswith("Operator question: after"))
        return calls, out.getvalue()

    def test_terminal_transcript_is_local_and_separate(self):
        self.interactive(["priorities", "/next"])
        journal = c.open_journal()
        record = journal.read()
        archive = journal.conversation(record["thread"])
        self.assertEqual(["priorities", "after"], archive.recent())
        self.assertEqual("", c.git("status", "--porcelain", cwd=self.history))
        events = [json.loads(line) for line in archive.path.read_text().splitlines()]
        self.assertIn(record["sha"], [e.get("sha") for e in events])
        self.assertEqual(record, journal.read())
        (self.history / ".gitignore").write_text("/.local/**/latest.json\n")
        with self.assertRaisesRegex(RuntimeError, "transcript"):
            journal.conversation(record["thread"])

    def test_terminal_quota_retries_partial_revision_once(self):
        calls, _ = self.interactive(["/run 2"], control="quota", wait=True)
        self.assertEqual([("edit", 10), ("edit", 10), ("edit", 11)], calls)
        self.assertEqual("2", c.git("rev-list", "--count", self.base + "..HEAD"))
        self.assertEqual(2, c.open_journal().read()["completed"])

    def test_terminal_quota_wait_refuses_drift(self):
        calls, output = self.interactive(["/run 2"], control="drift", wait=True)
        self.assertEqual([("edit", 10)], calls)
        self.assertIn("Interrupted work changed", output)
        self.assertEqual("external", Path("test/t.clj").read_text())
        self.assertEqual(self.base, c.git("rev-parse", "HEAD"))

    def test_terminal_quota_preserves_manual_pause(self):
        self.check_manual_pause("pause-wait", True)

    def test_terminal_quota_without_wait(self):
        self.check_manual_pause("quota", False)

    def check_manual_pause(self, control, wait):
        calls, _ = self.interactive(["/run 2"], control=control, wait=wait)
        self.assertEqual([("edit", 10)], calls)
        record = c.open_journal().read()
        self.assertEqual(("paused", 2), (record["status"], record["remaining"]))
        self.assertEqual([("edit", 10), ("edit", 11)], self.interactive(["/continue"])[0])


    def test_pause_preserves_partial_revision_and_checks_thread_and_work(self):
        calls, output = self.interactive(["/run 2"], control="/pause")
        self.assertEqual([("edit", 10)], calls)
        self.assertIn("2 remaining", output)
        saved = c.open_journal().read()
        self.assertEqual(("paused", 10, 2), (saved["status"], saved["number"], saved["remaining"]))
        self.assertEqual(self.base, c.baseline(saved))
        self.assertEqual("partial", Path("test/t.clj").read_text())
        self.assertEqual([], self.interactive(["/continue"], thread="wrong")[0])
        self.assertEqual([], self.interactive(["/next"])[0])
        with self.assertRaisesRegex(RuntimeError, "paused"):
            self.run_turn(fresh=True)
        Path("test/t.clj").write_text("unrelated")
        self.assertEqual([], self.interactive(["/continue"])[0])
        self.assertEqual("unrelated", Path("test/t.clj").read_text())
        Path("test/t.clj").write_text("partial")
        calls, _ = self.interactive(["/continue"])
        self.assertEqual([("edit", 10), ("edit", 11)], calls)
        self.assertEqual(2, c.open_journal().read()["completed"])

    def test_stop_finishes_current_then_continue_uses_only_remainder(self):
        calls, output = self.interactive(["/run 2", "change direction", "/continue"], control="/stop")
        self.assertEqual([("edit", 10), ("question", None), ("edit", 11)],
                         [(kind, arg if kind == "edit" else None) for kind, arg in calls])
        self.assertIn("change direction", calls[1][1])
        self.assertIn("1 remaining", output)
        self.assertEqual("2", c.git("rev-list", "--count", self.base + "..HEAD"))

    def test_pause_at_gate_keeps_unstaged_edits(self):
        calls, _ = self.interactive(["/run 2"], control="testing")
        self.assertEqual([("edit", 10)], calls)
        self.assertEqual("", c.git("diff", "--cached", "--name-only"))
        self.assertEqual(self.base, c.baseline(c.open_journal().read()))
        self.assertIn("* v10 ", Path(c.LEDGER).read_text())
        self.assertEqual([("edit", 10), ("edit", 11)], self.interactive(["/continue"])[0])

    def test_pause_during_publication_counts_verified_commit_once(self):
        calls, _ = self.interactive(["/run 2"], control="publication")
        self.assertEqual([("edit", 10)], calls)
        self.assertNotEqual(self.base, c.baseline())
        self.assertEqual(1, c.open_journal().read()["remaining"])
        self.assertEqual([("edit", 11)], self.interactive(["/continue"])[0])

    def test_chat_runs_two_verified_revisions_and_returns_to_discussion(self):
        calls, output = self.interactive(["direction", "/run 2"])
        self.assertEqual([("question", "direction"), ("edit", 10), ("edit", 11)], calls)
        self.assertEqual(2, output.count("https://github.com/michaelmrose/gesso/commit/"))
        self.assertEqual("2", c.git("rev-list", "--count", self.base + "..HEAD"))
        record = c.open_journal().read()
        self.assertEqual(("same-thread", 2, c.baseline(), "verified"),
                         (record["thread"], record["completed"], record["sha"], record["status"]))

    def test_chat_requires_explicit_well_formed_commands(self):
        calls, _ = self.interactive(["next", "/run", "/run 0", "/run -1", "/run 2 extra", "/next"])
        self.assertEqual([("question", "next"), ("edit", 10)], calls)
        self.assertNotEqual(self.base, c.baseline())

    def test_chat_stops_batch_on_block_or_gate_failure(self):
        calls, output = self.interactive(["/run 3"], blocked=True)
        self.assertEqual([("edit", 10)], calls)
        self.assertIn("Need guidance", output)
        self.assertEqual(self.base, c.baseline())
        self.gate.write_text("#!/bin/sh\nexit 1\n")
        calls, output = self.interactive(["/run 3"])
        self.assertEqual([("edit", 10)], calls)
        self.assertIn("Batch stopped", output)
        self.assertEqual("blocked", c.open_journal().read()["status"])
        self.assertEqual(self.base, c.remote("gesso", c.BRANCH, "."))
        self.assertEqual("10", Path("test/t.clj").read_text())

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

    def test_reading_rules_survive_delta_and_compaction(self):
        agents = Path(c.__file__).resolve().parents[1] / "AGENTS.md"
        Path("AGENTS.md").write_bytes(agents.read_bytes())
        Path("doc/single-node-projected-work.md").write_text(
            "Plan\n## Operational checkpoint\nA\n## Profile scope amendment\n### Profile O\nB\n### Profile C\n")
        Path("doc/claim-profile-selection.md").write_text(
            "Claim\n### Operational deployment writer\nC\n### Execute and review\n")
        for name in ("README", "SKILL", "gesso-git-workflow", "workflow", "git-commit",
                     "handover", "application-assurance-context"):
            Path(name + ".md").write_text("Guidance")
        for name in ("src/gesso/assurance/operational_database_owner.clj",
                     "test/gesso/assurance/operational_store_custody_test.clj"):
            path = Path(name)
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("Unchanged source body")
        c.git("add", ".")
        c.git("commit", "-qm", "Reading fixture")
        parent = c.git("rev-parse", "HEAD")
        hashes = {}
        with patch.object(c, "companion", return_value=Path.cwd()), \
             patch.object(c, "plan_section", return_value=("plan", "10.07", "Writer excerpt")):
            with patch.object(c, "reading_stages", return_value=[("reading", "sha", "sources")]):
                stages = []
                intro, position = c.context(parent, None, [], None, preview=True, hashes={},
                                             stages=stages, discussion=True)
                self.assertIn("SKILL.md", intro)
                self.assertIn("Recent ledger entries", position)
                self.assertNotIn("Controller request: next.", intro + position)
                self.assertEqual([("reading", "sha", "sources")], stages)
            first = c.context(parent, 10, [], None, preview=True, hashes=hashes)
            delta = c.context(parent, 11, [], None, preview=True, known=hashes)
        self.assertIn("Unchanged source body", first)
        self.assertNotIn("Unchanged source body", delta)
        packet = Path("packet")
        packet.write_text(delta)
        marker = c.hashlib.sha256(packet.read_bytes()).hexdigest()
        with patch.dict(os.environ, GESSO_CODEX_CONTEXT=marker, GESSO_CODEX_PACKET=str(packet)), \
             contextlib.redirect_stdout(io.StringIO()) as out:
            c.restore()
        restored = json.loads(out.getvalue())["hookSpecificOutput"]["additionalContext"]
        for text in (first, delta, restored):
            self.assertIn("MUST read all twelve accepted Gessoplan R5.1 parts", text)
            self.assertIn("doc/gesso-inventory.txt", text)
            self.assertIn("MUST read the governing plan sections", text)
            self.assertIn("example/claim_release_admission.clj", text)
            self.assertIn("operational_external_writer_test.clj", text)
        self.assertIn("revision v11", restored)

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

        with patch.object(c, "remote", side_effect=AssertionError("no network")):
            with self.assertRaisesRegex(RuntimeError, "Missing or conflicting"):
                c.plan_section(local, False, local=True)
            c.git("branch", "r5.1", accepted, cwd=local)
            self.assertEqual((info, label, body), c.plan_section(local, False, local=True))
            c.git("update-ref", "refs/remotes/origin/r5.1", "HEAD", cwd=local)
            with self.assertRaisesRegex(RuntimeError, "Missing or conflicting"):
                c.plan_section(local, False, local=True)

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
        context.assert_called_once_with(self.base, 10, [], None, True, None, {}, [])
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

    def deletion(self):
        source = Path("src/obsolete.clj")
        source.parent.mkdir()
        source.write_text("old")
        c.git("add", str(source))
        c.git("commit", "-qm", "Seed deletion")
        c.git("push", "-q", "origin", c.BRANCH)
        parent = c.baseline()
        report = self.edit()
        source.unlink()
        report["files"].append(str(source))
        return parent, report, source

    def test_tested_deletion_is_published(self):
        parent, report, source = self.deletion()
        sha = c.publish(parent, 10, report)
        self.assertEqual(sha, c.baseline())
        self.assertEqual("", c.git("ls-tree", sha, "--", str(source)))

    def test_reappearing_deletion_cannot_be_published(self):
        parent, report, source = self.deletion()
        with self.assertRaisesRegex(RuntimeError, "Staged"):
            c.publish(parent, 10, report, lambda: source.write_text("untested replacement"))
        self.assertEqual(parent, c.remote("gesso", c.BRANCH, "."))
        self.assertEqual("untested replacement", source.read_text())

    def test_executable_change_after_gate_cannot_be_published(self):
        report = self.edit()
        with self.assertRaisesRegex(RuntimeError, "Staged"):
            c.publish(self.base, 10, report, lambda: Path("test/t.clj").chmod(0o755))
        self.assertEqual(self.base, c.remote("gesso", c.BRANCH, "."))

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
            c.publish(self.base, 10, dict(status="blocked", body="blocked"))

    def session_args(self, **opts):
        return argparse.Namespace(**dict(dict(until_blocked=False, n=1, preview=False, wait=False,
                                              fresh=False, resume=None, token_budget=None,
                                              session_size=None, next_revision=None, include=[]), **opts))

    def run_turn(self, **opts):
        with patch.object(c, "context", lambda parent, n, *rest: str(n)), contextlib.redirect_stdout(io.StringIO()):
            c.run(self.session_args(**opts))

    def fake_codex(self, code):
        fake = self.gate.with_name("codex")
        fake.write_text("#!/usr/bin/env python3\n" + code)
        fake.chmod(0o755)

    def test_reading_ranges_and_continuation(self):
        chunks = list(c.batches([("one", "α\nb\nc\n".encode()), ("two", b"d")], 4))
        self.assertEqual(3, len(chunks))
        self.assertIn("one lines 2-3", chunks[1])
        self.assertTrue(chunks[1].endswith("b\nc\n"))
        with self.assertRaisesRegex(RuntimeError, "Oversized"):
            list(c.batches([("one", b"abcdefgh")], 3))
        with patch.object(c, "plan_sources", return_value=([("plan", b"a")], [("duty", b"b")])), \
             patch.object(c, "owner_sources", return_value=[("owner", b"c")]):
            hashes = {}
            info = "gessoplan r5.1 abc /plan"
            first = list(c.reading_stages(info, False, [], {}, hashes, 10))
            self.assertEqual(2, len(first))
            self.assertEqual([], list(c.reading_stages(info, False, [], hashes, {}, 10)))
            delta = list(c.reading_stages(info, False, [], hashes, {}, 11))
            self.assertEqual(1, len(delta))
            self.assertIn("owner lines", delta[0][2])
            self.assertEqual(2, len(list(c.reading_stages(info+"2", False, [], hashes, {}, 11))))

    def test_resume_after_read_budget_before_edit(self):
        def packet(parent, number, extra, previous, preview, known, hashes, stages):
            hashes["stage"] = "abc"
            if not known:
                stages.append(("stage", "abc", "first"))
            else:
                self.assertEqual("abc", known["stage"])
            return str(number)

        self.fake_codex("""import json,sys
from pathlib import Path
args=sys.argv
assert args[args.index('--sandbox')+1]=='read-only' and sys.stdin.read()=='first'
print(json.dumps(dict(type='thread.started',thread_id='reader')))
Path(args[args.index('-o')+1]).write_text(json.dumps(dict(status='read',stage='abc',note='done')))
print(json.dumps(dict(type='turn.completed',usage=dict(input_tokens=19,output_tokens=1))))
""")
        with patch.object(c, "context", packet):
            c.run(self.session_args(token_budget=10))
            saved = c.open_journal().read()
            self.assertEqual(("reading", "reader", 0), (saved["status"], saved["thread"], saved["completed"]))
            self.assertEqual(self.base, c.baseline())
            self.successful()
            c.run(self.session_args())
            saved = c.open_journal().read()
            self.assertEqual(("verified", "reader", 1), (saved["status"], saved["thread"], saved["completed"]))

    def test_wrong_receipt_stops_before_edit(self):
        def packet(*args):
            args[-1].append(("stage", "abc", "text"))
            return "10"

        with patch.object(c, "context", packet), patch.object(c, "turn", return_value=(
                dict(status="read", stage="wrong"), 10)) as turn:
            with self.assertRaisesRegex(RuntimeError, "Unconfirmed"):
                c.run(self.session_args())
            turn.assert_called_once()
            self.assertEqual({}, c.open_journal().read()["known"])
            self.assertEqual(self.base, c.baseline())

    def test_reading_restore_excludes_embedded_request(self):
        packet = Path("packet")
        packet.write_text("Controller request: next. embedded\nController request: reading. 3/5")
        with patch.dict(os.environ, GESSO_CODEX_PACKET=str(packet),
                        GESSO_CODEX_CONTEXT=c.hashlib.sha256(packet.read_bytes()).hexdigest()), \
             patch.object(c, "git", return_value="edit rules"), contextlib.redirect_stdout(io.StringIO()) as out:
            c.restore()
        restored = json.loads(out.getvalue())["hookSpecificOutput"]["additionalContext"]
        self.assertIn("reading. 3/5", restored)
        self.assertNotIn("embedded", restored)
        self.assertNotIn("edit rules", restored)

    def limit(self):
        self.fake_codex("""import json,sys
from pathlib import Path
print(json.dumps(dict(type='thread.started',thread_id='limited-id')),flush=True)
Path('test/t.clj').write_text('partial')
print(json.dumps(dict(type='turn.failed',error=dict(message="You've hit your usage limit."))))
sys.exit(1)
""")

    def successful(self):
        self.fake_codex("""import json,sys
from pathlib import Path
args=sys.argv
n=int(sys.stdin.read().splitlines()[0])
thread=args[-2] if 'resume' in args else 'fresh-'+str(n)
print(json.dumps(dict(type='thread.started',thread_id=thread)))
with open('doc/claim-proof-obligation-ledger.org','a') as f:
 f.write(f'* v{n} — update\\n- tested\\n')
Path('test/t.clj').write_text(str(n))
data=dict(status='ready',files=['test/t.clj','doc/claim-proof-obligation-ledger.org'],
          subject=f'Check (v{n})',body='Why',tests='Focused checks.',next_task='Continue')
Path(args[args.index('-o')+1]).write_text(json.dumps(data))
print(json.dumps(dict(type='turn.completed',usage=dict(input_tokens=19,output_tokens=1))))
""")

    def test_automatic_retry_reuses_saved_id_and_partial_revision(self):
        self.limit()
        journal = c.open_journal()

        def refill(delay):
            self.assertGreater(delay, 0)
            record = journal.read()
            self.assertEqual(("limited", 10, "limited-id"),
                             (record["status"], record["number"], record["thread"]))
            folder = journal.root / record["attempt"]
            self.assertIn("turn.failed", (folder / "events.jsonl").read_text())
            self.assertEqual("10", (folder / "prompt.txt").read_text())
            self.successful()

        with patch.object(c.time, "sleep", side_effect=refill):
            self.run_turn(wait=True)
        state = journal.read()
        self.assertEqual(("verified", 1, "limited-id"),
                         (state["status"], state["completed"], state["thread"]))
        self.assertEqual("", c.git("status", "--porcelain", cwd=self.history))
        self.assertEqual(2, len(list(journal.root.glob("*/events.jsonl"))))

    def test_interrupted_work_rejects_drift(self):
        self.limit()
        with self.assertRaises(c.UsageLimit):
            self.run_turn()
        Path("test/t.clj").write_text("other edit")
        with self.assertRaisesRegex(RuntimeError, "Interrupted work changed"):
            self.run_turn()
        self.assertEqual(self.base, c.git("rev-parse", "HEAD"))

    def test_persistent_thread_fresh_rotation_and_manual_selection(self):
        self.successful()
        journal = c.open_journal()
        self.run_turn()
        self.run_turn()
        self.assertEqual(2, journal.read("fresh-10")["completed"])
        self.run_turn(session_size=2)
        self.assertEqual("fresh-12", journal.read()["thread"])
        self.run_turn(fresh=True)
        self.assertEqual("fresh-13", journal.read()["thread"])
        self.run_turn(resume="fresh-10")
        self.assertEqual(3, journal.read()["completed"])
        self.assertEqual("fresh-10", journal.read()["thread"])
        with self.assertRaisesRegex(RuntimeError, "No saved"):
            self.run_turn(resume="absent")

    def test_twenty_revisions_no_forced_rotation(self):
        self.successful()
        self.run_turn(n=11)
        self.run_turn(n=9)
        journal = c.open_journal()
        self.assertEqual("fresh-10", journal.read()["thread"])
        self.assertEqual(20, journal.read()["completed"])
        self.assertEqual(20, len(list(journal.root.glob("*/metadata.json"))))

    def test_status_by_id_does_not_change_the_latest_turn(self):
        self.successful()
        self.run_turn()
        self.run_turn(fresh=True)
        out = io.StringIO()
        with patch.object(sys, "argv", ["controller", "--status", "--resume", "fresh-10"]), contextlib.redirect_stdout(out):
            c.main()
        self.assertEqual("fresh-10", json.loads(out.getvalue().split("\n", 1)[1])["thread"])
        self.assertEqual("fresh-11", c.open_journal().read()["thread"])

    def test_manual_retry_after_limit(self):
        self.limit()
        with self.assertRaises(c.UsageLimit):
            self.run_turn()
        self.successful()
        self.run_turn(resume="limited-id")
        self.assertEqual("limited-id", c.open_journal().read()["thread"])
        self.assertEqual("Check (v10)", c.git("log", "-1", "--format=%s"))

    def test_non_usage_failure_never_waits(self):
        self.fake_codex("""import json,sys
print(json.dumps(dict(type='thread.started',thread_id='known')))
print(json.dumps(dict(type='turn.failed',error=dict(message='authentication failed'))))
sys.exit(1)
""")
        with patch.object(c.time, "sleep") as sleep, self.assertRaisesRegex(RuntimeError, "Codex error"):
            self.run_turn(wait=True)
        sleep.assert_not_called()
        self.assertEqual("interrupted", c.open_journal().read()["status"])

    def test_archive_must_be_ignored(self):
        (self.history / ".gitignore").unlink()
        with self.assertRaisesRegex(RuntimeError, "ignored"):
            c.open_journal()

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
                                  session_size=5, next_revision=None, include=[], resume=None, fresh=False, wait=False)
        with patch.object(c, "context", lambda parent, n, *rest: str(n)), contextlib.redirect_stdout(io.StringIO()):
            c.run(args)
        self.assertEqual("Check (v11)\nCheck (v10)", c.git("log", "-2", "--format=%s"))
        self.assertEqual(c.baseline(), c.git("rev-parse", "HEAD"))


if __name__ == "__main__":
    unittest.main()
