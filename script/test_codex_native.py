"""Test native Babashka launch, checkout identity and resume using a local model fixture."""
from collections import deque
import hashlib
import json
import multiprocessing
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest
from unittest.mock import patch
from http.server import ThreadingHTTPServer

import pexpect

from test_codex_shared import Responses


def serve(channel, checkout, hold, edited, release, partial):
    with ThreadingHTTPServer(("127.0.0.1", 0), Responses) as http:
        http.checkout = checkout
        http.partial_edit = partial
        http.hold_edit, http.edited, http.release_edit = hold, edited, release
        channel.send(http.server_port)
        http.serve_forever()


class Reset(unittest.TestCase):
    def test_exhausted_windows_and_unknown_deadlines(self):
        from codex_usage import reset_time
        from unittest.mock import Mock

        remote = Mock()
        bucket = dict(primary=dict(usedPercent=100, resetsAt=200),
                      secondary=dict(usedPercent=100, resetsAt=300))
        remote.call.return_value = dict(rateLimitsByLimitId=dict(codex=bucket, other=dict(
            primary=dict(usedPercent=100, resetsAt=999))))
        with patch("codex_usage.time.time", return_value=100):
            self.assertEqual(150, reset_time(remote, dict(resetsAt=150)))
            remote.call.assert_not_called()
            self.assertEqual(300, reset_time(remote, {}))
            bucket["secondary"]["usedPercent"] = 99
            self.assertEqual(200, reset_time(remote, {}))
            for bad in [100, None, "200", False]:
                bucket["primary"]["resetsAt"] = bad
                with self.assertRaises(RuntimeError):
                    reset_time(remote, {})
            bucket["primary"]["usedPercent"] = 98
            with self.assertRaises(RuntimeError):
                reset_time(remote, {})

    def test_no_model_probes_during_five_hour_wait(self):
        from codex_usage import wait_for_reset

        now = [100.]
        with tempfile.TemporaryDirectory() as tmp, patch(
                "codex_usage.time.time", side_effect=lambda: now[0]), patch(
                "codex_usage.time.sleep") as sleep:
            path = Path(tmp) / "waiting.json"

            def advance(seconds):
                self.assertEqual(11, json.loads(path.read_text())["revision"])
                now[0] += seconds

            sleep.side_effect = advance
            wait_for_reset(path, "ours", 11, 18100)
            self.assertEqual(18100, now[0])
            self.assertFalse(path.exists())

    def test_retry_exact_revision_and_recheck_partial_edits(self):
        import codex_revision as c
        from unittest.mock import Mock

        for changed in (True, False):
            remote = Mock()
            remote.read.return_value = dict(status=dict(type="idle"))
            prompts = []
            remote.completed = []
            live = dict(thread="ours")
            report = dict(status="ready", subject="Fixture", next_task="Review")

            def call(method, **args):
                if method == "turn/start":
                    prompts.append(args["input"][0]["text"])
                    user = dict(type="userMessage", clientId=args["clientUserMessageId"],
                                content=args["input"])
                    turn = dict(id=str(len(prompts)), itemsView="full", items=[user])
                    if len(prompts) == 1:
                        turn.update(status="failed", error=dict(codexErrorInfo="usageLimitExceeded",
                                                                resetsAt=4102444800))
                    else:
                        turn.update(status="completed")
                        turn["items"].append(dict(type="agentMessage", text=json.dumps(report)))
                    remote.latest = turn
                    remote.completed = deque([
                        dict(method="turn/completed", params=dict(threadId="ours", turn=turn))])
                    return dict(turn=turn)
                self.assertEqual("thread/turns/list", method)
                return dict(data=[remote.latest])

            remote.call.side_effect = call
            with patch.object(c, "session", return_value=live), patch.object(
                    c, "work_snapshot", return_value={"test/a.clj": [1, "hash"]}), patch.object(
                    c, "local_baseline", side_effect=["base", RuntimeError("changed") if changed else "base"]
            ) as verify, patch.object(c, "wait_for_reset") as wait, patch.object(
                    c, "test_and_commit", return_value="verified") as commit:
                args = (Path("."), live, remote, "base", 11, None)
                if changed:
                    with self.assertRaisesRegex(RuntimeError, "changed"):
                        c.revision(*args)
                    commit.assert_not_called()
                    self.assertEqual(1, len(prompts))
                else:
                    self.assertEqual(("verified", "2", report), c.revision(*args))
                    commit.assert_called_once()
                    self.assertIn("Resume this same revision", prompts[1])
                    self.assertTrue(all("v11 on base" in p for p in prompts))
                wait.assert_called_once()
                self.assertEqual(verify.call_args_list[0], verify.call_args_list[1])

    def test_context_exhaustion_is_not_a_subscription_limit(self):
        import codex_native as native
        from unittest.mock import Mock

        remote = Mock(completed=[])
        remote.receive.return_value = dict(method="turn/completed", params=dict(
            threadId="ours", turn=dict(id="one", status="failed", error=dict(
                codexErrorInfo="contextWindowExceeded", message="usageLimitExceeded"))))
        with self.assertRaisesRegex(RuntimeError, "contextWindowExceeded"):
            native.wait_for_turn(remote, "ours", "one", allow_limit=True)
        remote.call.assert_not_called()


class Recovery(unittest.TestCase):
    def test_interrupted_edit_needs_matching_input_and_review_of_new_work(self):
        import codex_revision as c
        from unittest.mock import Mock

        saved = dict(thread="ours", turn="edit", marker="m", prompt="edit it",
                     phase="editing", parent="base", number=11, work={})
        live = dict(thread="ours")
        remote = Mock()
        user = dict(type="userMessage", clientId="m", content=[dict(text="edit it")])
        turn = dict(id="edit", itemsView="full", items=[user], status="interrupted")
        remote.call.return_value = dict(data=[turn])
        changes = {"test/a.clj": [1, "partial"]}
        with patch.object(c, "check_thread"), patch.object(c, "local_baseline"), patch.object(
                c, "work_snapshot", return_value=changes), patch.object(c, "revision") as submit:
            args = (None, live, remote, saved, Mock())
            with self.assertRaisesRegex(RuntimeError, "Review partial"):
                c.recover(*args)
            saved["accept_edits"] = True
            user["clientId"] = "operator"
            with self.assertRaisesRegex(RuntimeError, "operator input"):
                c.recover(*args)
            submit.assert_not_called()
            user["clientId"] = "m"
            c.recover(*args)
            self.assertEqual(changes, submit.call_args.kwargs["resume"]["work"])

    def test_recovered_wait_keeps_deadline_and_checks_again_after_sleep(self):
        import codex_revision as c
        from unittest.mock import Mock

        saved = dict(thread="ours", turn="failed", phase="waiting", parent="base",
                     number=11, work={}, deadline=4102444800)
        remote = Mock()
        with patch.object(c, "check_thread"), patch.object(c, "wait_for_reset") as wait, patch.object(
                c, "local_baseline", side_effect=["base", RuntimeError("changed")]):
            with self.assertRaisesRegex(RuntimeError, "changed"):
                c.recover(Path("."), dict(thread="ours"), remote, saved, Mock())
            wait.assert_called_once_with(Path("waiting.json"), "ours", 11, 4102444800)
            remote.call.assert_not_called()


class Batch(unittest.TestCase):
    def test_cancel_only_removes_paused_remainder(self):
        import codex_revision as controller
        with tempfile.TemporaryDirectory() as tmp, patch.object(
                controller.native, "checkout_state", return_value=Path(tmp)), patch.object(
                controller, "enter_checkout"), patch("sys.argv", ["revisions", "cancel"]):
            paused = Path(tmp) / "paused.json"
            paused.write_text("{}")
            controller.main()
            self.assertFalse(paused.exists())
            with self.assertRaisesRegex(RuntimeError, "No paused batch"):
                controller.main()

    def test_continue_requires_original_history(self):
        from codex_revision import continuation
        from unittest.mock import Mock

        remote = Mock()
        saved = dict(thread="ours", parent="verified", number=11, turn="checkpoint")
        for thread, parent in [("other", "verified"), ("ours", "different")]:
            with self.assertRaises(RuntimeError):
                continuation(remote, thread, saved, parent, 11)
        remote.call.assert_not_called()
        page = dict(data=[dict(id="discussion", status="completed")])
        remote.call.return_value = page
        with self.assertRaisesRegex(RuntimeError, "missing"):
            continuation(remote, "ours", saved, "verified", 11)
        remote.call.side_effect = [dict(page, nextCursor="more"), dict(data=[dict(id="checkpoint")])]
        self.assertEqual("discussion", continuation(remote, "ours", saved, "verified", 11))

    def test_operator_turn_prevents_next_submission(self):
        import codex_revision as controller
        from unittest.mock import Mock

        live = dict(thread="thread")
        remote = Mock()
        remote.read.return_value = dict(status=dict(type="idle"))
        remote.call.return_value = dict(data=[dict(id="discussion")])
        with patch.object(controller, "session", return_value=live):
            with self.assertRaisesRegex(RuntimeError, "Conversation changed"):
                controller.revision(None, live, remote, "parent", 11, "previous")
        remote.call.assert_called_once_with("thread/turns/list", threadId="thread", limit=1)

    def test_moved_head_stops_after_one_verified_commit(self):
        import codex_revision as controller
        from unittest.mock import Mock

        live = dict(thread="thread")
        remote = Mock()
        remote.call.return_value = dict(thread=dict(id="thread"), cwd=str(Path.cwd()))
        result = ("verified", "turn", dict(subject="Test", next_task="More"))
        with patch.object(controller, "check_thread"), patch.object(
                controller, "local_baseline", side_effect=["base", "outside"]), patch.object(
                controller, "revision_number", return_value=10), patch.object(
                controller, "revision", return_value=result) as submit:
            with self.assertRaisesRegex(RuntimeError, "HEAD changed"):
                with tempfile.TemporaryDirectory() as tmp:
                    controller.batch(Path(tmp), live, remote, 10)
        self.assertEqual((Path(tmp), live, remote, "base", 10, None), submit.call_args.args)
        submit.assert_called_once()


class Refresh(unittest.TestCase):
    def test_compaction_in_edit_and_bounded_operator_context(self):
        from codex_refresh import inspect_turns
        from unittest.mock import Mock

        remote = Mock()

        def message(text):
            return dict(type="userMessage", content=[dict(type="text", text=text)])

        def page(key, items):
            return dict(data=[dict(id=key, itemsView="full", status="completed", items=items)],
                        nextCursor="older")

        remote.call.side_effect = [
            page("discussion", [message("x"*4000), message("latest")]),
            page("edit", [message("Controller request: next. Native local revision v10"),
                          dict(type="contextCompaction")])]
        latest, compacted, recent = inspect_turns(remote, "ours", dict(turn="edit", recent=["a", "b"]))
        self.assertEqual(("discussion", "edit"), (latest, compacted))
        self.assertEqual(["b", "[earlier text omitted] " + "x"*2000, "latest"], recent)
        self.assertEqual(2, remote.call.call_count)
        self.assertTrue(all(c.kwargs["threadId"] == "ours" for c in remote.call.call_args_list))

    def test_incomplete_or_rolled_back_history_stops_refresh(self):
        from codex_refresh import inspect_turns
        from unittest.mock import Mock

        remote = Mock()
        for view in ("summary", "full"):
            remote.call.return_value = dict(data=[dict(id="other", itemsView=view,
                                                       status="completed", items=[])])
            with self.assertRaises(RuntimeError):
                inspect_turns(remote, "ours", dict(turn="missing"))


class Archive(unittest.TestCase):
    def test_missing_turns_and_privacy(self):
        from codex_history import NativeArchive
        from codex_native import save
        from unittest.mock import Mock

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            subprocess.run(["git", "init", "-q", tmp], check=True)
            with self.assertRaisesRegex(RuntimeError, "ignored"):
                NativeArchive(root, "application-assurance", "ours")
            (root / ".gitignore").write_text(".local/\n")
            archive = NativeArchive(root, "application-assurance", "ours")
            remote = Mock()
            items = [dict(type="reasoning", text="private"),
                     dict(type="commandExecution", status="completed", aggregatedOutput="private"),
                     dict(type="mcpToolCall", status="completed", arguments="private"),
                     dict(type="agentMessage", text="public", phase="commentary")]

            def page(key, cursor=None):
                return dict(data=[dict(id=key, status="completed", itemsView="full", items=items)],
                            nextCursor=cursor)

            remote.call.side_effect = [page("one"), page("three", "c"), page("two", "d"),
                                       page("one", "older")]
            archive.sync(remote, save)
            archive.sync(remote, save)
            self.assertEqual(4, remote.call.call_count)
            self.assertEqual({"one", "two", "three"}, {p.stem for p in archive.path.glob("*.json")})
            data = archive.turn_path("two").read_text()
            self.assertNotIn("private", data)
            self.assertIn("public", data)
            self.assertIn("commandExecution", data)
            archive.turn_path("bad").symlink_to(root / "outside")
            with self.assertRaises(RuntimeError):
                archive.turn_path("bad")


class Receipts(unittest.TestCase):
    def test_usage_is_scoped_and_missing_data_stops_budgeted_reading(self):
        from codex_usage import ReadingUsage, windows
        from unittest.mock import Mock

        usage = ReadingUsage("here", token_budget=100)
        usage.report["stagesStarted"] = 1
        self.assertIn("unavailable", usage.pause_reason(9))
        for thread, cumulative, last in [("elsewhere", 123, 123), ("here", 520, 20),
                                         ("here", 560, 40), ("here", 560, 40)]:
            usage.observe(dict(method="thread/tokenUsage/updated", params=dict(
                threadId=thread, turnId="a", tokenUsage={"total": {"totalTokens": cumulative},
                                                        "last": {"totalTokens": last}})))
        usage.finish_turn("a")
        self.assertEqual({"totalTokens": 60}, usage.report["tokens"])
        self.assertIsNone(usage.pause_reason(9))
        remote = Mock()
        remote.call.return_value = dict(accountId="private", rateLimitsByLimitId={
            "codex": dict(primary=dict(usedPercent=82, windowDurationMins=300, resetsAt=3600),
                          secondary=dict(usedPercent=23, windowDurationMins=10080, resetsAt=None))})
        snapshots = windows(remote)
        self.assertEqual("1970-01-01T01:00:00+00:00", snapshots["codex/primary"]["resetUTC"])
        self.assertIsNone(snapshots["codex/secondary"]["resetUTC"])
        self.assertNotIn("private", str(snapshots))
        remote.call.side_effect = RuntimeError("unavailable")
        self.assertIsNone(windows(remote))

    def test_resume_preserves_options(self):
        import shlex
        from codex_native import resume_command
        cmd = resume_command("id", dict(max_stages=2, effort="medium"), ["a b.clj"])
        self.assertEqual(["bb", "codex", "--resume", "id", "--context", "full",
                          "--max-stages", "2", "--effort", "medium", "--include", "a b.clj"],
                         shlex.split(cmd))

    def test_refuse_changed_text_foreign_input_and_wrong_digest(self):
        from codex_native import receipt

        request = dict(type="userMessage", clientId="ours", content=[dict(text="original")])
        answer = dict(type="agentMessage",
                      text=json.dumps(dict(status="read", stage="abc", note="done")))
        turn = dict(status="completed", itemsView="full", items=[request, answer])
        receipt(turn, "ours", "original", "abc")
        for marker, text, digest in [("other", "original", "abc"),
                                     ("ours", "truncated", "abc"),
                                     ("ours", "original", "wrong")]:
            with self.assertRaises(RuntimeError):
                receipt(turn, marker, text, digest)
        turn["items"].insert(1, dict(request, clientId="operator"))
        with self.assertRaises(RuntimeError):
            receipt(turn, "ours", "original", "abc")


class Native(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name).resolve()
        self.env = dict(PATH=os.environ["PATH"], HOME=str(root), CODEX_HOME=str(root),
                        TERM="xterm-256color", LANG="C.UTF-8")
        ctx = multiprocessing.get_context("spawn")
        parent, child = ctx.Pipe()
        self.hold, self.edited, self.release = ctx.Event(), ctx.Event(), ctx.Event()
        self.partial = ctx.Event()
        server = ctx.Process(target=serve, args=(child, root / "a", self.hold, self.edited,
                                                 self.release, self.partial))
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
            for name in ("bb.edn", "script/codex_native.py", "script/codex_usage.py",
                         "script/codex_next.py", "script/codex_history.py"):
                shutil.copyfile(name, checkout / name)
        (root / "config.toml").write_text(config)

    def command(self, checkout, *args, failure=False):
        run = subprocess.run(["bb", "codex", *args], cwd=checkout, env=self.env,
                             text=True, capture_output=True, timeout=12)
        self.assertEqual(failure, run.returncode != 0, run.stderr)
        return run.stderr if failure else json.loads(run.stdout)

    def open(self, checkout, *args):
        terminal = pexpect.spawn("bb", ["codex", *args], cwd=str(checkout), env=self.env,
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
        # Drain queued redraws before sending /quit to the terminal.
        while True:
            try:
                terminal.read_nonblocking(4096, timeout=.3)
            except pexpect.TIMEOUT:
                break
        terminal.send("/quit")
        time.sleep(.2)
        terminal.send("\r")
        terminal.expect(pexpect.EOF)
        terminal.close()
        self.assertEqual(0, terminal.exitstatus, terminal.before[-700:])

    def test_usage_and_reading_limits(self):
        import codex_native as native
        from codex_next import reading_packet

        stages = [reading_packet("Read only", str(n), str(n) * 64, "RequireMedium")
                  for n in range(1, 5)]
        self.addCleanup(os.chdir, Path.cwd())
        os.chdir(self.a)
        with patch.dict(os.environ, self.env, clear=True):
            state = native.checkout_state()
            with native.app_server(state) as (remote, _, _):
                thread = remote.call("thread/start", cwd=str(self.a), ephemeral=False)["thread"]["id"]

                def run(**limits):
                    return native.onboard(remote, state, thread, stages, effort="medium", **limits)

                def report():
                    return json.loads((state / f"usage-{thread}.json").read_text())

                self.assertFalse(run(max_stages=1))
                first = report()
                self.assertEqual("stage limit", first["reason"])
                self.assertEqual(100, first["tokens"]["totalTokens"])
                self.assertEqual(30, first["tokens"]["cachedInputTokens"])
                self.assertEqual(5, first["tokens"]["reasoningOutputTokens"])
                self.assertFalse(run(max_bytes=len(stages[1][2].encode()) - 1))
                self.assertEqual(0, report()["stagesStarted"])
                self.assertFalse(run(token_budget=150))
                self.assertEqual("token threshold", report()["reason"])
                self.assertEqual(200, report()["tokens"]["totalTokens"])
                self.assertTrue(run())
                self.assertEqual(1, report()["stagesStarted"])
                self.assertEqual(4, len(remote.call("thread/turns/list", threadId=thread)["data"]))

    def test_reading_receipts_survive_resume(self):
        import codex_native as native
        from codex_next import reading_packet

        def stage(name, text):
            return reading_packet("Read only", name, hashlib.sha256(text.encode()).hexdigest(), text)

        self.addCleanup(os.chdir, Path.cwd())
        os.chdir(self.a)
        with patch.dict(os.environ, self.env, clear=True):
            state = native.checkout_state()
            stages = [stage("first", "First file"), stage("second", "Second file")]
            with native.app_server(state) as (remote, _, _):
                thread = remote.call("thread/start", cwd=str(self.a), ephemeral=False)["thread"]["id"]
                key, digest, prompt = stages[1]
                # A malformed acknowledgment must not count as a completed stage.
                with self.assertRaises(ValueError):
                    native.onboard(remote, state, thread, [stages[0], (key, digest, "bad")])
                path = state / f"reading-{thread}.json"
                known = json.loads(path.read_text())
                self.assertEqual(["first"], list(known))
                self.assertEqual(thread, native.saved(state))
            with native.app_server(state) as (remote, _, _):
                remote.call("thread/resume", threadId=thread, excludeTurns=True)
                native.onboard(remote, state, thread, stages)
                saved = json.loads(path.read_text())
                self.assertEqual(known["first"], saved["first"])
                self.assertEqual(digest, saved["second"]["digest"])
                native.onboard(remote, state, thread, stages)
                self.assertEqual(saved, json.loads(path.read_text()))
                native.onboard(remote, state, thread, [stages[0], stage(key, "Changed")])
                updated = json.loads(path.read_text())
                self.assertEqual(saved["first"], updated["first"])
                self.assertNotEqual(saved["second"], updated["second"])
                turns = remote.call("thread/turns/list", threadId=thread, limit=10)["data"]
                self.assertEqual(4, len(turns))

    def history(self):
        history = self.a.parent / "proj/gessohistory"
        subprocess.run(["git", "init", "-q", str(history)], check=True, env=self.env)
        (history / ".gitignore").write_text(".local/\n")
        return history

    def batch_fixture(self, *, commit_crashes=False):
        self.history()
        plan = self.a.parent / "gessoplan"
        subprocess.run(["git", "init", "-q", "-b", "r5.1", str(plan)], check=True, env=self.env)
        for section in ("10.07", "10.14", "11.13"):
            folder = plan / "r5-source" / section[:2]
            folder.mkdir(parents=True, exist_ok=True)
            (folder / f"{section}-fixture.org").write_text("Original section " + section)
        subprocess.run(["git", "add", "."], check=True, cwd=plan, env=self.env)
        subprocess.run(["git", "-c", "user.name=Fixture", "-c", "user.email=fixture@example.org",
                        "commit", "-qm", "Accepted plan"], check=True, cwd=plan, env=self.env)
        (self.a / "AGENTS.md").write_text("Project guidance fixture")

        def git(*args):
            return subprocess.check_output(["git", *args], cwd=self.a, env=self.env, text=True).strip()

        def run(count=1, *args):
            return subprocess.run(["bb", "revisions", str(count), *args], cwd=self.a, env=self.env,
                                  text=True, capture_output=True, timeout=20)

        for name in ("codex_revision.py", "codex_refresh.py", "codex_next.py", "codex_history.py"):
            shutil.copyfile("script/" + name, self.a / "script" / name)
        code = self.a / "script/codex_next.py"
        if commit_crashes:
            # Simulate process loss at both edges of git commit in this disposable checkout.
            code.write_text(code.read_text().replace(
                '    git("commit", "-m", report["subject"]',
                '    if Path("../before").exists(): os._exit(81)\n    git("commit", "-m", report["subject"]'
            ).replace('    verify_commit(sha, parent, tree, report)',
                      '    if Path("../after").exists(): os._exit(82)\n    verify_commit(sha, parent, tree, report)'))
        with code.open("a") as helper:
            helper.write('\ndef prepare(extra): return [reading_packet("Fixture", "one", "a"*64, "body")]\n')
        (self.a / "script/gesso_test.clj").write_text(
            '(assert (= ["quick"] (vec *command-line-args*)))\n'
            '(when (.contains (slurp "test/fixture.clj") "v13") (System/exit 1))\n')
        if commit_crashes:
            with (self.a / "script/gesso_test.clj").open("a") as gate:
                gate.write('(when (= "; v10\\n" (slurp "test/fixture.clj")) (babashka.process/shell "bb revisions pause"))\n')
        (self.a / "test").mkdir()
        (self.a / "doc").mkdir()
        (self.a / "doc/claim-proof-obligation-ledger.org").write_text("* v9 Seed\n- seed\n")
        git("checkout", "-qb", "application-assurance")
        git("config", "user.name", "Fixture")
        git("config", "user.email", "fixture@example.org")
        git("add", ".")
        git("commit", "-qm", "Seed (v9)")
        return git, run, git("rev-parse", "HEAD")

    def stop_supervisor_during_edit(self):
        git, run, base = self.batch_fixture()
        terminal, thread = self.open(self.a, "--context", "full")
        self.hold.set()
        with subprocess.Popen(["python3", "-B", "script/codex_revision.py", "2"],
                              cwd=self.a, env=self.env, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, text=True) as supervisor:
            try:
                self.assertTrue(self.edited.wait(12), "Fixture did not reach the held edit")
                self.assertIn("already running", run().stderr)
                checkpoint = self.command(self.a, "--status")["batchCheckpoint"]
                self.assertEqual(("editing", 0, 2), (checkpoint["phase"], checkpoint["completed"],
                                                   checkpoint["count"]))
            finally:
                supervisor.kill()
                supervisor.wait(timeout=5)
        self.assertIn("Wait for native Codex", run("recover").stderr)
        return git, run, base, terminal, thread

    def test_supervisor_loss_during_edit(self):
        git, run, base, terminal, thread = self.stop_supervisor_during_edit()
        self.hold.clear()
        self.release.set()
        terminal.expect_exact("Simulated")
        for _ in range(30):
            if self.command(self.a, "--status")["status"] == "idle":
                break
            time.sleep(.1)
        self.close(terminal)
        terminal, resumed = self.open(self.a, "--resume", thread)
        self.assertEqual(thread, resumed)
        self.assertIn("Review partial edits", run("recover").stderr)
        self.assertEqual(base, git("rev-parse", "HEAD"))
        self.assertFalse(git("diff", "--cached"))
        result = run("recover", "--accept-edits")
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertIn("Verified 2/2", result.stdout)
        self.assertEqual(base, git("rev-parse", "HEAD^^"))
        self.assertEqual("; v10\n; v11\n", (self.a / "test/fixture.clj").read_text())
        self.assertFalse(git("status", "--porcelain"))
        self.assertIn("No interrupted batch", run("recover").stderr)
        self.close(terminal)

    def test_interrupted_turn_preserves_partial_edit(self):
        import codex_native as native

        self.partial.set()
        git, run, base, terminal, thread = self.stop_supervisor_during_edit()
        cache = self.a.parent / ".cache/gesso/native" / hashlib.sha256(os.fsencode(self.a)).hexdigest()
        live = json.loads((cache / "live.json").read_text())
        saved = json.loads((cache / "recovery.json").read_text())
        with native.connection(live["port"], live["token"]) as ws:
            remote = native.Remote(ws)
            remote.call("thread/resume", threadId=thread, excludeTurns=True)
            remote.call("turn/interrupt", threadId=thread, turnId=saved["turn"])
            deadline = time.monotonic() + 12
            while True:
                msg = remote.completed.popleft() if remote.completed else remote.receive(deadline)
                if msg.get("method") == "turn/completed" and msg["params"]["threadId"] == thread:
                    turn = msg["params"]["turn"]
                    self.assertEqual((saved["turn"], "interrupted"), (turn["id"], turn["status"]))
                    break
        self.hold.clear()
        self.partial.clear()
        self.release.set()
        self.assertIn("Review partial edits", run("recover").stderr)
        self.assertEqual("; v10\n", (self.a / "test/fixture.clj").read_text())
        self.assertEqual("* v9 Seed\n- seed\n", (self.a / "doc/claim-proof-obligation-ledger.org").read_text())
        result = run("recover", "--accept-edits")
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertIn("Verified 2/2", result.stdout)
        self.assertEqual(base, git("rev-parse", "HEAD^^"))
        self.assertEqual("; v10\n; v11\n", (self.a / "test/fixture.clj").read_text())
        self.assertEqual(["Fixture (v11)", "Fixture (v10)"], git("log", "-2", "--format=%s").splitlines())
        self.assertFalse(git("status", "--porcelain"))
        self.close(terminal)

    def test_local_batch(self):
        git, run, base = self.batch_fixture(commit_crashes=True)
        self.assertIn("positive integer", run(0).stderr)
        self.assertIn("finish reading", run().stderr)
        terminal, thread = self.open(self.a, "--context", "full")
        self.assertIn("No batch running", run("pause").stderr)
        first = run(2)
        self.assertIn("Paused at 1/2", first.stdout, first.stderr)
        terminal.expect_exact("Simulated")
        self.assertEqual("Fixture (v10)", git("log", "-1", "--format=%s"))
        self.assertEqual(dict(thread=thread, completed=1, remaining=1),
                         self.command(self.a, "--status")["pausedBatch"])
        self.assertIn("Paused batch exists", run(5).stderr)
        extra = self.a / "untracked"
        extra.touch()
        self.assertIn("Working tree must be clean", run("continue").stderr)
        extra.unlink()
        terminal.send("operator")
        terminal.expect_exact("operator")
        time.sleep(.2)
        terminal.send("\r")
        terminal.expect_exact("OperatorReceived")
        # Compact the same thread through the actual App Server while paused.
        import codex_native as native
        cache = self.a.parent / ".cache/gesso/native" / hashlib.sha256(os.fsencode(self.a)).hexdigest()
        live = json.loads((cache / "live.json").read_text())
        with native.connection(live["port"], live["token"]) as ws:
            remote = native.Remote(ws)
            remote.call("thread/resume", threadId=thread, excludeTurns=True)
            def settled(previous=None):
                deadline = time.monotonic() + 15
                while time.monotonic() < deadline:
                    latest = remote.call("thread/turns/list", threadId=thread, limit=1,
                                         itemsView="full")["data"][0]
                    info = remote.call("thread/read", threadId=thread, includeTurns=False)
                    if (latest["id"] != previous and latest["status"] != "inProgress"
                            and info["thread"]["status"]["type"] == "idle"):
                        self.assertEqual("completed", latest["status"])
                        return latest
                    time.sleep(.05)
                self.fail("Native turn did not settle")

            discussion = settled()
            self.assertTrue(any(i.get("text") == "OperatorReceived" for i in discussion["items"]))
            remote.call("thread/compact/start", threadId=thread)
            compact = settled(discussion["id"])
            self.assertIn("contextCompaction", [i["type"] for i in compact["items"]])
        before, after = self.a.parent / "before", self.a.parent / "after"
        before.touch()
        self.assertNotEqual(0, run("continue").returncode)
        terminal.expect_exact("Simulated")
        before.unlink()
        self.assertEqual("committing", self.command(self.a, "--status")["batchCheckpoint"]["phase"])
        self.assertTrue(git("diff", "--cached"))
        self.close(terminal)
        terminal, resumed = self.open(self.a, "--resume", thread)
        self.assertEqual(thread, resumed)
        changed = self.a / "test/fixture.clj"
        tested = changed.read_bytes()
        changed.write_bytes(tested + b"; outside edit\n")
        self.assertIn("Staged candidate", run("recover").stderr)
        self.assertEqual("Fixture (v10)", git("log", "-1", "--format=%s"))
        changed.write_bytes(tested)
        after.touch()
        self.assertNotEqual(0, run("recover").returncode)
        after.unlink()
        committed = git("rev-parse", "HEAD")
        result = run("recover")
        self.assertEqual(committed, git("rev-parse", "HEAD"))
        self.assertIn("Verified 2/2", result.stdout, result.stderr)
        self.assertIn("No paused batch", run("continue").stderr)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.close(terminal)
        terminal, resumed = self.open(self.a, "--resume", thread, "--context", "full")
        self.assertIn(git("rev-parse", "HEAD"), result.stdout)
        self.assertEqual(base, git("rev-parse", "HEAD^^"))
        self.assertEqual(["Fixture (v11)", "Fixture (v10)"], git("log", "-2", "--format=%s").splitlines())
        self.assertFalse(git("status", "--porcelain"))
        failed = run(3)
        self.assertIn("1/3 verified local commits. 2 remaining", failed.stderr)
        terminal.expect_exact("Simulated")
        self.assertNotEqual(0, failed.returncode)
        self.assertIn("test:quick", failed.stderr)
        terminal.expect_exact("Simulated")
        self.assertEqual("Fixture (v12)", git("log", "-1", "--format=%s"))
        self.assertIn("v13", git("diff"))
        self.assertNotIn("v14", git("diff"))
        self.assertFalse(git("diff", "--cached"))
        self.assertIn("Interrupted batch", run().stderr)
        self.assertIn("test:quick", run("recover").stderr)
        self.assertEqual(0, run("cancel").returncode)
        self.assertIn("Working tree must be clean", run().stderr)
        self.close(terminal)
        archive = Path(self.command(self.a, "--status")["lastArchive"]["path"])
        records = [json.loads(p.read_text()) for p in archive.glob("*.json")]
        self.assertEqual(7, len(records))  # reading, discussion, compaction, v10 through v13
        events = [event for row in records for event in row["events"]]
        self.assertIn(dict(kind="reading", digest="a"*64), events)
        self.assertEqual(4, sum(e.get("text", "").startswith("Controller request: next.")
                                for e in events))
        self.assertNotIn("Return status read and stage", str(events))
        restores = [e["text"] for e in events if e["kind"] == "user"
                    and "Context restoration after compaction" in e["text"]]
        self.assertEqual(1, len(restores))
        for expected in ("revision v11", "Original section 10.07", "Original section 10.14",
                         "Original section 11.13", "Project guidance fixture", "* v10 Fixture",
                         '"operator"', '"next_task": "Review"'):
            self.assertIn(expected, restores[0])

    def test_native_status_aliases(self):
        expected = self.command(self.a, "--status")
        self.assertEqual("closed", expected["status"])
        for args in (["codex:native", "--status"], ["codex:status"]):
            raw = subprocess.check_output(["bb", *args], cwd=self.a, env=self.env,
                                          text=True, timeout=12)
            self.assertEqual(expected, json.loads(raw))
        self.assertFalse((self.a / ".gesso-codex").exists())

    def test_concurrent_checkouts(self):
        history = self.history()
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
        status = self.command(self.a, "--status")
        self.assertEqual(a, status["saved"])
        self.assertEqual("saved", status["lastArchive"]["status"], status)
        archive = Path(status["lastArchive"]["path"])
        self.assertTrue(archive.is_relative_to(history))
        files = list(archive.glob("*.json"))
        self.assertEqual(1, len(files))
        record = json.loads(files[0].read_text())
        self.assertEqual(a, record["thread"])
        self.assertEqual(["seed", "SeedReceived"], [e["text"] for e in record["events"]])
        self.assertEqual(0o600, files[0].stat().st_mode & 0o777)
        self.assertEqual(b, self.command(self.b, "--status")["thread"])
        self.close(second)
        self.assertIn("different checkout", self.command(self.b, "--resume", a, failure=True))
        resumed, thread = self.open(self.a, "--resume")
        self.assertEqual(a, thread)
        resumed.expect_exact("SeedReceived")
        self.close(resumed)
        self.assertEqual(files, list(archive.glob("*.json")))
        empty, _ = self.open(self.a)
        self.close(empty)
        self.assertEqual(a, self.command(self.a, "--status")["saved"])


if __name__ == "__main__":
    unittest.main()
