"""Exercise Codex App Server startup, identity checks and shutdown with a fake peer."""
import asyncio
from pathlib import Path
import sys
import tempfile
import unittest

from codex_server import Session, ServerError


PEER = r"""
import json, os, sys, time

def read():
    return json.loads(input())

def send(**msg):
    print(json.dumps(msg), flush=True)

def reply(req, **result):
    send(id=req['id'], result=result)

mode = sys.argv[1]
msg = read()
assert msg['method'] == 'initialize'
if mode == 'timeout':
    time.sleep(10)
if mode == 'exit':
    sys.exit(1)
if mode == 'mismatch':
    send(id=91, result={})
    sys.exit()
if mode == 'broken':
    print('invalid', flush=True)
    sys.exit()
send(method='notice', params={})
reply(msg, userAgent='test')
assert read()['method'] == 'initialized'
msg = read()
item = dict(id='session-1', cwd=os.getcwd(), ephemeral=False, status={'type':'idle'})
if msg['method'] == 'thread/read':
    assert msg['params'] == dict(threadId='session-1', includeTurns=False)
    if mode == 'missing':
        send(id=msg['id'], error=dict(code=-32600, message='private text'))
        sys.exit()
    if mode == 'checkout':
        item['cwd'] = '/'
    reply(msg, thread=item)
    if mode == "checkout":
        assert not sys.stdin.read()
        sys.exit()
    msg = read()
    assert msg['method'] == 'thread/resume'
    assert msg['params']['threadId'] == 'session-1' and msg['params']['excludeTurns']
    assert 'cwd' not in msg['params']
else:
    assert msg['method'] == 'thread/start' and msg['params']['cwd'] == os.getcwd()
    assert not msg['params']['ephemeral']
assert msg['params']['sandbox'] == 'read-only' and msg['params']['approvalPolicy'] == 'never'
send(method='item/commandExecution/requestApproval', id=msg['id'], params={})
denial = read()
assert denial['id'] == msg['id'] and denial['error']['code'] == -32601
if mode == 'wrong':
    item['id'] = 'session-2'
if mode == 'active':
    item['status']['type'] = 'active'
reply(msg, thread=item, cwd=os.getcwd(), approvalPolicy='never',
      sandbox=dict(type='readOnly', networkAccess=(mode == 'network')))
if mode in ('chat', 'failed', 'lost', 'managed', 'interrupt', 'compact', 'quota', 'context', 'terminal'):
    for index, line in enumerate(sys.stdin):
        msg = json.loads(line)
        args = msg['params']
        assert msg['method'] == 'turn/start' and args['threadId'] == item['id']
        if args['sandboxPolicy']['type'] == 'workspaceWrite':
            if mode == 'terminal':
                import re
                assert args['sandboxPolicy']['networkAccess'] is False
                text = args['input'][1]['text']
                n = int(re.search(r'Controller request: next[.] One Profile O revision v(\d+)', text)[1])
                assert n in (10, 11)
                ledger = "doc/claim-proof-obligation-ledger.org"
                test = "test/gesso/assurance/operational_store_custody_test.clj"
                with open(test, "a") as f:
                    f.write(f"\n;; fixture {n}\n")
                with open(ledger, "a") as f:
                    f.write(f"\n* v{n} — fixture\n- simulated change\n")
                reply(msg, turn=dict(id="edit", status="inProgress"))
                scope = dict(threadId=item["id"], turnId="edit")
                report = dict(status="ready", body="Fixture change.", subject=f"Exercise terminal (v{n})",
                              files=[ledger, test], tests="Simulated gate.", next_task="Review.")
                send(method="thread/tokenUsage/updated", params=dict(scope, tokenUsage={"last":{"totalTokens":56}}))
                send(method="item/completed", params=dict(scope, item=dict(type="agentMessage",
                    id="report", phase="final_answer", text=json.dumps(report))))
                send(method="turn/completed", params=dict(threadId=item["id"], turn=dict(id="edit", status="completed")))
                continue
            assert mode == 'managed' and args['sandboxPolicy']['networkAccess'] is False
            assert args['approvalPolicy'] == 'never'
            assert 'one managed revision' in args['input'][0]['text']
            assert set(args['outputSchema']['required']) == {'status','body','subject','files','tests','next_task'}
            n = int(args['input'][1]['text'])
            assert n == 10
            reply(msg, turn=dict(id='edit', status='inProgress'))
            scope = dict(threadId=item['id'], turnId='edit')
            send(method='thread/tokenUsage/updated', params=dict(scope, tokenUsage={'last':{'totalTokens':56}}))
            report = dict(status='blocked', body='need decision', subject='', files=[], tests='', next_task='')
            send(method='item/completed', params=dict(scope, item=dict(
                type='agentMessage', id='final', text=json.dumps(report), phase='final_answer')))
            send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(id='edit',status='completed')))
            continue
        assert args['sandboxPolicy'] == dict(type='readOnly', networkAccess=False)
        assert args['approvalPolicy'] == 'never'
        turn = str(index)
        scope = dict(threadId=item['id'], turnId=turn)
        def delta(text, **extra):
            send(method='item/agentMessage/delta', params=dict(scope, itemId='answer', delta=text, **extra))
        delta('wrong thread', threadId='other')
        delta('wrong turn', turnId='old')
        send(method='item/reasoning/textDelta', params=dict(scope, delta='hidden'))
        delta('Answer ')
        reply(msg, turn=dict(id=turn, status='inProgress'))
        if mode == 'lost':
            sys.exit()
        assert 'discussion only' in args['input'][0]['text']
        body = args['input'][1]['text']
        if mode in ("quota", "context") and not index:
            info = "usageLimitExceeded" if mode == "quota" else "contextWindowExceeded"
            error = dict(message="usage limit reached", codexErrorInfo=info)
            send(method="turn/completed", params=dict(threadId=item["id"], turn=dict(
                id=turn, status="failed", error=error)))
            continue
        if mode == "compact" and body == "compact":
            send(method='item/completed', params=dict(scope, item=dict(
                type='contextCompaction', id='compact')))
        if 'and stage ' in body:
            body = body.rsplit('and stage ', 1)[1][:64]
        if mode == 'interrupt' and body == 'interrupt':
            send(method='item/started', params=dict(scope, item=dict(type='agentMessage', id='start')))
            interrupt = read()
            assert interrupt['method'] == 'turn/interrupt' and interrupt['params'] == scope
            send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(
                id='stale',status='interrupted')))
            send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(
                id=turn,status='interrupted')))
            reply(interrupt)
            continue
        if 'outputSchema' in args:
            assert set(args['outputSchema']['required']) == {'status', 'stage', 'note'}
            note = dict(status='blocked' if body == 'blocked' else 'read', stage=body, note='receipt')
            for i in range({'absent': 0, 'duplicate': 2}.get(body, 1)):
                send(method='item/completed', params=dict(scope, item=dict(
                    type='agentMessage', id=str(i), text=json.dumps(note), phase='final_answer')))
            send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(
                id=turn, status='completed')))
            continue
        delta(body)
        send(method='item/completed', params=dict(scope, item=dict(
            type='agentMessage', id='answer', text='Answer '+body+'!')))
        send(method='item/started', params=dict(scope, item=dict(
            type='commandExecution', id='cmd', command='git status')))
        send(method='item/completed', params=dict(scope, item=dict(
            type='commandExecution', id='cmd', status='completed', aggregatedOutput='hidden')))
        send(method='item/completed', params=dict(scope, item=dict(
            type='agentMessage', id='final', text='Final\x1b[0m')))
        send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(id='old',status='failed')))
        send(method='turn/completed', params=dict(threadId=item['id'], turn=dict(
            id=turn, status='failed' if mode == 'failed' else 'completed')))
assert not sys.stdin.read()
"""


class Lifecycle(unittest.IsolatedAsyncioTestCase):
    def setUp(self):
        root = tempfile.TemporaryDirectory()
        self.addCleanup(root.cleanup)
        self.root = Path(root.name)
        self.events = []

    def session(self, mode, thread=None):
        return Session(self.root, thread, notify=self.events.append,
                       command=(sys.executable, "-c", PEER, mode),
                       timeout=.2 if mode == "timeout" else 3)

    async def test_terminal_pause_waits_for_matching_interruption_and_drains_reply(self):
        import os
        import pty
        from unittest.mock import patch
        import codex_chat
        from codex_server import TurnInterrupted

        master, slave = pty.openpty()
        self.addCleanup(os.close, master)
        async with self.session("interrupt") as session:
            with os.fdopen(slave) as terminal, patch.object(sys, "stdin", terminal), \
                 codex_chat.BatchControls(session) as control:
                def display(method, data):
                    if method == "item/started":
                        os.write(master, b"/pause\n")
                with self.assertRaises(TurnInterrupted):
                    await asyncio.wait_for(session.discuss("interrupt", display), 3)
                self.assertTrue(control.pause)
            events = []
            await session.discuss("after", lambda method, data: events.append(method))
            self.assertIn("item/completed", events)

    async def test_start_and_resume(self):
        for thread in (None, "session-1"):
            async with self.session("ok", thread) as session:
                self.assertEqual("session-1", session.thread)
                self.assertEqual("notice", self.events.pop()["method"])
            self.assertEqual(0, session.process.returncode)
            await session.close()
            with self.assertRaises(ServerError):
                await session.__aenter__()

    async def test_refuse_and_reap(self):
        for mode in ("checkout", "wrong", "missing", "network", "active",
                     "exit", "mismatch", "broken", "timeout"):
            with self.subTest(mode=mode):
                session = self.session(mode, "session-1")
                with self.assertRaises(asyncio.TimeoutError if mode == "timeout" else ServerError) as ctx:
                    async with session:
                        self.fail("Unexpected session")
                self.assertNotIn("private text", str(ctx.exception))
                self.assertIsNotNone(session.process.returncode)
                self.assertIsNone(session.thread)

    async def test_failed_or_lost_turn_does_not_wait_forever(self):
        for mode in ("failed", "lost"):
            with self.subTest(mode=mode):
                async with self.session(mode) as session:
                    with self.assertRaises(ServerError):
                        await asyncio.wait_for(session.discuss("question", lambda *_: None), 3)

    async def test_reading_checkpoint(self):
        from unittest.mock import patch
        import codex_chat

        stages = [("first", "a", "a"), ("second", "b", "wrong")]
        with patch.object(codex_chat, "STATE", self.root):
            async with self.session("chat", "session-1") as session:
                with self.assertRaisesRegex(RuntimeError, "Unconfirmed"):
                    await codex_chat.onboard(session, stages)
                self.assertEqual(5, session._serial)
            async with self.session("chat", "session-1") as session:
                stages[1] = ("second", "b", "b")
                await codex_chat.onboard(session, stages)
                self.assertEqual(4, session._serial)
                await codex_chat.onboard(session, stages)
                self.assertEqual(4, session._serial)
                stages[0] = ("first", "c", "c")
                await codex_chat.onboard(session, stages)
                self.assertEqual(5, session._serial)
                for response in ("blocked", "absent", "duplicate"):
                    with self.assertRaises(RuntimeError):
                        await codex_chat.onboard(session, [("first", response, response)])
                await codex_chat.onboard(session, stages)
                self.assertEqual(10, session._serial)

    async def test_edit_then_read_only_on_same_connection(self):
        import codex_chat
        async with self.session("managed") as session:
            report, cost = await codex_chat.edit_report(session, "10")
            self.assertEqual(("blocked", 56), (report["status"], cost))
            events = []
            await session.discuss("after", lambda method, data: events.append(method))
            self.assertIn("item/agentMessage/delta", events)
            self.assertEqual("session-1", session.thread)

    def test_terminal(self):
        from unittest.mock import patch
        from contextlib import redirect_stdout
        import io
        import codex_chat

        output = io.StringIO()
        session = self.session("chat", "session-1")
        with patch.object(codex_chat, "STATE", self.root), redirect_stdout(output), \
             patch.object(codex_chat, "Session", return_value=session), \
             patch("builtins.input", side_effect=["/help", "/status", "/run 0", "", "one", "two", "/quit"]):
            asyncio.run(codex_chat.chat("session-1", [("intro", "a", "a")]))
        text = output.getvalue()
        self.assertLess(text.index("receipt"), text.index("Unknown command"))
        self.assertIn("Unknown command", text)
        self.assertIn("Thread session-1", text)
        self.assertEqual(2, text.count("Answer "))
        self.assertIn("Answer one!", text)
        self.assertIn("Answer two!", text)
        self.assertEqual(2, text.count("Final"))
        self.assertIn("git status", text)
        for unexpected in ("hidden", "wrong", "\x1b"):
            self.assertNotIn(unexpected, text)
        self.assertEqual(0, session.process.returncode)

    async def test_usage_retry_distinguishes_context_errors(self):
        import codex_chat as chat
        from unittest.mock import patch
        with patch.object(chat.asyncio, "sleep") as sleep:
            async with self.session("quota") as session:
                session.wait = True
                await chat.retry_read_only(session, lambda: session.discuss("one", lambda *_: None))
                sleep.assert_awaited_once_with(900)
            async with self.session("context") as session:
                session.wait = True
                with self.assertRaises(ServerError):
                    await chat.retry_read_only(session, lambda: session.discuss("one", lambda *_: None))
                self.assertEqual(1, sleep.await_count)

    async def test_archive_and_compaction_scope(self):
        import codex_chat as chat
        from types import SimpleNamespace
        from codex_history import Conversation
        from unittest.mock import patch
        import json
        stages = [("onboarding 1/1", "plan", "plan"), ("ownership", "owner", "owner")]
        with patch.object(chat, "STATE", self.root):
            async with self.session("compact") as session:
                session.archive = Conversation(SimpleNamespace(root=self.root), session.thread)
                session.observe = lambda method, data: chat.observe(session, method, data)
                await chat.onboard(session, stages)
                for i in range(5):
                    chat.record(session, "question", text=str(i))
                await session.discuss("compact", lambda *_: None)
                self.assertTrue(chat.restore_marker(session).exists())
                await chat.onboard(session, stages)
                self.assertFalse(chat.restore_marker(session).exists())
                self.assertEqual(["2", "3", "4"], session.archive.recent())
                content = session.archive.path.read_text()
                for hidden in ("wrong thread", "wrong turn", "hidden", "aggregatedOutput"):
                    self.assertNotIn(hidden, content)
                self.assertIn("Answer compact!", content)
                self.assertEqual(["onboarding 1/1", "ownership", "ownership", "Recent operator direction"],
                                 [r["stage"] for r in map(json.loads, content.splitlines())
                                  if r["kind"] == "reading"])
                self.assertEqual(0o600, session.archive.path.stat().st_mode & 0o777)
                self.assertFalse((self.root / "latest.json").exists())

    def test_reject_invalid_id_before_start(self):
        with self.assertRaises(ValueError):
            self.session("ok", "../other")


if __name__ == "__main__":
    unittest.main()
