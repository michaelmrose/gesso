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

    def test_reject_invalid_id_before_start(self):
        with self.assertRaises(ValueError):
            self.session("ok", "../other")


if __name__ == "__main__":
    unittest.main()
