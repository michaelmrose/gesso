"""Exercise two independent Codex clients on one isolated App Server thread."""
import json
import os
import re
from pathlib import Path
import secrets
import socket
import subprocess
import tempfile
import threading
import time
import unittest
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

from codex_native import Remote
from websockets.sync.client import connect


class Responses(BaseHTTPRequestHandler):
    """Only the Responses API is simulated. Never generate tools or use credentials."""

    def log_message(self, *args):
        pass

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        items = request["input"]
        messages = [part["text"] for item in items if item.get("role") == "user"
                    for part in item["content"] if part["type"] == "input_text"]
        reply = {"one": "FirstDone", "two": "SecondDone", "redirect": "DirectionChanged",
                 "seed": "SeedReceived", "operator": "OperatorReceived",
                 "supervisor": "SupervisorReceived"}.get(messages[-1] if messages else "", "Other")
        if messages:
            marker = re.search(r"Return status read and stage ([0-9a-f]{64}) only", messages[-1])
            if marker:
                reply = json.dumps(dict(status="read", stage=marker[1], note="Fixture receipt"))
            edit = re.match(r"Controller request: next. Native local revision v(\d+) ", messages[-1])
            if edit and hasattr(self.server, "checkout"):
                number = edit[1]
                paths = ["test/fixture.clj", "doc/claim-proof-obligation-ledger.org"]
                files = list(zip(paths, [f"; v{number}\n", f"* v{number} Fixture\n- test\n"]))
                if self.server.partial_edit.is_set():
                    files = files[:1]
                elif "Resume this same revision after interruption." in messages[-1]:
                    files = files[1:]
                for path, text in files:
                    with (self.server.checkout / path).open("a") as output:
                        output.write(text)
                if self.server.hold_edit.is_set():
                    self.server.edited.set()
                    if not self.server.release_edit.wait(40):
                        return
                reply = json.dumps(dict(status="ready", files=paths, subject=f"Fixture (v{number})",
                                        body="Fixture", tests="Simulated", next_task="Review"))
        if reply == "SupervisorReceived":
            history = json.dumps(items)
            if not all(mark in history for mark in ("SeedReceived", "OperatorReceived")):
                reply = "MissingHistory"
        if messages and messages[-1] == "hold":
            self.server.active.set()
            if not self.server.release.wait(15):
                return
        usage = dict(input_tokens=80, input_tokens_details=dict(cached_tokens=30),
                     output_tokens=20, output_tokens_details=dict(reasoning_tokens=5),
                     total_tokens=100)
        if messages and "RequireMedium" in messages[-1]:
            if (request.get("reasoning") or {}).get("effort") != "medium":
                reply = "Wrong effort"
        key = secrets.token_hex(8)
        events = [
            ("response.created", dict(response=dict(id="resp_" + key, status="in_progress"))),
            ("response.output_item.done", dict(item=dict(
                type="message", role="assistant", id="msg_" + key, phase="final_answer",
                content=[dict(type="output_text", text=reply)]))),
            ("response.completed", dict(response=dict(id="resp_" + key, status="completed", usage=usage)))]
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        for event, fields in events:
            data = json.dumps(dict(type=event, **fields))
            try:
                self.wfile.write(f"event: {event}\ndata: {data}\n\n".encode())
            except (BrokenPipeError, ConnectionResetError):
                return  # An interrupted request can close before release.


def fixture_home():
    # Codex refuses to install PATH helpers beneath the system temp directory.
    cache = Path.home() / ".cache" / "gesso-test"
    cache.mkdir(parents=True, exist_ok=True, mode=0o700)
    return tempfile.TemporaryDirectory(dir=cache)


def operator_turn(remote, thread):
    return remote.call("turn/start", threadId=thread, clientUserMessageId="operator",
                       input=[dict(type="text", text="operator")])["turn"]["id"]


class SharedThread(unittest.TestCase):
    def setUp(self):
        tmp = fixture_home()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name).resolve()
        http = ThreadingHTTPServer(("127.0.0.1", 0), Responses)
        self.http = http
        http.active = threading.Event()
        http.release = threading.Event()
        self.addCleanup(http.server_close)
        threading.Thread(target=http.serve_forever, daemon=True).start()
        self.addCleanup(http.shutdown)
        # Do not inherit login state, provider secrets, hooks or the real checkout.
        token = secrets.token_hex(32)
        (root / "token").write_text(token)
        (root / "token").chmod(0o600)
        (root / "config.toml").write_text(f"""model_provider = "fixture"
model = "gpt-5.4"
project_doc_max_bytes = 0
check_for_update_on_startup = false
[projects.{json.dumps(str(root))}]
trust_level = "trusted"
[model_providers.fixture]
name = "Fixture"
base_url = "http://127.0.0.1:{http.server_port}/v1"
wire_api = "responses"
""")
        env = dict(HOME=str(root), CODEX_HOME=str(root), PATH=os.environ["PATH"],
                   TERM="xterm-256color", LANG="C.UTF-8")
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            self.url = f"ws://127.0.0.1:{sock.getsockname()[1]}"
        server = subprocess.Popen(["codex", "app-server", "--listen", self.url,
                                   "--ws-auth", "capability-token", "--ws-token-file",
                                   str(root / "token")], cwd=root, env=env)
        self.addCleanup(self.stop_server, server)
        deadline = time.monotonic() + 10
        while True:
            try:
                self.ws = connect(self.url, proxy=None, open_timeout=3, close_timeout=1,
                                  additional_headers={"Authorization": "Bearer " + token})
                break
            except ConnectionRefusedError:
                if server.poll() is not None or time.monotonic() >= deadline:
                    raise
                time.sleep(.05)
        self.addCleanup(self.ws.close)
        self.pending = []
        self.rpc("initialize", clientInfo=dict(name="gesso", version="1"))
        self.ws.send(json.dumps(dict(method="initialized")))
        self.thread = self.rpc("thread/start", cwd=str(root), sandbox="read-only",
                               approvalPolicy="never", ephemeral=False)["thread"]["id"]
        self.token = token
        self.addCleanup(self.http.release.set)

    @staticmethod
    def stop_server(server):
        server.terminate()
        try:
            server.wait(5)
        except subprocess.TimeoutExpired:
            server.kill()
            server.wait()

    def rpc(self, method, **params):
        request = secrets.token_hex(8)
        self.ws.send(json.dumps(dict(method=method, id=request, params=params)))
        deadline = time.monotonic() + 15
        while True:
            msg = json.loads(self.ws.recv(deadline - time.monotonic()))
            if "id" in msg:
                self.assertEqual(request, msg["id"])
                self.assertNotIn("error", msg)
                return msg["result"]
            self.pending.append(msg)

    def completed(self, expected=None, status="completed"):
        deadline = time.monotonic() + 15
        started = None
        while True:
            msg = self.pending.pop(0) if self.pending else json.loads(
                self.ws.recv(deadline - time.monotonic()))
            params = msg.get("params", {})
            if params.get("threadId") != self.thread:
                continue
            if msg["method"] == "turn/started":
                self.assertIsNone(started)
                started = params["turn"]["id"]
            if msg["method"] == "turn/completed":
                turn = params["turn"]
                self.assertEqual(status, turn["status"], turn.get("error"))
                self.assertEqual(started, turn["id"])
                if expected:
                    self.assertEqual(expected, started)
                return started

    def submit(self, text):
        turn = self.rpc("turn/start", threadId=self.thread, input=[dict(type="text", text=text)])
        return self.completed(turn["turn"]["id"])

    def latest(self):
        page = self.rpc("thread/turns/list", threadId=self.thread, limit=1, itemsView="full")
        return page["data"][0]

    def drive(self, prompts, previous, during=None):
        """Prototype only. Count uncontested turns, never claim verified revisions."""
        accepted = []
        for prompt in prompts:
            thread = self.rpc("thread/read", threadId=self.thread)["thread"]
            if thread["status"]["type"] != "idle" or self.latest()["id"] != previous:
                break
            marker = secrets.token_hex(16)
            turn = self.rpc("turn/start", threadId=self.thread, clientUserMessageId=marker,
                            input=[dict(type="text", text=prompt)])["turn"]["id"]
            if during:
                during(turn)
            self.completed(turn)
            saved = self.latest()
            senders = [item.get("clientId") for item in saved["items"]
                       if item["type"] == "userMessage"]
            if (saved["id"] != turn or saved["status"] != "completed"
                    or saved["itemsView"] != "full" or senders != [marker]):
                break
            accepted.append(turn)
            previous = turn
        return accepted

    def attach(self):
        ws = connect(self.url, proxy=None, open_timeout=3, close_timeout=1,
                     additional_headers={"Authorization": "Bearer " + self.token})
        self.addCleanup(ws.close)
        remote = Remote(ws)
        info = remote.call("thread/resume", threadId=self.thread, excludeTurns=True)["thread"]
        self.assertEqual(self.thread, info["id"])
        return remote

    def check_reply(self, remote, turn, text, offset=0):
        # A history read alone would miss broken live delivery to the operator.
        deadline = time.monotonic() + 10
        while True:
            msg = remote.completed.popleft() if remote.completed else remote.receive(deadline)
            params = msg.get("params", {})
            if (msg.get("method") == "turn/completed" and params["threadId"] == self.thread
                    and params["turn"]["id"] == turn):
                self.assertEqual("completed", params["turn"]["status"])
                break
        saved = remote.call("thread/turns/list", threadId=self.thread, limit=offset + 1,
                            itemsView="full")["data"][offset]
        self.assertEqual((turn, "completed"), (saved["id"], saved["status"]))
        self.assertIn(text, [i.get("text") for i in saved["items"]
                             if i["type"] == "agentMessage"])
        return saved

    def discuss(self, operator):
        manual = operator_turn(operator, self.thread)
        self.completed(manual)
        saved = self.check_reply(operator, manual, "OperatorReceived")
        self.assertEqual(["operator"], [i["clientId"] for i in saved["items"]
                                        if i["type"] == "userMessage"])
        return manual

    def test_interrupt_discuss_continue_and_steer(self):
        self.submit("seed")
        operator = self.attach()
        # Hold a real server request open so the interrupt cannot race a fast reply.
        interrupted = self.rpc("turn/start", threadId=self.thread,
                               input=[dict(type="text", text="hold")])["turn"]["id"]
        self.assertTrue(self.http.active.wait(8))
        self.rpc("turn/interrupt", threadId=self.thread, turnId=interrupted)
        self.completed(interrupted, "interrupted")
        self.http.release.set()
        manual = self.discuss(operator)
        # No automatic continuation past an intervening operator turn.
        self.assertEqual([], self.drive(["unexpected"], interrupted))
        accepted = self.drive(["one", "two"], manual)
        self.assertEqual(2, len(set(accepted)))
        self.check_reply(operator, accepted[0], "FirstDone", offset=1)
        self.check_reply(operator, accepted[1], "SecondDone")

        self.http.active.clear()
        self.http.release.clear()

        def intervene(turn):
            self.assertTrue(self.http.active.wait(8))
            self.assertEqual(turn, self.latest()["id"])
            operator.call("turn/steer", threadId=self.thread, expectedTurnId=turn,
                          clientUserMessageId="operator-steer",
                          input=[dict(type="text", text="redirect")])
            self.http.release.set()

        self.assertEqual([], self.drive(["hold", "unexpected"], accepted[-1], intervene))
        last = self.latest()
        self.check_reply(operator, last["id"], "DirectionChanged")
        messages = [i for i in last["items"] if i["type"] == "userMessage"]
        self.assertEqual(["hold", "redirect"], [i["content"][0]["text"] for i in messages])
        self.assertEqual("operator-steer", messages[1]["clientId"])
        self.assertNotEqual(messages[0]["clientId"], messages[1]["clientId"])

    def test_client_resume_and_bidirectional_visibility(self):
        seed = self.submit("seed")
        operator = self.attach()
        manual = self.discuss(operator)
        driven = self.submit("supervisor")
        self.check_reply(operator, driven, "SupervisorReceived")
        self.assertEqual(3, len({seed, manual, driven}))
        snapshot = self.rpc("thread/read", threadId=self.thread, includeTurns=True)["thread"]
        self.assertEqual([seed, manual, driven], [t["id"] for t in snapshot["turns"]])


if __name__ == "__main__":
    unittest.main()
