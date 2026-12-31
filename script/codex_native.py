"""Launch native Codex and reconnect to the exact thread saved for this checkout."""
import argparse
import collections
import contextlib
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import secrets
import signal
import subprocess
import sys
import tempfile
import time
import uuid

try:
    from websockets import __version__
    from websockets.sync.client import connect
    from websockets.exceptions import WebSocketException
    if int(__version__.split(".")[0]) < 15:
        raise ImportError
except ImportError:
    sys.exit("Native sessions require Python websockets 15 or later.")


def checkout_state():
    root = Path(subprocess.check_output(["git", "rev-parse", "--show-toplevel"],
                                        text=True).strip()).resolve()
    os.chdir(root)
    key = hashlib.sha256(os.fsencode(root)).hexdigest()
    cache = Path(os.getenv("XDG_CACHE_HOME") or Path.home() / ".cache")
    state = cache.resolve() / "gesso" / "native" / key
    if state.is_relative_to(root):
        raise RuntimeError("Keep the native session cache outside this checkout")
    state.mkdir(mode=0o700, parents=True, exist_ok=True)
    if state.is_symlink() or state.stat().st_uid != os.getuid() or state.stat().st_mode & 0o077:
        raise RuntimeError("Expected a private session directory: " + str(state))
    return state


def save(path, data):
    with tempfile.NamedTemporaryFile(dir=path.parent, mode="w", delete=False) as output:
        json.dump(data, output)
    os.replace(output.name, path)


class Remote:
    def __init__(self, ws):
        self.ws = ws
        self.completed = collections.deque(maxlen=16)
        self.call("initialize", clientInfo={"name": "gesso_native", "version": "1"})
        ws.send(json.dumps({"method": "initialized"}))

    def call(self, method, **params):
        key = secrets.token_hex(12)
        self.ws.send(json.dumps(dict(id=key, method=method, params=params)))
        deadline = time.monotonic() + 10
        while True:
            msg = json.loads(self.ws.recv(deadline - time.monotonic()))
            if msg.get("method") == "turn/completed":
                self.completed.append(msg)
            if msg.get("id") == key:
                if "error" in msg:
                    raise RuntimeError(msg["error"]["message"])
                return msg["result"]

    def read(self, thread):
        info = self.call("thread/read", threadId=thread, includeTurns=False)["thread"]
        if info["id"] != thread or Path(info["cwd"]).resolve() != Path.cwd():
            raise RuntimeError("Codex thread belongs to a different checkout")
        return info

    def remember(self, state, thread):
        self.read(thread)
        try:
            turns = self.call("thread/turns/list", threadId=thread, limit=1)["data"]
        except RuntimeError as exc:
            if "not materialized yet" in str(exc):
                return
            raise
        if turns:
            save(state / "saved.json", dict(checkout=str(Path.cwd()), thread=thread))


def address(port):
    return f"ws://127.0.0.1:{port}"


def connection(port, token):
    return connect(address(port), proxy=None, open_timeout=3, close_timeout=1,
                   additional_headers={"Authorization": "Bearer " + token})


def stop(process):
    if process.poll() is None:
        process.terminate()
        try:
            process.wait(5)
        except subprocess.TimeoutExpired:
            process.kill()
            process.wait()


@contextlib.contextmanager
def app_server(state):
    token = secrets.token_hex(32)
    with tempfile.TemporaryDirectory(dir=state) as run:
        private = Path(run) / "token"
        private.write_text(token)
        private.chmod(0o600)
        cmd = ["codex", "app-server", "--listen", address(0), "--ws-auth",
               "capability-token", "--ws-token-file", str(private)]
        with (state / "server.log").open("w") as log:
            server = subprocess.Popen(cmd, stdin=subprocess.DEVNULL, stdout=log,
                                      stderr=subprocess.STDOUT, start_new_session=True)
        try:
            deadline = time.monotonic() + 15
            while True:
                if server.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError(f"App Server unavailable. Inspect {log.name}")
                match = re.search(rb"listening on: ws://127[.]0[.]0[.]1:(\d+)",
                                  Path(log.name).read_bytes())
                if match:
                    port = int(match[1])
                    break
                time.sleep(.05)
            with connection(port, token) as ws:
                yield Remote(ws), port, token
        finally:
            stop(server)


def saved(state):
    path = state / "saved.json"
    if path.exists():
        data = json.loads(path.read_text())
        if data["checkout"] != str(Path.cwd()):
            raise RuntimeError("Saved checkout identity mismatch")
        return str(uuid.UUID(data["thread"]))


def status(state, lock):
    result = dict(checkout=str(Path.cwd()), saved=saved(state), status="closed")
    try:
        fcntl.flock(lock, fcntl.LOCK_SH | fcntl.LOCK_NB)
    except BlockingIOError:
        path = state / "live.json"
        if path.exists():
            live = json.loads(path.read_text())
            with connection(live["port"], live["token"]) as ws:
                info = Remote(ws).read(live["thread"])
            result.update(thread=info["id"], status=info["status"]["type"],
                          model=info.get("model"), effort=info.get("reasoningEffort"))
        else:
            result["status"] = "starting"
    print(json.dumps(result, indent=2))


def receipt(turn, marker, prompt, digest):
    if turn["status"] != "completed" or turn.get("itemsView") != "full":
        raise RuntimeError(f"Reading ended without a complete turn: {turn.get('error')}")
    users = [i for i in turn["items"] if i["type"] == "userMessage"]
    answers = [i["text"] for i in turn["items"] if i["type"] == "agentMessage"
               and i.get("phase") != "commentary"]
    if (len(users) != 1 or users[0].get("clientId") != marker or len(answers) != 1
            or [part.get("text") for part in users[0]["content"]] != [prompt]):
        raise RuntimeError("Unexpected operator input or ambiguous reading reply")
    answer = json.loads(answers[0])
    if (not isinstance(answer, dict) or answer.get("status") != "read" or answer.get("stage") != digest
            or not isinstance(answer.get("note"), str) or not answer["note"].strip()):
        raise RuntimeError("Missing or blocked reading acknowledgment")


def read_stage(remote, thread, prompt, digest):
    from codex_next import READ_SCHEMA
    if remote.read(thread)["status"]["type"] != "idle":
        raise RuntimeError("Reading requires an idle conversation")
    marker = secrets.token_hex(16)
    result = remote.call("turn/start", threadId=thread, clientUserMessageId=marker,
                         input=[dict(type="text", text=prompt)], outputSchema=READ_SCHEMA,
                         approvalPolicy="never", sandboxPolicy=dict(type="readOnly", networkAccess=False))
    turn = result["turn"]["id"]
    deadline = time.monotonic() + 900
    while True:
        msg = remote.completed.popleft() if remote.completed else json.loads(
            remote.ws.recv(deadline - time.monotonic()))
        params = msg.get("params", {})
        if msg.get("method") != "turn/completed" or params.get("threadId") != thread:
            continue
        if params["turn"]["id"] != turn:
            raise RuntimeError("Unexpected turn during reading")
        if params["turn"]["status"] != "completed":
            raise RuntimeError(f"Reading stopped: {params['turn'].get('error')}")
        break
    page = remote.call("thread/turns/list", threadId=thread, limit=1, itemsView="full")
    if not page["data"] or page["data"][0]["id"] != turn:
        raise RuntimeError("Reading turn changed")
    receipt(page["data"][0], marker, prompt, digest)
    return turn


def onboard(remote, state, thread, stages):
    path = state / f"reading-{thread}.json"
    known = json.loads(path.read_text()) if path.exists() else {}
    progress = {key: known[key] for key, digest, _ in stages
                if known.get(key, {}).get("digest") == digest}
    save(path, progress)
    print(f"Thread {thread}: {len(progress)}/{len(stages)} stages already acknowledged.", flush=True)
    for index, (key, digest, prompt) in enumerate(stages, 1):
        if key in progress:
            continue
        print(f"Reading {index}/{len(stages)}: {key}", flush=True)
        try:
            turn = read_stage(remote, thread, prompt, digest)
        finally:
            remote.remember(state, thread)
        progress[key] = dict(digest=digest, turn=turn)
        save(path, progress)


def launch(state, resume, stages):
    target = None
    if resume is not None:
        target = str(uuid.UUID(resume)) if resume else saved(state)
        if not target:
            raise RuntimeError("No saved thread for this checkout. Start with bb codex:native")
    live = state / "live.json"
    live.unlink(missing_ok=True)
    with app_server(state) as (remote, port, token):
        cmd = ["codex"]
        if target:
            remote.read(target)
            resumed = remote.call("thread/resume", threadId=target, excludeTurns=True)
            if resumed["thread"]["id"] != target or Path(resumed["cwd"]).resolve() != Path.cwd():
                raise RuntimeError("Unexpected resume identity")
        elif stages:
            created = remote.call("thread/start", cwd=str(Path.cwd()), ephemeral=False)
            target = str(uuid.UUID(created["thread"]["id"]))
            remote.read(target)
        if stages:
            print(f"Resume interrupted reading with bb codex:native --resume {target} --context full",
                  flush=True)
            save(live, dict(port=port, token=token, thread=target))
            try:
                onboard(remote, state, target, stages)
            finally:
                live.unlink(missing_ok=True)
        if target:
            cmd.extend(["resume", target])
        cmd.extend(["--remote", address(port), "--remote-auth-token-env", "GESSO_NATIVE_TOKEN"])
        terminal = subprocess.Popen(cmd, env=dict(os.environ, GESSO_NATIVE_TOKEN=token))
        selected = target
        try:
            if selected:
                save(live, dict(port=port, token=token, thread=selected))
            while terminal.poll() is None:
                try:
                    event = json.loads(remote.ws.recv(.4))
                except TimeoutError:
                    continue
                params = event.get("params", {})
                if (selected and event.get("method") == "thread/status/changed"
                        and params.get("threadId") == selected
                        and params.get("status", {}).get("type") == "idle"):
                    remote.remember(state, selected)
                if event.get("method") != "thread/started":
                    continue
                info = event["params"]["thread"]
                if info.get("ephemeral") or info.get("parentThreadId") or info.get("threadSource") != "user":
                    continue
                thread = str(uuid.UUID(info["id"]))
                # Keep one selected conversation per launch. Background threads
                # and native /new must never silently retarget a supervisor.
                if selected:
                    continue
                remote.read(thread)
                selected = thread
                save(live, dict(port=port, token=token, thread=thread))
            return terminal.returncode
        finally:
            live.unlink(missing_ok=True)
            stop(terminal)
            if selected:
                remote.remember(state, selected)
                print("App Server stopped. Use bb codex:native --status to see the saved thread.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--status", action="store_true")
    group.add_argument("--resume", nargs="?", const="", metavar="ID")
    group.add_argument("--preview", action="store_true")
    parser.add_argument("--context", choices=["full"])
    parser.add_argument("--include", action="append", default=[])
    args = parser.parse_args()
    if (args.status and args.context) or (args.include and not (args.preview or args.context)):
        parser.error("Use --include with --preview or --context full, and --status alone.")
    state = checkout_state()
    with (state / "lock").open("a") as lock:
        if args.status:
            return status(state, lock)
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise RuntimeError("Native Codex already running here. Use bb codex:native --status")

        def interrupted(signum, frame):
            raise SystemExit(128 + signum)

        for sig in (signal.SIGTERM, signal.SIGHUP):
            signal.signal(sig, interrupted)
        stages = []
        if args.preview or args.context:
            from codex_chat import prepare
            from codex_next import enter_checkout
            enter_checkout()
            stages = prepare(args.include, local=True)
            size = sum(len(prompt.encode()) for _, _, prompt in stages)
            print(f"{len(stages)} reading stages, {size:,} bytes. Full reading uses model allowance.",
                  file=sys.stderr, flush=True)
            if args.preview:
                for _, _, prompt in stages:
                    print(prompt)
                return
        return launch(state, args.resume, stages)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, RuntimeError, KeyError, WebSocketException,
            subprocess.CalledProcessError) as exc:
        sys.exit(f"Native Codex: {exc}")
