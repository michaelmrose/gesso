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
import shlex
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
        output.flush()
        os.fsync(output.fileno())
    os.replace(output.name, path)
    fd = os.open(path.parent, os.O_DIRECTORY)
    try:
        os.fsync(fd)
    finally:
        os.close(fd)


class Remote:
    def __init__(self, ws):
        self.ws = ws
        self.usage = None
        self.archive = None
        self.completed = collections.deque(maxlen=16)
        self.call("initialize", clientInfo={"name": "gesso_native", "version": "1"})
        ws.send(json.dumps({"method": "initialized"}))

    def receive(self, deadline):
        msg = json.loads(self.ws.recv(deadline - time.monotonic()))
        if self.usage:
            self.usage.observe(msg)
        return msg

    def call(self, method, **params):
        key = secrets.token_hex(12)
        self.ws.send(json.dumps(dict(id=key, method=method, params=params)))
        deadline = time.monotonic() + 10
        while True:
            msg = self.receive(deadline)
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
            if self.archive:
                self.archive(thread, turns[0]["id"])


def archiver(state, port, token):
    from codex_history import NativeArchive
    from codex_next import companion, git

    root = companion("gessohistory")
    if not root:
        print("No local Gessohistory. Using Codex history only.", flush=True)
        return None
    branch = git("branch", "--show-current")

    def sync(thread, latest):
        status = state / f"archive-{thread}.json"
        try:
            archive = NativeArchive(root, branch, thread)
            if archive.turn_path(latest).is_file() and status.exists():
                return
            # An oversized tool result or interrupted export must not close the
            # launcher's control connection or interrupt the operator's session.
            with connection(port, token, max_size=32 * 1024 * 1024) as ws:
                reader = Remote(ws)
                reader.read(thread)
                archive.sync(reader, save)
            save(status, dict(path=str(archive.path), status="saved"))
        except (OSError, ValueError, KeyError, RuntimeError, WebSocketException,
                subprocess.CalledProcessError) as exc:
            save(status, dict(status="failed", error=str(exc)))
            print(f"Native transcript unavailable: {exc}", file=sys.stderr, flush=True)

    return sync


def address(port):
    return f"ws://127.0.0.1:{port}"


def connection(port, token, *, max_size=1024 * 1024):
    return connect(address(port), max_size=max_size, proxy=None, open_timeout=3, close_timeout=1,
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
                from codex_usage import windows
                remote = Remote(ws)
                info = remote.read(live["thread"])
                result["accountWindows"] = windows(remote)
            result.update(thread=info["id"], status=info["status"]["type"],
                          model=info.get("model"), effort=info.get("reasoningEffort"))
        else:
            result["status"] = "starting"
    try:
        paused = json.loads((state / "paused.json").read_text())
    except FileNotFoundError:
        pass
    else:
        result["pausedBatch"] = dict(thread=paused["thread"], completed=paused["completed"],
                                     remaining=paused["count"] - paused["completed"])
    try:
        batch = json.loads((state / "recovery.json").read_text())
    except FileNotFoundError:
        pass
    else:
        result["batchCheckpoint"] = {k: batch[k] for k in
                                     ("thread", "phase", "number", "completed", "count")}
    if result.get("thread"):
        try:
            waiting = json.loads((state / "waiting.json").read_text())
        except FileNotFoundError:
            pass
        else:
            if waiting["thread"] == result["thread"]:
                result["waitingForReset"] = waiting
    selected = result.get("thread") or result["saved"]
    if selected:
        archive = state / f"archive-{selected}.json"
        if archive.exists():
            result["lastArchive"] = json.loads(archive.read_text())
        report = state / f"usage-{selected}.json"
        if report.exists():
            result["lastOnboarding"] = json.loads(report.read_text())
    print(json.dumps(result, indent=2))


def check_input(turn, marker, prompt):
    users = [i for i in turn["items"] if i["type"] == "userMessage"]
    if (turn.get("itemsView") != "full" or len(users) != 1 or users[0].get("clientId") != marker
            or [part.get("text") for part in users[0]["content"]] != [prompt]):
        raise RuntimeError("Unexpected operator input")


def answer(turn, marker, prompt):
    if turn["status"] != "completed" or turn.get("itemsView") != "full":
        raise RuntimeError(f"Request ended without a complete turn: {turn.get('error')}")
    check_input(turn, marker, prompt)
    answers = [i["text"] for i in turn["items"] if i["type"] == "agentMessage"
               and i.get("phase") != "commentary"]
    if len(answers) != 1:
        raise RuntimeError("Ambiguous reply")
    return json.loads(answers[0])


def receipt(turn, marker, prompt, digest):
    result = answer(turn, marker, prompt)
    if (not isinstance(result, dict) or result.get("status") != "read" or result.get("stage") != digest
            or not isinstance(result.get("note"), str) or not result["note"].strip()):
        raise RuntimeError("Missing or blocked reading acknowledgment")


def read_stage(remote, thread, prompt, digest, options):
    from codex_next import READ_SCHEMA
    if remote.read(thread)["status"]["type"] != "idle":
        raise RuntimeError("Reading requires an idle conversation")
    marker = secrets.token_hex(16)
    result = remote.call("turn/start", threadId=thread, clientUserMessageId=marker, **options,
                         input=[dict(type="text", text=prompt)], outputSchema=READ_SCHEMA,
                         approvalPolicy="never", sandboxPolicy=dict(type="readOnly", networkAccess=False))
    turn = result["turn"]["id"]
    try:
        receipt(wait_for_turn(remote, thread, turn), marker, prompt, digest)
        return turn
    finally:
        remote.usage.finish_turn(turn)


def wait_for_turn(remote, thread, turn, timeout=900, *, allow_limit=False):
    deadline = time.monotonic() + timeout
    while True:
        msg = remote.completed.popleft() if remote.completed else remote.receive(deadline)
        params = msg.get("params", {})
        if msg.get("method") != "turn/completed" or params.get("threadId") != thread:
            continue
        if params["turn"]["id"] != turn:
            raise RuntimeError("Unexpected turn during request")
        if params["turn"]["status"] != "completed":
            error = params["turn"].get("error") or {}
            if (allow_limit and params["turn"]["status"] == "failed"
                    and error.get("codexErrorInfo") == "usageLimitExceeded"):
                break
            raise RuntimeError(f"Turn stopped: {params['turn'].get('error')}")
        break
    page = remote.call("thread/turns/list", threadId=thread, limit=1, itemsView="full")
    if not page["data"] or page["data"][0]["id"] != turn:
        raise RuntimeError("Latest turn changed")
    latest = page["data"][0]
    if latest["status"] != params["turn"]["status"]:
        raise RuntimeError("Turn status differs from completion event")
    return latest


def onboard(remote, state, thread, stages, *, model=None, effort=None, **limits):
    from codex_usage import ReadingUsage, windows
    path = state / f"reading-{thread}.json"
    known = json.loads(path.read_text()) if path.exists() else {}
    progress = {key: known[key] for key, digest, _ in stages
                if known.get(key, {}).get("digest") == digest}
    pending = [stage for stage in stages if stage[0] not in progress]
    print(f"Thread {thread}: {len(progress)}/{len(stages)} stages already acknowledged.", flush=True)
    if not pending:
        return True
    save(path, progress)
    info = remote.read(thread)
    options = {k: v for k, v in dict(model=model, effort=effort).items() if v}
    usage = ReadingUsage(thread, **limits)
    report = usage.report
    report.update(model=model or info.get("model"), effort=effort or info.get("reasoningEffort"),
                  pendingStages=len(pending), pendingBytes=sum(len(s[2].encode()) for s in pending),
                  before=windows(remote))
    output = state / f"usage-{thread}.json"

    def publish():
        report["seconds"] = round(time.monotonic() - usage.started, 2)
        save(output, report)

    publish()
    print(f"Reading with {report['model'] or 'default model'} "
          f"({report['effort'] or 'default effort'}). "
          f"{len(pending)} stages, {report['pendingBytes']:,} prompt bytes pending.",
          flush=True)
    print("Account windows before reading:", json.dumps(report["before"]), flush=True)
    remote.usage = usage
    try:
        for key, digest, prompt in pending:
            size = len(prompt.encode())
            reason = usage.pause_reason(size)
            if reason:
                report.update(status="paused", reason=reason, nextStage=key, nextBytes=size)
                return False
            print(f"Reading {len(progress)+1}/{len(stages)}: {key}", flush=True)
            report["stagesStarted"] += 1
            report["promptBytes"] += size
            publish()
            try:
                turn = read_stage(remote, thread, prompt, digest, options)
            finally:
                remote.remember(state, thread)
            progress[key] = dict(digest=digest, turn=turn)
            save(path, progress)
            report["pendingStages"] -= 1
            report["pendingBytes"] -= size
            publish()
            total = report["tokens"]
            if total:
                print(f"Measured {total['totalTokens']:,} tokens across "
                      f"{report['measuredStages']} stages so far.", flush=True)
        report["status"] = "complete"
        return True
    finally:
        remote.usage = None
        if report["status"] == "reading":
            report["status"] = "interrupted"
        publish()
        report["after"] = windows(remote)
        publish()
        print("Reading report", json.dumps(report), flush=True)


def resume_command(thread, options, includes):
    command = ["bb", "codex:native", "--resume", thread, "--context", "full"]
    for key, value in options.items():
        command.extend(["--" + key.replace("_", "-"), str(value)])
    for path in includes:
        command.extend(["--include", path])
    return shlex.join(command)


def launch(state, resume, stages, options, includes):
    target = None
    if resume is not None:
        target = str(uuid.UUID(resume)) if resume else saved(state)
        if not target:
            raise RuntimeError("No saved thread for this checkout. Start with bb codex:native")
    if stages and not target and options.get("max_bytes", 0):
        first = len(stages[0][2].encode())
        if first > options["max_bytes"]:
            raise RuntimeError(f"First stage needs {first} prompt bytes. Increase --max-bytes.")
    live = state / "live.json"
    live.unlink(missing_ok=True)
    with app_server(state) as (remote, port, token):
        remote.archive = archiver(state, port, token)
        cmd = ["codex"]
        if target:
            remote.read(target)
            resumed = remote.call("thread/resume", threadId=target, excludeTurns=True)
            if resumed["thread"]["id"] != target or Path(resumed["cwd"]).resolve() != Path.cwd():
                raise RuntimeError("Unexpected resume identity")
            remote.remember(state, target)
        elif stages:
            created = remote.call("thread/start", cwd=str(Path.cwd()), ephemeral=False)
            target = str(uuid.UUID(created["thread"]["id"]))
            remote.read(target)
        if stages:
            command = resume_command(target, options, includes)
            print(f"To resume after a saved turn: {command}", flush=True)
            save(live, dict(port=port, token=token, thread=target))
            try:
                if not onboard(remote, state, target, stages, **options):
                    print(f"Reading paused. Resume with: {command}", flush=True)
                    return 0
            finally:
                live.unlink(missing_ok=True)
        if target:
            cmd.extend(["resume", target])
        cmd.extend(["--remote", address(port), "--remote-auth-token-env", "GESSO_NATIVE_TOKEN"])
        terminal = subprocess.Popen(cmd, env=dict(os.environ, GESSO_NATIVE_TOKEN=token))
        selected = target
        try:
            if selected:
                save(live, dict(port=port, token=token, thread=selected,
                                ready=bool(stages), effort=options.get("effort"), model=options.get("model")))
            while terminal.poll() is None:
                try:
                    event = json.loads(remote.ws.recv(.4))
                except TimeoutError:
                    continue
                params = event.get("params", {})
                if (selected and event.get("method") == "thread/status/changed"
                        and params.get("threadId") == selected
                        and params.get("status", {}).get("type") in ("idle", "systemError")):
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
    parser.add_argument("--model")
    parser.add_argument("--effort")
    for option in ("--max-stages", "--max-bytes", "--token-budget"):
        parser.add_argument(option, type=int)
    args = parser.parse_args()
    options = {k: v for k, v in vars(args).items()
               if k in ("model", "effort", "max_stages", "max_bytes", "token_budget") and v is not None}
    if options and (not args.context or args.preview):
        parser.error("Reading settings require --context full without --preview")
    if any(isinstance(v, int) and v <= 0 for v in options.values()):
        parser.error("Reading limits must be positive")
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
        return launch(state, args.resume, stages, options, args.include)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, RuntimeError, KeyError, WebSocketException,
            subprocess.CalledProcessError) as exc:
        sys.exit(f"Native Codex: {exc}")
