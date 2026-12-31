"""Local-only Codex turn journal. Nothing in this module stages or pushes history."""
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess as sp
import time
import uuid


def write_json(path, value):
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(value, indent=2) + "\n")
    tmp.replace(path)


def thread_name(value):
    if not isinstance(value, str) or not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_-]{0,127}", value):
        raise ValueError("Invalid Codex thread ID")
    return value


class Journal:
    def __init__(self, history, branch):
        self.history = history
        key = hashlib.sha256(os.fsencode(Path.cwd())).hexdigest()[:20]
        self.root = history / ".local" / "codex" / "gesso" / branch / key
        if self.root.resolve() != self.root or sp.run(
                ["git", "check-ignore", "-q", "--", str(self.root / "latest.json")],
                cwd=history).returncode:
            raise RuntimeError("Require an ignored, local .local/ directory in Gessohistory")
        self.root.mkdir(parents=True, exist_ok=True, mode=0o700)

    def conversation(self, thread):
        archive = Conversation(self, thread)
        if sp.run(["git", "check-ignore", "-q", "--", str(archive.path)],
                  cwd=self.history).returncode:
            raise RuntimeError("Gessohistory must ignore the private transcript")
        return archive

    def read(self, name=None):
        path = self.root / ("latest.json" if name is None else f"thread-{thread_name(name)}.json")
        if not path.exists():
            if name is None:
                return {}
            raise RuntimeError(f"No saved controller thread {name} in this checkout")
        record = json.loads(path.read_text())
        if record["checkout"] != str(Path.cwd()) or (name and record["thread"] != name):
            raise RuntimeError("History identity mismatch")
        return record

    def begin(self, state, prompt):
        self.state = state
        self.path = self.root / (time.strftime("%Y%m%dT%H%M%SZ", time.gmtime()) + "-" + uuid.uuid4().hex)
        self.path.mkdir(mode=0o700)
        (self.path / "prompt.txt").write_text(prompt)
        self.save(status="running", checkout=str(Path.cwd()), attempt=self.path.name,
                  started=int(time.time()))

    def save(self, **changes):
        self.state.update(changes, updated=int(time.time()))
        write_json(self.path / "metadata.json", self.state)
        if self.state.get("thread"):
            name = thread_name(self.state["thread"])
            write_json(self.root / f"thread-{name}.json", self.state)
        write_json(self.root / "latest.json", self.state)


class UsageLimit(RuntimeError):
    def __init__(self, reset):
        self.reset = reset
        super().__init__("Codex usage exhausted. Resume with bb codex:next --wait")


def limit_error(event):
    # Only inspect CLI failures, never tool output or model-authored text.
    obj = event.get("error") or event
    if isinstance(obj, str):
        obj = {"message": obj}
    if not isinstance(obj, dict):
        return None
    message = str(obj.get("message", "")).lower()
    if (obj.get("code") in ("usage_limit_reached", "usage_limit_exceeded")
            or obj.get("codexErrorInfo") == "usageLimitExceeded"
            or re.search(r"hit your usage limit|usage limit (?:reached|exceeded)|out of credits", message)):
        reset = obj.get("resets_at", obj.get("resetsAt"))
        return UsageLimit(reset if isinstance(reset, (int, float)) else None)
    return None


def stream(cmd, journal, env):
    path = journal.path
    expected = journal.state["thread"]
    started = False
    completed = []
    failure = None
    # A file for stdin avoids blocking stdout while sending a large packet.
    with (path / "prompt.txt").open("rb") as src, (path / "events.jsonl").open("xb") as log:
        with sp.Popen(cmd, stdin=src, stdout=sp.PIPE, env=env) as proc:
            try:
                for raw in proc.stdout:
                    log.write(raw)
                    log.flush()
                    if not raw.strip():
                        continue
                    event = json.loads(raw)
                    kind = event["type"]
                    if kind == "thread.started":
                        name = thread_name(event["thread_id"])
                        if started or (expected and name != expected):
                            raise RuntimeError("Unexpected Codex thread identity")
                        started = True
                        journal.save(thread=name)
                        print(f"Codex thread {name}", flush=True)
                    elif kind == "turn.completed":
                        completed.append(event["usage"])
                    elif kind in ("turn.failed", "error"):
                        failure = limit_error(event) or failure or RuntimeError(
                            f"Codex error. Inspect {path / 'events.jsonl'}")
            except BaseException:
                if proc.poll() is None:
                    proc.terminate()
                raise
    if failure:
        raise failure
    if proc.returncode or not started or len(completed) != 1:
        raise RuntimeError(f"Missing or inconsistent Codex completion. Inspect {path}")
    return completed[0]


class Conversation:
    """Private terminal transcript, independent of the managed revision cursor."""

    def __init__(self, journal, thread):
        self.thread = thread_name(thread)
        self.path = journal.root / f"chat-{self.thread}.jsonl"

    def append(self, kind, **fields):
        record = dict(time=int(time.time()), thread=self.thread, kind=kind, **fields)
        flags = os.O_WRONLY | os.O_CREAT | os.O_APPEND | os.O_NOFOLLOW
        with os.fdopen(os.open(self.path, flags, 0o600), "a", encoding="utf-8") as out:
            out.write(json.dumps(record, ensure_ascii=False) + "\n")

    def recent(self):
        """Recover only this thread's recent operator direction, never a whole archive."""
        with self.path.open("rb") as src:
            offset = max(0, src.seek(0, os.SEEK_END) - 65536)
            src.seek(offset)
            if offset:
                src.readline()
            lines = [json.loads(line) for line in src if line.endswith(b"\n")]
        return [row["text"] for row in lines
                if row.get("thread") == self.thread and row.get("kind") == "question"][-3:]

    def observe(self, method, data):
        # Only called after matching both thread and turn. Never dump raw events.
        if method == "item/completed":
            item = data["item"]
            if item["type"] == "agentMessage":
                self.append("assistant", turn=data["turnId"], text=item["text"],
                            phase=item.get("phase"))
            elif item["type"] in ("commandExecution", "mcpToolCall"):
                self.append("activity", turn=data["turnId"], tool=item["type"],
                            status=item.get("status"))
        elif method == "turn/completed":
            self.append("turn", turn=data["turn"]["id"], status=data["turn"]["status"])


def native_record(thread, turn):
    """Project persisted items onto the public text and activity transcript."""
    if turn.get("itemsView") != "full":
        raise RuntimeError("Incomplete native turn history")
    events = []
    for item in turn["items"]:
        kind = item["type"]
        if kind == "userMessage":
            for part in item["content"]:
                if part["type"] != "text":
                    continue
                text = part["text"]
                stage = re.search(r"Return status read and stage ([0-9a-f]{64}) only after reading", text)
                if stage and "\nController request: reading. " in text:
                    events.append(dict(kind="reading", digest=stage[1]))
                else:
                    events.append(dict(kind="user", text=text))
        elif kind == "agentMessage":
            events.append(dict(kind="assistant", text=item["text"], phase=item.get("phase")))
        elif kind in ("commandExecution", "mcpToolCall", "fileChange"):
            events.append(dict(kind="activity", tool=kind, status=item.get("status")))
    return dict(thread=thread, turn=turn["id"], status=turn["status"], events=events,
                startedAt=turn.get("startedAt"), completedAt=turn.get("completedAt"))


class NativeArchive:
    """One private JSON file per settled turn. Only the launcher writes here."""

    def __init__(self, history, branch, thread):
        if (not branch or ".." in branch or branch.startswith("/")
                or not re.fullmatch(r"[\w./-]+", branch)):
            raise RuntimeError("Expected a named branch for native history")
        if Path(sp.check_output(["git", "rev-parse", "--show-toplevel"],
                                cwd=history, text=True).strip()).resolve() != history:
            raise RuntimeError("Expected the Gessohistory checkout root")
        if history == Path.cwd() or history.is_relative_to(Path.cwd()):
            raise RuntimeError("Keep Gessohistory outside the Gesso checkout")
        self.journal = Journal(history, branch)
        self.thread = thread_name(thread)
        self.path = self.journal.root / ("native-" + self.thread)

    def turn_path(self, turn):
        path = self.path / (thread_name(turn) + ".json")
        if path.resolve() != path or path.is_symlink():
            raise RuntimeError("Unsafe native history path")
        return path

    def sync(self, remote, save):
        cursor = None
        pending = []
        while True:
            page = remote.call("thread/turns/list", threadId=self.thread, itemsView="full",
                               limit=1, cursor=cursor, sortDirection="desc")
            if not page["data"]:
                break
            turn = page["data"][0]
            path = self.turn_path(turn["id"])
            if path.exists():
                break
            if turn["status"] in ("completed", "interrupted", "failed"):
                pending.append((path, native_record(self.thread, turn)))
            cursor = page.get("nextCursor")
            if not cursor:
                break
        # Oldest first so a crash cannot hide an earlier gap behind a newer file.
        for path, record in reversed(pending):
            if path.resolve() != path or sp.run(
                    ["git", "check-ignore", "-q", "--", str(path)], cwd=self.journal.history).returncode:
                raise RuntimeError("Gessohistory must ignore private native transcripts")
            self.path.mkdir(mode=0o700, exist_ok=True)
            save(path, record)
