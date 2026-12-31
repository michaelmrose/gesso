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
