"""Archive native turns in the ignored local Gessohistory directory."""
import hashlib
import os
from pathlib import Path
import re
import subprocess as sp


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
