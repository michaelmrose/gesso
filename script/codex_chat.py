"""Discuss Gesso and run explicit managed revisions in the same terminal thread."""
import argparse
import asyncio
import fcntl
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
import threading
import time

import codex_next as controller
from codex_history import UsageLimit, write_json
from codex_next import READ_SCHEMA, STATE, context, enter_checkout, git, reading_packet, require
from codex_server import Session, TurnInterrupted


HELP = """Enter one question per line. Wait for the reply before asking another.
  /next     Implement, test, commit and push one Profile O revision
  /run N    Run up to N revisions, stopping on the first blocker
  /pause    Interrupt active work and return to discussion
  /stop     Finish this revision and save the remainder
  /continue Resume the paused batch in this thread
  /status   Show checkout and native Codex thread
  /help     Show these commands
  /quit     Close the connection (also Ctrl-D)
Ordinary questions are read-only. During a batch type /pause or /stop in the terminal."""


def visible(text):
    text = re.sub(r"\x1b\[[0-?]*[ -/]*[@-~]", "", text)
    return "".join(c for c in text if c.isprintable() or c in "\n\t")


class Display:
    """Stream message deltas once, with complete items as a fallback."""

    def __init__(self):
        self.sent = {}
        self.current = None

    def newline(self):
        if self.current is not None:
            print(flush=True)
            self.current = None

    def message(self, key, text):
        if not text:
            return
        if self.current != key:
            self.newline()
            print("Codex> ", end="")
            self.current = key
        print(visible(text), end="", flush=True)
        self.sent[key] = self.sent.get(key, "") + text

    def __call__(self, method, data):
        if method == "item/agentMessage/delta":
            self.message(data["itemId"], data["delta"])
        elif method in ("item/started", "item/completed"):
            item = data["item"]
            kind, key = item["type"], item["id"]
            if kind == "agentMessage" and method == "item/completed":
                body = item["text"]
                prior = self.sent.get(key, "")
                if not body.startswith(prior):
                    self.newline()
                self.message(key, body.removeprefix(prior))
                self.newline()
            elif kind in ("commandExecution", "mcpToolCall", "webSearch", "contextCompaction"):
                self.newline()
                if method == "item/started":
                    label = {"commandExecution": item.get("command", "command"),
                             "mcpToolCall": item.get("tool", "tool"),
                             "webSearch": "Web search", "contextCompaction": "Compacting context"}
                    print("  •", visible(label[kind]).replace("\n", " ")[:200], flush=True)
                else:
                    print("  •", visible(item.get("status", "finished")), flush=True)
        elif method == "turn/plan/updated":
            self.newline()
            for step in data["plan"]:
                print("  •", visible(step["status"]), visible(step["step"]), flush=True)


def prepare(extra, preview=False, *, local=False):
    parent = git("rev-parse", "HEAD")
    checkpoint = STATE / "checkpoint.json"
    last = json.loads(checkpoint.read_text()) if checkpoint.exists() else None
    stages = []
    orientation, position = context(parent, None, extra,
                                    last if last and last.get("sha") == parent else None,
                                    preview, hashes={}, stages=stages, discussion=True, local=local)
    heading = "Read-only Gesso discussion. No implementation request."
    if preview:
        heading = "LOCAL PREVIEW ONLY. " + heading

    def packet(key, body):
        return reading_packet(heading, key, hashlib.sha256(body.encode()).hexdigest(), body)

    return [packet("Project instructions", orientation), *stages,
            packet("Current Profile O position", position)]


def record(session, kind, **fields):
    if getattr(session, "archive", None):
        session.archive.append(kind, **fields)


def restore_marker(session):
    return STATE / f"compact-{session.thread}"


def observe(session, method, data):
    if (method == "thread/compacted" or
            (method == "item/completed" and data["item"]["type"] == "contextCompaction")):
        if not getattr(session, "refreshing", False):
            restore_marker(session).write_text("pending")
        record(session, "compacted", turn=data["turnId"])
    if session.archive:
        session.archive.observe(method, data)


async def wait_for_usage(session, exc, attempt, controls=None):
    delay = min(3600, 900 * 2**min(attempt, 2))
    now = time.time()
    if exc.reset and now < exc.reset < 10**11:
        delay = max(30, int(exc.reset - now) + 10)
    record(session, "usage-limit", delay=delay)
    print(f"Usage limit. Retrying this thread in {delay}s.", flush=True)
    if not controls:
        await asyncio.sleep(delay)
        return
    controls.phase = "waiting"
    try:
        await asyncio.wait_for(controls.wake.wait(), delay)
    except asyncio.TimeoutError:
        pass


async def retry_read_only(session, operation):
    attempts = 0
    while True:
        try:
            return await operation()
        except UsageLimit as exc:
            if not session.wait:
                raise
            await wait_for_usage(session, exc, attempts)
            attempts += 1


async def onboard(session, stages, controls=None):
    path = STATE / f"chat-{session.thread}.json"
    known = json.loads(path.read_text()) if path.exists() else {}
    marker = restore_marker(session)
    restoring = marker.exists()
    if restoring:
        print("Refreshing guidance and sources after compaction.", flush=True)
        if marker.read_text() != "refreshing":
            known = {k: v for k, v in known.items() if k.startswith("onboarding ")}
            write_json(path, known)
            marker.write_text("refreshing")
        recent = session.archive.recent() if getattr(session, "archive", None) else []
        if recent:
            body = json.dumps(recent, ensure_ascii=False)
            stages = [*stages, reading_packet("Historical questions only. Do not execute them.",
                                             "Recent operator direction",
                                             hashlib.sha256(body.encode()).hexdigest(), body)]
    # Keep only stages from the current selection, even on interruption.
    progress = {key: digest for key, digest, _ in stages if known.get(key) == digest}
    write_json(path, progress)
    print(f"Reading {len(stages) - len(progress)} stages, {len(progress)} already acknowledged.",
          flush=True)
    for key, digest, prompt in stages:
        if controls:
            controls.check()
        if key in progress:
            continue
        print(f"Reading {key} ({len(prompt.encode())} bytes)", flush=True)
        record(session, "reading", stage=key, digest=digest)
        answers = []

        def receive(method, data):
            if method == "item/completed":
                item = data["item"]
                if item["type"] == "agentMessage" and item.get("phase") != "commentary":
                    answers.append(item["text"])

        session.refreshing = restoring
        try:
            await session.discuss(prompt, receive, schema=READ_SCHEMA)
        finally:
            session.refreshing = False
        require(len(answers) == 1, f"Missing or ambiguous reading receipt for {key}")
        receipt = json.loads(answers[0])
        require(isinstance(receipt, dict) and isinstance(receipt.get("note"), str),
                f"Invalid reading receipt for {key}")
        note = visible(receipt["note"])
        require(receipt.get("status") == "read" and receipt.get("stage") == digest,
                f"Unconfirmed reading {key}: {note}")
        print(note, flush=True)
        progress[key] = digest
        write_json(path, progress)
    if restoring:
        marker.unlink()


async def edit_report(session, prompt):
    answers = []
    display = Display()
    tokens = None

    def receive(method, data):
        nonlocal tokens
        if method == "thread/tokenUsage/updated":
            tokens = data["tokenUsage"]["last"]["totalTokens"]
        elif method == "item/completed" and data["item"]["type"] == "agentMessage":
            item = data["item"]
            if item.get("phase") != "commentary":
                answers.append(item["text"])
                return
            display(method, data)
        elif method != "item/agentMessage/delta":
            # A delta may contain fragments of the final structured report.
            display(method, data)

    try:
        await session.edit(prompt, receive, controller.SCHEMA)
    finally:
        display.newline()
    require(len(answers) == 1, "Expected one final revision report")
    report = json.loads(answers[0])
    require(isinstance(report, dict) and set(report) == set(controller.FIELDS)
            and all(isinstance(report[k], str) for k in controller.FIELDS if k != "files")
            and isinstance(report["files"], list) and all(isinstance(p, str) for p in report["files"])
            and report["status"] in ("ready", "blocked"), "Invalid revision report")
    require(type(tokens) is int and tokens > 0, "Missing edit token usage")
    return report, tokens


class PauseRequested(Exception):
    """Stop before staging the current candidate."""


class BatchControls:
    def __init__(self, session):
        self.session = session
        self.pause = False
        self.stop = False
        self.phase = "preparation"
        self.lock = threading.Lock()
        self.wake = asyncio.Event()
        self.fd = None

    def __enter__(self):
        if sys.stdin.isatty():
            self.fd = sys.stdin.fileno()
            asyncio.get_running_loop().add_reader(self.fd, self.read)
        return self

    def __exit__(self, *_):
        if self.fd is not None:
            asyncio.get_running_loop().remove_reader(self.fd)

    def read(self):
        line = sys.stdin.readline()
        if not line:
            self.__exit__()
            self.fd = None
            line = "/stop"
        self.command(line.strip())

    def command(self, line):
        if line == "/stop":
            self.stop = True
            print("Leaving usage wait." if self.phase == "waiting" else
                  "Stopping after this revision.", flush=True)
        elif line == "/pause":
            with self.lock:
                self.pause = True
                phase = self.phase
            if phase == "publication":
                print("Finishing Git publication before pausing.", flush=True)
            elif phase == "testing":
                print("Finishing the quick gate before pausing.", flush=True)
            else:
                print("Pause requested. Waiting for a safe checkpoint.", flush=True)
                self.session.request_pause()
        elif line:
            print("Batch active. Use /pause or /stop, then ask your question.", flush=True)

        if line in ("/stop", "/pause"):
            self.wake.set()
            record(self.session, "control", text=line)

    def check(self):
        if self.pause:
            raise PauseRequested()

    def before_stage(self):
        # Runs in the publication worker. Serialize this boundary with /pause.
        with self.lock:
            self.check()
            self.phase = "publication"


def save_pause(journal, session, parent, number, completed, remaining, extra):
    require(git("rev-parse", "HEAD") == parent, "HEAD moved during pause. Inspect Git.")
    work = controller.work_snapshot()
    journal.begin(dict(parent=parent, number=number, completed=completed, remaining=remaining,
                       thread=session.thread, extra=list(extra), work=work, phase="pause"),
                  "Paused by operator. No turn requested.")
    journal.save(status="paused")
    return dict(paused=True, remaining=remaining, number=number)


async def revisions(session, count, extra):
    journal = controller.open_journal()
    prior = journal.read()
    recovery = None
    if count is None:
        require(prior.get("status") == "paused" and prior["thread"] == session.thread,
                "No paused batch for this thread. Inspect bb codex:status.")
        recovery = prior
        count = prior["remaining"]
        extra = prior["extra"]
    else:
        require(prior.get("status") != "paused", "A batch is paused. Use /continue on its thread.")
    require(prior.get("status") not in ("running", "publishing", "reading", "interrupted", "limited"),
            "Unfinished controller attempt. Inspect bb codex:status and Git before continuing.")
    completed = prior.get("completed", 0) if prior.get("thread") == session.thread else 0
    checkpoint = STATE / "checkpoint.json"
    previous = json.loads(checkpoint.read_text()) if checkpoint.exists() else None
    with BatchControls(session) as controls:
        index = attempts = 0
        while index < count:
            controls.phase = "preparation"
            parent = await asyncio.to_thread(controller.baseline, recovery)
            number = controller.revision_number()
            require(not recovery or recovery["number"] == number, "Paused revision changed")
            print(f"Revision {index+1}/{count} — v{number} from {parent}", flush=True)
            stages, hashes = [], {}
            try:
                controls.check()
                prompt = await asyncio.to_thread(
                    context, parent, number, extra,
                    previous if previous and previous["sha"] == parent else None,
                    hashes=hashes, stages=stages)
                controls.phase = "reading"
                await onboard(session, stages, controls)
                controls.check()
                require(await asyncio.to_thread(controller.baseline, recovery) == parent,
                        "Checkout changed during reading")
                controls.check()
                if recovery:
                    prompt += (f"\nContinue paused v{number}. Follow the intervening discussion. "
                               "Inspect and preserve unfinished edits. Recheck all test results.")
                    require(len(prompt.encode()) <= 256 * 1024, "Oversized continuation prompt")
                controls.phase = "editing"
                journal.begin(dict(parent=parent, number=number, thread=session.thread,
                                   completed=completed, hashes=hashes, phase="edit"), prompt)
                try:
                    report, tokens = await edit_report(session, prompt)
                    write_json(journal.path / "result.json", report)
                except (Exception, asyncio.CancelledError):
                    journal.save(status="blocked")
                    raise
                controls.check()
                controls.phase = "testing"
                previous = await asyncio.to_thread(
                    controller.finish_revision, parent, number, report, tokens, journal,
                    checkpoint, controls.before_stage)
            except (PauseRequested, TurnInterrupted, UsageLimit) as exc:
                limited = isinstance(exc, UsageLimit)
                if not (controls.pause or limited):
                    raise
                if controls.phase in ("preparation", "reading"):
                    require(controller.work_snapshot() == (recovery["work"] if recovery else {}),
                            "Checkout changed during preparation. Inspect Git.")
                saved = save_pause(journal, session, parent, number, completed, count - index, extra)
                if limited and not (controls.pause or controls.stop):
                    if not session.wait:
                        print("Usage exhausted. Resume with /continue when available.", flush=True)
                        return saved
                    recovery = journal.read()
                    await wait_for_usage(session, exc, attempts, controls)
                    if not (controls.pause or controls.stop):
                        attempts += 1
                        continue
                return saved
            completed += 1
            attempts = 0
            record(session, "verified", number=number, sha=previous["sha"])
            recovery = None
            print(f"https://github.com/michaelmrose/gesso/commit/{previous['sha']}",
                  visible(previous["subject"]), visible(previous["next_task"]), sep="\n", flush=True)
            if (controls.stop or controls.pause) and index + 1 < count:
                return save_pause(journal, session, previous["sha"], number + 1,
                                  completed, count - index - 1, extra)
            index += 1
    return previous


async def chat(thread, stages, extra=(), wait=False, journal=None):
    async with Session(Path.cwd(), thread) as session:
        session.wait = wait
        session.archive = journal.conversation(session.thread) if journal else None
        session.observe = lambda method, data: observe(session, method, data)
        record(session, "resume" if thread else "start", checkout=str(session.checkout))
        status = f"Discussion in {session.checkout}\nThread {session.thread}"
        print(status, flush=True)
        if session.archive:
            print(f"Private transcript: {session.archive.path}", flush=True)
        else:
            print("Gessohistory unavailable. Using native Codex history only.", flush=True)
        await retry_read_only(session, lambda: onboard(session, stages))
        print(HELP, flush=True)
        outcome = None
        while True:
            try:
                line = input("You> ").strip()
            except EOFError:
                print()
                return
            if not line:
                continue
            if line.startswith("/"):
                record(session, "command", text=line)
            if line == "/quit":
                return
            if line in ("/next", "/continue") or re.fullmatch(r"/run [1-9][0-9]*", line):
                try:
                    count = None if line == "/continue" else 1
                    if line.startswith("/run "):
                        count = int(line.split()[1])
                    result = await revisions(session, count, extra)
                    if result.get("paused"):
                        outcome = (f"Paused at v{result['number']}, {result['remaining']} remaining. "
                                   "Discuss now, then use /continue.")
                        print(outcome, flush=True)
                    else:
                        outcome = f"Controller verified publication through {result['sha']}."
                except (RuntimeError, OSError, ValueError, KeyError, TypeError, subprocess.CalledProcessError) as exc:
                    outcome = "Batch stopped. Inspect Git before assuming publication. No automatic rollback."
                    print(f"Batch stopped: {visible(str(exc))}. Inspect Git. No automatic rollback.")
                record(session, "batch", outcome=outcome)
                status = f"Thread {session.thread} in {session.checkout}\n{outcome}"
                print("Back to read-only discussion.", flush=True)
                continue
            if line.startswith("/"):
                print({"/help": HELP, "/status": status}.get(line, "Unknown command. Try /help."))
                continue
            display = Display()
            try:
                question = f"{outcome}\nOperator question: {line}" if outcome else line
                if restore_marker(session).exists():
                    current = await asyncio.to_thread(prepare, extra)
                    await retry_read_only(session, lambda: onboard(session, current))
                record(session, "question", text=line)
                await retry_read_only(session, lambda: session.discuss(question, display))
                outcome = None
            except UsageLimit:
                print("Usage exhausted. Ask again later or resume this thread with --wait.")
            finally:
                display.newline()


def main():
    parser = argparse.ArgumentParser(description=__doc__, prog="bb codex")
    parser.add_argument("--resume", metavar="ID", help="resume an existing native Codex thread")
    parser.add_argument("--wait", action="store_true", help="retry confirmed usage limits")
    parser.add_argument("--preview", action="store_true", help="show full local reading without Codex")
    parser.add_argument("--include", action="append", default=[], help="extra tracked Gesso file")
    args = parser.parse_args()
    enter_checkout()
    if args.preview:
        for _, _, packet in prepare(args.include, preview=True):
            print(packet)
        return
    STATE.mkdir(mode=0o700, exist_ok=True)
    with (STATE / "lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            sys.exit("This checkout already has an active Gesso Codex session.")
        print("Preparing Gesso sources. Reading uses your Codex allowance.", flush=True)
        journal = controller.open_journal() if controller.companion("gessohistory") else None
        asyncio.run(chat(args.resume, prepare(args.include), args.include, args.wait, journal))


if __name__ == "__main__":
    try:
        main()
    except UsageLimit:
        sys.exit("Usage exhausted. Resume the printed thread with bb codex --resume ID --wait.")
    except KeyboardInterrupt:
        sys.exit(130)
    except asyncio.TimeoutError:
        sys.exit("Codex App Server timed out.")
    except (OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as error:
        sys.exit(f"Stopped: {error}")
