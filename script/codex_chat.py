"""Run a read-only Gesso terminal conversation and stream public Codex activity."""
import argparse
import asyncio
import fcntl
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys

from codex_history import write_json
from codex_next import READ_SCHEMA, STATE, context, enter_checkout, git, reading_packet, require
from codex_server import Session


HELP = """Enter one question per line. Wait for the reply before asking another.
  /status   Show checkout and native Codex thread
  /help     Show these commands
  /quit     Close the connection (also Ctrl-D)
Discussion only. Reopen originals after context loss. Managed revisions are separate."""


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


def prepare(extra, preview=False):
    parent = git("rev-parse", "HEAD")
    checkpoint = STATE / "checkpoint.json"
    last = json.loads(checkpoint.read_text()) if checkpoint.exists() else None
    stages = []
    orientation, position = context(parent, None, extra,
                                    last if last and last.get("sha") == parent else None,
                                    preview, hashes={}, stages=stages, discussion=True)
    heading = "Read-only Gesso discussion. No implementation request."
    if preview:
        heading = "LOCAL PREVIEW ONLY. " + heading

    def packet(key, body):
        return reading_packet(heading, key, hashlib.sha256(body.encode()).hexdigest(), body)

    return [packet("Project instructions", orientation), *stages,
            packet("Current Profile O position", position)]


async def onboard(session, stages):
    path = STATE / f"chat-{session.thread}.json"
    known = json.loads(path.read_text()) if path.exists() else {}
    # Invalidate replaced material before sending anything, even on interruption.
    progress = {key: digest for key, digest, _ in stages if known.get(key) == digest}
    write_json(path, progress)
    print(f"Reading {len(stages) - len(progress)} stages, {len(progress)} already acknowledged.",
          flush=True)
    for key, digest, prompt in stages:
        if key in progress:
            continue
        print(f"Reading {key} ({len(prompt.encode())} bytes)", flush=True)
        answers = []

        def receive(method, data):
            if method == "item/completed":
                item = data["item"]
                if item["type"] == "agentMessage" and item.get("phase") != "commentary":
                    answers.append(item["text"])

        await session.discuss(prompt, receive, schema=READ_SCHEMA)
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


async def chat(thread, stages):
    async with Session(Path.cwd(), thread) as session:
        status = f"Read-only discussion in {session.checkout}\nThread {session.thread}"
        print(status, flush=True)
        await onboard(session, stages)
        print(HELP, flush=True)
        while True:
            try:
                line = input("You> ").strip()
            except EOFError:
                print()
                return
            if not line:
                continue
            if line == "/quit":
                return
            if line.startswith("/"):
                print({"/help": HELP, "/status": status}.get(line, "Unknown command. Try /help."))
                continue
            display = Display()
            try:
                await session.discuss(line, display)
            finally:
                display.newline()


def main():
    parser = argparse.ArgumentParser(description=__doc__, prog="bb codex")
    parser.add_argument("--resume", metavar="ID", help="resume an existing native Codex thread")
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
        asyncio.run(chat(args.resume, prepare(args.include)))


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(130)
    except asyncio.TimeoutError:
        sys.exit("Codex App Server timed out.")
    except (OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as error:
        sys.exit(f"Stopped: {error}")
