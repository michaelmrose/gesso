"""Run a read-only Gesso terminal conversation and stream public Codex activity."""
import argparse
import asyncio
import fcntl
from pathlib import Path
import re
import subprocess
import sys

from codex_next import STATE, enter_checkout
from codex_server import Session


HELP = """Enter one question per line. Wait for the reply before asking another.
  /status   Show checkout and native Codex thread
  /help     Show these commands
  /quit     Close the connection (also Ctrl-D)
This is discussion only. Full plan injection and managed revisions are separate."""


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


async def chat(thread=None):
    async with Session(Path.cwd(), thread) as session:
        status = f"Read-only discussion in {session.checkout}\nThread {session.thread}"
        print(status, HELP, sep="\n", flush=True)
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
    args = parser.parse_args()
    enter_checkout()
    STATE.mkdir(mode=0o700, exist_ok=True)
    with (STATE / "lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            sys.exit("This checkout already has an active Gesso Codex session.")
        asyncio.run(chat(args.resume))


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(130)
    except asyncio.TimeoutError:
        sys.exit("Codex App Server timed out.")
    except (OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as error:
        sys.exit(f"Stopped: {error}")
