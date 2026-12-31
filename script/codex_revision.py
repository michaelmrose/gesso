"""Run a batch of local Profile O revisions on the current native conversation."""
import argparse
import fcntl
import json
from pathlib import Path
import secrets
import subprocess
import sys

import codex_native as native
from codex_next import SCHEMA, enter_checkout, local_baseline, positive, publish, require, revision_number


def session(state):
    with (state / "lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_SH | fcntl.LOCK_NB)
        except BlockingIOError:
            path = state / "live.json"
            if path.exists():
                live = json.loads(path.read_text())
                if live.get("ready"):
                    return live
    raise RuntimeError("Open bb codex:native --context full here and finish reading first")


def check_thread(state, live, remote, expected=None):
    thread = live["thread"]
    require(session(state) == live, "Native session changed")
    require(remote.read(thread)["status"]["type"] == "idle", "Wait for native Codex to finish")
    if expected is not None:
        latest = remote.call("thread/turns/list", threadId=thread, limit=1)["data"]
        require(latest and latest[0]["id"] == expected, "Conversation changed during batch")


def revision(state, live, remote, parent, number, previous):
    thread = live["thread"]
    prompt = f"""Controller request: next. Native local revision v{number} on {parent}.
Implement exactly one Profile O change following the latest discussion and AGENTS.md.
MUST read relevant current Gesso sources, tests and governing plan sections before editing.
Use the project REPL workflow as appropriate and run focused tests. Change only Clojure
sources under src/ or test/, including a test change, and append exactly one
* v{number} entry to doc/claim-proof-obligation-ledger.org. Do not stage, commit,
push, check remotes, edit controller state or start another controller. The supervisor
runs bb test:quick and commits locally. Return ready with every changed path, a subject
ending in (v{number}), body, actual tests and next_task. Return blocked with the reason
in body if uncertain, interrupted, outside scope or any check fails."""
    if previous is not None:
        prompt += (f"\nThe supervisor verified v{number-1} at {parent} after bb test:quick passed."
                   " Recheck the prior next_task against the current sources and ledger."
                   " Return blocked if there is no further work in scope.")
    marker = secrets.token_hex(16)
    options = {k: live[k] for k in ("model", "effort") if live.get(k)}
    print(f"Starting v{number} in {thread} on {parent}", flush=True)
    check_thread(state, live, remote, previous)
    turn = remote.call("turn/start", threadId=thread, clientUserMessageId=marker,
                       input=[dict(type="text", text=prompt)], outputSchema=SCHEMA,
                       sandboxPolicy=dict(type="workspaceWrite", networkAccess=False),
                       approvalPolicy="never", **options)["turn"]["id"]
    result = native.wait_for_turn(remote, thread, turn, timeout=7200)
    report = native.answer(result, marker, prompt)

    def unchanged():
        check_thread(state, live, remote, turn)

    unchanged()
    sha = publish(parent, number, report, before_stage=unchanged, local_only=True)
    return sha, turn, report


def batch(state, live, remote, count):
    thread = live["thread"]
    check_thread(state, live, remote)
    resumed = remote.call("thread/resume", threadId=thread, excludeTurns=True)
    require(resumed["thread"]["id"] == thread and Path(resumed["cwd"]).resolve() == Path.cwd(),
            "Unexpected resume identity")
    parent = local_baseline()
    number = revision_number()
    previous = None
    completed = 0
    try:
        while completed < count:
            if previous is not None:
                require(local_baseline() == parent, "Local HEAD changed between revisions")
                require(revision_number() == number, "Unexpected revision number")
            parent, previous, report = revision(state, live, remote, parent, number, previous)
            completed += 1
            number += 1
            print(f"Verified {completed}/{count} local commits. {parent} {report['subject']}", flush=True)
            print(report["next_task"], flush=True)
    finally:
        if completed < count:
            print(f"Batch stopped after {completed}/{count} verified local commits. "
                  f"{count-completed} remaining.", file=sys.stderr, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("count", type=positive, help="Number of verified local commits")
    args = parser.parse_args()
    state = native.checkout_state()
    enter_checkout()
    with (state / "revision.lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise RuntimeError("A revision is already running here")
        live = session(state)
        with native.connection(live["port"], live["token"]) as ws:
            batch(state, live, native.Remote(ws), args.count)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, RuntimeError, KeyError, TypeError, native.WebSocketException,
            subprocess.CalledProcessError, KeyboardInterrupt) as exc:
        sys.exit(f"Stopped: {exc}. Check native Codex and Git before retrying. No rollback.")
