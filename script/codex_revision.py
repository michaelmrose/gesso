"""Run a batch of local Profile O revisions on the current native conversation."""
import argparse
import fcntl
import json
from pathlib import Path
import secrets
import subprocess
import sys

import codex_native as native
from codex_usage import reset_time, wait_for_reset
from codex_next import (SCHEMA, enter_checkout, local_baseline, positive, publish, require,
                        revision_number, work_snapshot)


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


def check_thread(state, live, remote, expected=None, *, retry=False):
    thread = live["thread"]
    require(session(state) == live, "Native session changed")
    status = remote.read(thread)["status"]["type"]
    require(status == "idle" or (retry and status == "systemError"), "Wait for native Codex to finish")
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
    options = {k: live[k] for k in ("model", "effort") if live.get(k)}
    original = prompt
    recovery = None
    while True:
        marker = secrets.token_hex(16)
        check_thread(state, live, remote, previous, retry=recovery is not None)
        if recovery:
            local_baseline(recovery)
        print(f"Starting v{number} in {thread} on {parent}", flush=True)
        turn = remote.call("turn/start", threadId=thread, clientUserMessageId=marker,
                           input=[dict(type="text", text=prompt)], outputSchema=SCHEMA,
                           sandboxPolicy=dict(type="workspaceWrite", networkAccess=False),
                           approvalPolicy="never", **options)["turn"]["id"]
        result = native.wait_for_turn(remote, thread, turn, timeout=7200, allow_limit=True)
        error = result.get("error") or {}
        if result["status"] != "failed" or error.get("codexErrorInfo") != "usageLimitExceeded":
            break
        native.check_input(result, marker, prompt)
        recovery = dict(parent=parent, work=work_snapshot())
        local_baseline(recovery)
        deadline = reset_time(remote, error)
        previous = turn
        wait_for_reset(state / "waiting.json", thread, number, deadline)
        prompt = (original + "\nResume this same revision after a usage reset. Inspect the working tree"
                  " and continue any partial edits. Do not duplicate the ledger entry.")
    report = native.answer(result, marker, prompt)

    def unchanged():
        check_thread(state, live, remote, turn)

    unchanged()
    sha = publish(parent, number, report, before_stage=unchanged, local_only=True)
    return sha, turn, report


def request_pause(state, lock):
    try:
        fcntl.flock(lock, fcntl.LOCK_SH | fcntl.LOCK_NB)
    except BlockingIOError:
        active = state / "active.json"
        require(active.exists(), "No active batch yet")
        batch_id = json.loads(active.read_text())["id"]
        native.save(state / "pause.json", dict(id=batch_id))
        print("Pause requested. Wait for the batch to report paused or finished before talking.")
        return
    raise RuntimeError("No batch running here")


def continuation(remote, thread, saved, parent, number):
    require(saved["thread"] == thread, "Resume the paused native thread " + saved["thread"])
    require(saved["parent"] == parent and saved["number"] == number,
            "Checkout changed since pause")
    # Discussion may advance the thread. Rollback must not erase the verified turn.
    cursor = None
    latest = None
    while True:
        page = remote.call("thread/turns/list", threadId=thread, limit=32, cursor=cursor)
        turns = page["data"]
        if latest is None:
            require(turns and turns[0]["status"] == "completed", "Finish discussion before continuing")
            latest = turns[0]["id"]
        if any(t["id"] == saved["turn"] for t in turns):
            return latest
        cursor = page.get("nextCursor")
        require(cursor, "Paused turn missing from thread history")


def batch(state, live, remote, count, saved=None):
    thread = live["thread"]
    check_thread(state, live, remote)
    resumed = remote.call("thread/resume", threadId=thread, excludeTurns=True)
    require(resumed["thread"]["id"] == thread and Path(resumed["cwd"]).resolve() == Path.cwd(),
            "Unexpected resume identity")
    parent = local_baseline()
    number = revision_number()
    checkpoint = state / "paused.json"
    previous = continuation(remote, thread, saved, parent, number) if saved else None
    completed = saved["completed"] if saved else 0
    active = state / "active.json"
    request = state / "pause.json"
    identity = dict(id=secrets.token_hex(16))
    native.save(active, identity)
    paused = False
    try:
        while completed < count:
            if previous is not None:
                require(local_baseline() == parent, "Local HEAD changed between revisions")
                require(revision_number() == number, "Unexpected revision number")
                if request.exists() and json.loads(request.read_text()) == identity:
                    check_thread(state, live, remote, previous)
                    native.save(checkpoint, dict(thread=thread, parent=parent, number=number,
                                                 turn=previous, completed=completed, count=count))
                    paused = True
                    print(f"Paused at {completed}/{count}. Discuss in native Codex, "
                          "then run bb revisions continue.", flush=True)
                    return
            if saved:
                checkpoint.unlink()
                saved = None
            parent, previous, report = revision(state, live, remote, parent, number, previous)
            completed += 1
            number += 1
            print(f"Verified {completed}/{count} local commits. {parent} {report['subject']}", flush=True)
            print(report["next_task"], flush=True)
    finally:
        active.unlink(missing_ok=True)
        request.unlink(missing_ok=True)
        if not paused and completed < count:
            print(f"Batch stopped after {completed}/{count} verified local commits. "
                  f"{count-completed} remaining.", file=sys.stderr, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", metavar="N|pause|continue|cancel")

    args = parser.parse_args()
    action = args.action
    if action not in ("pause", "continue", "cancel"):
        try:
            count = positive(action)
        except (ValueError, argparse.ArgumentTypeError):
            parser.error("Expected a positive integer, pause, continue or cancel")
    state = native.checkout_state()
    enter_checkout()
    checkpoint = state / "paused.json"
    with (state / "revision.lock").open("a") as lock:
        if action == "pause":
            return request_pause(state, lock)
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise RuntimeError("A revision is already running here")
        saved = None
        if action in ("continue", "cancel"):
            require(checkpoint.exists(), "No paused batch here")
            if action == "cancel":
                checkpoint.unlink()
                print("Cancelled remaining revisions. Git and conversation unchanged.")
                return
            saved = json.loads(checkpoint.read_text())
            count = saved["count"]
        else:
            require(not checkpoint.exists(), "Paused batch exists. Use bb revisions continue or cancel")
        live = session(state)
        with native.connection(live["port"], live["token"]) as ws:
            batch(state, live, native.Remote(ws), count, saved)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, RuntimeError, KeyError, TypeError, native.WebSocketException,
            subprocess.CalledProcessError, KeyboardInterrupt) as exc:
        sys.exit(f"Stopped: {exc}. Check native Codex and Git before retrying. No rollback.")
