"""Run a batch of local Profile O revisions on the current native conversation."""
import argparse
import fcntl
import json
from pathlib import Path
import secrets
import subprocess
import sys

import codex_native as native
import codex_refresh as refresh
from codex_usage import reset_time, wait_for_reset
from codex_next import (SCHEMA, enter_checkout, local_baseline, positive, publish, require,
                        revision_number, work_snapshot, git, commit_tested, verify_commit)


def session(state, recovering=False):
    with (state / "lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_SH | fcntl.LOCK_NB)
        except BlockingIOError:
            path = state / "live.json"
            if path.exists():
                live = json.loads(path.read_text())
                if live.get("ready") or (recovering and "ready" in live):
                    return live
    raise RuntimeError("Open bb codex:native --context full here and finish reading first")


def check_thread(state, live, remote, expected=None, *, retry=False):
    thread = live["thread"]
    current = session(state, recovering=True)
    require(current == {k: v for k, v in live.items() if k != "settings"}, "Native session changed")
    status = remote.read(thread)["status"]["type"]
    require(status == "idle" or (retry and status == "systemError"), "Wait for native Codex to finish")
    if expected is not None:
        latest = remote.call("thread/turns/list", threadId=thread, limit=1)["data"]
        require(latest and latest[0]["id"] == expected, "Conversation changed during batch")


def revision(state, live, remote, parent, number, previous, *, record=None, resume=None):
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
    options = live.get("settings", {k: live[k] for k in ("model", "effort") if live.get(k)})
    original = prompt
    recovery = None
    if resume:
        previous = resume["turn"]
        recovery = resume
        if resume["phase"] == "waiting":
            wait_for_reset(state / "waiting.json", thread, number, resume["deadline"])
        prompt += "\nResume this same revision after interruption. Inspect partial edits first."
    while True:
        marker = secrets.token_hex(16)
        check_thread(state, live, remote, previous, retry=recovery is not None)
        if recovery:
            local_baseline(recovery)
        if record:
            path = state / f"context-{thread}.json"
            prior = json.loads(path.read_text()) if path.exists() else {}
            latest, compacted, recent = refresh.inspect_turns(remote, thread, prior)
            require(previous is None or latest == previous, "Conversation changed during refresh")
            if compacted:
                suggestion = prior.get("next_task") if prior.get("sha") == parent else None
                body = refresh.references(parent, recent, suggestion)
                print(f"Restoring context after compaction in {compacted} ({len(body.encode())} bytes).",
                      flush=True)
                prompt += "\n\n" + body
            check_thread(state, live, remote, latest, retry=recovery is not None)
            require(local_baseline(recovery) == parent, "Checkout changed during refresh")
            record("editing", marker=marker, prompt=prompt, turn=None,
                   work=recovery["work"] if recovery else {})
        print(f"Starting v{number} in {thread} on {parent}", flush=True)
        turn = remote.call("turn/start", threadId=thread, clientUserMessageId=marker,
                           input=[dict(type="text", text=prompt)], outputSchema=SCHEMA,
                           sandboxPolicy=dict(type="workspaceWrite", networkAccess=False),
                           approvalPolicy="never", **options)["turn"]["id"]
        if record:
            record("editing", turn=turn, marker=marker, prompt=prompt,
                   work=recovery["work"] if recovery else {})
        result = native.wait_for_turn(remote, thread, turn, timeout=7200, allow_limit=True)
        error = result.get("error") or {}
        if result["status"] != "failed" or error.get("codexErrorInfo") != "usageLimitExceeded":
            break
        native.check_input(result, marker, prompt)
        recovery = dict(parent=parent, work=work_snapshot())
        local_baseline(recovery)
        deadline = reset_time(remote, error)
        previous = turn
        if record:
            record("waiting", work=recovery["work"], turn=turn, deadline=deadline)
        wait_for_reset(state / "waiting.json", thread, number, deadline)
        prompt = (original + "\nResume this same revision after a usage reset. Inspect the working tree"
                  " and continue any partial edits. Do not duplicate the ledger entry.")
    report = native.answer(result, marker, prompt)

    if record and report.get("status") == "ready":
        native.save(path, dict(turn=turn, recent=recent))
    return finish(state, live, remote, parent, number, turn, report, record)


def finish(state, live, remote, parent, number, turn, report, record):
    def unchanged():
        check_thread(state, live, remote, turn)

    def staged(tree):
        unchanged()
        record("committing", turn=turn, tree=tree, report=report)

    unchanged()
    if record:
        record("checking", turn=turn, work=work_snapshot(), report=report)
    sha = publish(parent, number, report, before_stage=unchanged, local_only=True,
                  before_commit=staged if record else None)
    return sha, turn, report


def recover(state, live, remote, saved, record):
    parent, number, turn = saved["parent"], saved["number"], saved["turn"]
    phase = saved["phase"]
    require(live["thread"] == saved["thread"], "Resume the original native thread")
    check_thread(state, live, remote, turn, retry=True)
    if phase == "committing":
        tree, report = saved["tree"], saved["report"]
        sha = git("rev-parse", "HEAD")
        if sha == parent:
            local_baseline(staged_tree=tree)
            sha = commit_tested(parent, tree, report)
        else:
            local_baseline()
            verify_commit(sha, parent, tree, report)
        return sha, turn, report
    if phase == "editing":
        latest = remote.call("thread/turns/list", threadId=live["thread"], limit=1,
                             itemsView="full")["data"]
        require(latest, "Missing interrupted edit")
        result = latest[0]
        native.check_input(result, saved["marker"], saved["prompt"])
        turn = result["id"]
        pending = work_snapshot()
        if pending != saved["work"]:
            require(saved.get("accept_edits"), "Review partial edits, then use bb revisions recover --accept-edits")
            saved = dict(saved, work=pending)
        local_baseline(saved)
        if result["status"] == "completed":
            report = native.answer(result, saved["marker"], saved["prompt"])
            return finish(state, live, remote, parent, number, turn, report, record)
        require(result["status"] == "interrupted", "Cannot replay a failed or ambiguous edit")
        saved = dict(saved, turn=turn)
    local_baseline(saved)
    if phase == "checking":
        return finish(state, live, remote, parent, number, turn, saved["report"], record)
    require(phase in ("waiting", "editing"), "Unknown recovery phase")
    return revision(state, live, remote, parent, number, None, record=record, resume=saved)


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
    interrupted = saved and "phase" in saved
    if interrupted:
        require(saved["thread"] == thread, "Resume the original native thread")
        live = dict(live, settings=saved["settings"])
    check_thread(state, live, remote, retry=bool(interrupted))
    resumed = remote.call("thread/resume", threadId=thread, excludeTurns=True)
    require(resumed["thread"]["id"] == thread and Path(resumed["cwd"]).resolve() == Path.cwd(),
            "Unexpected resume identity")
    journal = state / "recovery.json"
    parent = saved["parent"] if interrupted else local_baseline()
    number = saved["number"] if interrupted else revision_number()

    def record(phase, **details):
        native.save(journal, dict(phase=phase, count=count, completed=completed, thread=thread,
                                  settings=live.get("settings", {k: live[k] for k in ("model", "effort")
                                                                 if live.get(k)}),
                                  parent=parent, number=number, **details))
        checkpoint.unlink(missing_ok=True)

    checkpoint = state / "paused.json"
    previous = continuation(remote, thread, saved, parent, number) if saved and not interrupted else None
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
                    journal.unlink(missing_ok=True)
                    paused = True
                    print(f"Paused at {completed}/{count}. Discuss in native Codex, "
                          "then run bb revisions continue.", flush=True)
                    return
            if interrupted:
                parent, previous, report = recover(state, live, remote, saved, record)
                interrupted = False
            else:
                parent, previous, report = revision(state, live, remote, parent, number, previous,
                                                    record=record)
            saved = None
            completed += 1
            number += 1
            context = state / f"context-{thread}.json"
            if context.exists():
                prior = json.loads(context.read_text())
                if prior["turn"] == previous:
                    native.save(context, dict(prior, sha=parent, next_task=report["next_task"][:2000]))
            print(f"Verified {completed}/{count} local commits. {parent} {report['subject']}", flush=True)
            print(report["next_task"], flush=True)
        journal.unlink(missing_ok=True)
    finally:
        active.unlink(missing_ok=True)
        request.unlink(missing_ok=True)
        if not paused and completed < count:
            print(f"Batch stopped after {completed}/{count} verified local commits. "
                  f"{count-completed} remaining.", file=sys.stderr, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", metavar="N|pause|continue|recover|cancel")

    parser.add_argument("--accept-edits", action="store_true")
    args = parser.parse_args()
    action = args.action
    if args.accept_edits and action != "recover":
        parser.error("--accept-edits requires recover")
    if action not in ("pause", "continue", "recover", "cancel"):
        try:
            count = positive(action)
        except (ValueError, argparse.ArgumentTypeError):
            parser.error("Expected a positive integer, pause, continue, recover or cancel")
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
        journal = state / "recovery.json"
        if action == "recover":
            require(journal.exists(), "No interrupted batch")
            saved = json.loads(journal.read_text())
            saved["accept_edits"] = args.accept_edits
            count = saved["count"]
        elif journal.exists():
            require(action == "cancel", "Interrupted batch. Use bb revisions recover or cancel")
            journal.unlink()
            checkpoint.unlink(missing_ok=True)
            print("Cancelled interrupted batch. Git and conversation unchanged.")
            return
        elif action in ("continue", "cancel"):
            require(checkpoint.exists(), "No paused batch here")
            if action == "cancel":
                checkpoint.unlink()
                print("Cancelled remaining revisions. Git and conversation unchanged.")
                return
            saved = json.loads(checkpoint.read_text())
            count = saved["count"]
        else:
            require(not checkpoint.exists(), "Paused batch exists. Use bb revisions continue or cancel")
        live = session(state, recovering=action == "recover")
        with native.connection(live["port"], live["token"], max_size=32 * 1024 * 1024) as ws:
            batch(state, live, native.Remote(ws), count, saved)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, RuntimeError, KeyError, TypeError, native.WebSocketException,
            subprocess.CalledProcessError, KeyboardInterrupt) as exc:
        sys.exit(f"Stopped: {exc}. Check native Codex and Git before retrying. No rollback.")
