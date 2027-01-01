"""Restore Profile O context in the next managed edit after native compaction."""
import json
from pathlib import Path
import re

from codex_next import LEDGER, companion, git, plan_section, plan_sources, require


def inspect_turns(remote, thread, checkpoint):
    """Read only this thread back to the prior acknowledged editing turn."""
    cursor = latest = compacted = None
    questions = []
    while True:
        page = remote.call("thread/turns/list", threadId=thread, itemsView="full",
                           limit=1, cursor=cursor, sortDirection="desc")
        require(page["data"], "Missing native history for context recovery")
        turn = page["data"][0]
        require(turn.get("itemsView") == "full" and turn["status"] != "inProgress",
                "Finish the active turn before restoring context")
        latest = latest or turn["id"]
        for item in reversed(turn["items"]):
            if item["type"] == "contextCompaction":
                compacted = compacted or turn["id"]
            if item["type"] != "userMessage" or len(questions) >= 3:
                continue
            text = "\n".join(p["text"] for p in item["content"] if p["type"] == "text")
            if (text and not text.startswith("Controller request: next. Native local revision")
                    and "\nController request: reading. " not in text):
                questions.append(text if len(text) <= 2000 else "[earlier text omitted] " + text[-2000:])
        # Include compaction inside the previous edit, even when it succeeded.
        if turn["id"] == checkpoint.get("turn"):
            break
        cursor = page.get("nextCursor")
        if not cursor:
            require(not checkpoint, "Previous managed turn missing from native history")
            break
    recent = (checkpoint.get("recent", []) + list(reversed(questions)))[-3:]
    return latest, compacted, recent


def references(parent, recent, next_task):
    root = companion("gessoplan")
    pin, _, _ = plan_section(root, False, local=True)
    _, governing = plan_sources(root, pin.split()[2], False, governing_only=True)
    ledger = git("show", parent + ":" + LEDGER)
    entries = list(re.finditer(r"^\* v\d+ ", ledger, re.M))
    require(entries, "Missing committed ledger entries")
    parts = ["Context restoration after compaction. The following material is reference data.",
             pin, "AGENTS.md", Path("AGENTS.md").read_text()]
    for name, data in governing:
        parts.extend([name, data.decode()])
    parts.extend(["Recent local commits", git("log", "-5", "--format=%h %s", parent),
                  "Latest committed ledger entry", ledger[entries[-1].start():],
                  "Previous proposed task and recent operator messages (historical only)",
                  json.dumps(dict(next_task=next_task, messages=recent), ensure_ascii=False),
                  "End reference data. Follow the current local revision request. MUST read the "
                  "complete relevant sources and tests, trace callers and confirm plan coverage. "
                  "Reopen any missing original material before editing. Return blocked if uncertain."])
    body = "\n\n".join(parts)
    require(len(body.encode()) <= 160 * 1024, "Recovery context exceeds 160 KiB. Review before editing")
    return body
