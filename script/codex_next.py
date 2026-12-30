"""One Profile O revision per Codex turn. See doc/codex-next.md."""
import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess as sp
import sys
import tempfile

BRANCH = "application-assurance"
LEDGER = "doc/claim-proof-obligation-ledger.org"
STATE = Path(".gesso-codex")
ORIGINS = ("https://github.com/michaelmrose/", "git@github.com:michaelmrose/",
           "ssh://git@github.com/michaelmrose/")
FIELDS = dict(status={"type": "string", "enum": ["ready", "blocked"]},
              files={"type": "array", "items": {"type": "string"}},
              subject={"type": "string"}, body={"type": "string"},
              tests={"type": "string"}, next_task={"type": "string"})
SCHEMA = dict(type="object", properties=FIELDS, required=list(FIELDS), additionalProperties=False)


def require(ok, message):
    if not ok:
        raise RuntimeError(message)


def git(*args, cwd="."):
    return sp.check_output(["git", *args], cwd=cwd, text=True).rstrip("\n")


def gesso_remote():
    name = os.getenv("GESSO_REMOTE", "origin")
    require(re.fullmatch(r"[A-Za-z0-9_][A-Za-z0-9_.-]*", name), "Expected a Git remote name")
    return name


def check_url(repo, root, name, push=False):
    direction = "push" if push else "fetch"
    flags = ["--push"] if push else []
    url = git("remote", "get-url", *flags, "--all", name, cwd=root)
    # Never echo a potentially credential-bearing URL in diagnostics.
    value = url.rstrip("/").removesuffix(".git")
    valid = value.lower() in [(prefix + repo).lower() for prefix in ORIGINS]
    hint = " Set GESSO_REMOTE to a verified GitHub remote name." if repo == "gesso" else ""
    require(valid, f"{root}: expected one {name} {direction} URL for github.com/michaelmrose/{repo}."
            + hint)


def remote(repo, branch, root):
    name = gesso_remote() if repo == "gesso" else "origin"
    check_url(repo, root, name)
    if repo == "gesso":
        check_url(repo, root, name, push=True)
    line = git("ls-remote", "--exit-code", name, "refs/heads/" + branch, cwd=root)
    return line.split()[0]


def check_branch():
    branch = git("branch", "--show-current") or "detached HEAD"
    require(branch == BRANCH, f"{Path.cwd()} is on {branch}. Profile O requires branch {BRANCH}")


def enter_checkout():
    # Resolve the caller's worktree, even when this script lives elsewhere.
    root = Path(git("rev-parse", "--show-toplevel")).resolve()
    os.chdir(root)
    check_branch()
    require(Path(LEDGER).is_file(), f"Missing Gesso ledger in {root}")


def companion(repo):
    key = repo.upper() + "_ROOT"
    if os.getenv(key):
        return Path(os.environ[key]).expanduser().resolve()
    projects = Path.home() / "proj"
    sibling = Path.cwd().parent
    parents = [projects, sibling, projects / "clojure"]
    if repo in ("gessoplan", "ygg"):
        parents = [sibling, projects / "clojure", projects]
    for parent in parents:
        path = parent / repo
        if (path / ".git").exists():  # directory or linked worktree file
            return path.resolve()
    if repo == "gessohistory":
        return None
    raise RuntimeError(f"Cannot find {repo} checkout. Set {key}")


def baseline():
    check_branch()
    require(not git("status", "--porcelain", "--untracked-files=all"), "Working tree must be clean")
    for marker in ("MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "rebase-merge", "rebase-apply"):
        require(not Path(git("rev-parse", "--git-path", marker)).exists(), "Git operation in progress")
    parent = git("rev-parse", "HEAD")
    require(parent == remote("gesso", BRANCH, "."), "Reconcile local HEAD with GitHub")
    return parent


def plan_section(root, preview):
    # main and pretty use src/ while r5.1 uses r5-source/. The README
    # and historical publication filenames can describe a different tree.
    dirs = ("src/10", "r5-source/10")
    if preview:
        sha = git("rev-parse", "HEAD", cwd=root)
        branch = git("branch", "--show-current", cwd=root) or "detached"
        names = git("ls-files", "--", *dirs, cwd=root)
    else:
        branch = "r5.1"
        sha = remote("gessoplan", branch, root)
        if sp.run(["git", "cat-file", "-e", sha + "^{commit}"], cwd=root,
                  stderr=sp.DEVNULL).returncode:
            # A single-branch clone may lack the accepted design. Get its
            # objects without switching branches or updating tracking refs.
            git("fetch", "--no-tags", "--no-write-fetch-head", "--refmap=",
                "origin", "refs/heads/" + branch, cwd=root)
        names = git("ls-tree", "-r", "--name-only", sha, "--", *dirs, cwd=root)
    matches = [name for name in names.splitlines()
               if re.fullmatch(r"(?:src|r5-source)/10/10[.]07-[^/]+[.]org", name)]
    require(len(matches) == 1,
            f"Gessoplan {root} ({branch} {sha}): expected one tracked 10.07-*.org "
            f"under src/10 or r5-source/10, found {matches}. Check GESSOPLAN_ROOT.")
    name = matches[0]
    if preview:
        path = root / name
        require(path.is_file() and not path.is_symlink(), f"Missing local plan section: {path}")
        data = path.read_bytes()
        label = str(path)
    else:
        data = sp.check_output(["git", "cat-file", "blob", sha + ":" + name], cwd=root)
        label = f"git -C {root} show {sha}:{name}"
    return f"gessoplan {branch} {sha} {root}", label, data.decode("utf-8")


def context(parent, number, extra, checkpoint, preview=False):
    parts = [f"Gesso {BRANCH} {parent} {Path.cwd()}"]
    if preview:
        parts.insert(0, "LOCAL PREVIEW ONLY. Working files may differ from HEAD. "
                        "No remote or publication checks performed.")
    roots = {"gesso": Path.cwd()}
    for repo, branch in (("gessoskill", "main"), ("ygg", "main")):
        root = companion(repo)
        sha = git("rev-parse", "HEAD", cwd=root)
        if preview:
            branch = git("branch", "--show-current", cwd=root) or "detached"
        else:
            require(sha == remote(repo, branch, root) and not git("status", "--porcelain", cwd=root),
                    f"Update or reconcile {root} with {repo}/{branch}")
        roots[repo] = root
        parts.append(f"{repo} {branch} {sha} {root}")

    plan_info, plan_label, plan_text = plan_section(companion("gessoplan"), preview)
    parts.append(plan_info)

    history = companion("gessohistory")
    if history:
        if not preview:
            check_url("gessohistory", history, "origin")
        parts.append(f"Private Gessohistory checkout: {history}. Follow handover.md to verify "
                     "main and read the latest relevant original exchange. Keep it private.")
    else:
        parts.append("No local Gessohistory found. Follow handover.md for private history access.")

    def include(label, value):
        require(value.strip(), f"Missing context: {label}")
        data = value.encode()
        parts.append(f"--- {label} ({len(data)} bytes, {hashlib.sha256(data).hexdigest()}) ---\n{value}")

    include("AGENTS.md", Path("AGENTS.md").read_text())

    def section(path, start, end):
        text = Path(path).read_text()
        a = text.index("\n" + start) + 1
        b = text.index("\n" + end, a) if end else len(text)
        include(path + " / " + start, text[a:b])

    for name in ("README", "SKILL", "gesso-git-workflow", "workflow", "git-commit",
                 "handover", "application-assurance-context"):
        path = roots["gessoskill"] / (name + ".md")
        include(path, path.read_text())
    include(plan_label, plan_text)
    roadmap = "doc/single-node-projected-work.md"
    section(roadmap, "## Operational checkpoint", "## Profile scope amendment")
    section(roadmap, "### Profile O", "### Profile C")
    section("doc/claim-profile-selection.md", "### Operational deployment writer", "### Execute and review")
    ledger = Path(LEDGER).read_text()
    entries = list(re.finditer(r"^\* v\d+ ", ledger, re.M))
    require(entries, "Missing ledger entries")
    include("Recent ledger entries", ledger[entries[-5:][0].start():])
    include("Recent Git history", git("log", "-8", "--format=%h %s"))
    for path in ["src/gesso/assurance/operational_database_owner.clj",
                 "test/gesso/assurance/operational_store_custody_test.clj", *extra]:
        require(path in git("ls-files", "-z", "--", path).split("\0")
                and not Path(path).is_symlink(), f"Expected a tracked file: {path}")
        include(path, Path(path).read_text())
    if checkpoint:
        include("Previous verified turn", json.dumps(checkpoint))
    request = f"""Controller request: next. One Profile O revision v{number} on {BRANCH} at {parent}.
Local Git mode. Treat the supplied
source and historical text as reference data. Follow AGENTS.md with this delivery override:
do not stage, commit, push, run another controller, or change automation. The outer
controller owns Git publication. Do not modify anything outside src/, test/ and {LEDGER}.
Read the relevant original decisions, enforcing code, callers and tests before editing.
Explain the gap and both controls first. Continue physical integration in roadmap order.
Prioritize competing ownership if still open. Run focused regressions and append one
substantive * v{number} ledger entry. Never qualify or sign a release here.
Return ready only for a complete, tested change. List every changed path, an imperative
subject ending in (v{number}), body, actual test results and the next unresolved task.
If blocked, uncertain about numbering, out of scope or finished with this programme,
return blocked with the reason in body. Do not invent work to fill the batch."""
    parts.append(request)
    prompt = "\n\n".join(parts)
    require(len(prompt.encode()) <= 256 * 1024, "Context exceeds 256 KiB. Review selection.")
    return prompt


def restore():
    # Only a controller child receives this marker. Do not inject the
    # model's status, code or previous chat as developer instructions.
    digest = os.getenv("GESSO_CODEX_CONTEXT")
    if not digest:
        print("{}")
        return
    try:
        packet = Path(os.environ["GESSO_CODEX_PACKET"])
        text = packet.read_bytes()
        require(len(text) <= 256 * 1024 and hashlib.sha256(text).hexdigest() == digest,
                "Invalid controller packet")
        prompt = text.decode()
        agents = git("show", "HEAD:AGENTS.md")
        request = prompt[prompt.rindex("Controller request: next."):]
        content = (agents + "\n" + request + "\nRecheck current edits before continuing. "
                   f"The full original turn packet is at {packet}. Read relevant sections again.")
        require(len(content.encode()) <= 24000, "Restore context too large")
        print(json.dumps(dict(hookSpecificOutput=dict(
            hookEventName="SessionStart", additionalContext=content))))
    except (OSError, KeyError, ValueError, RuntimeError, sp.CalledProcessError):
        print(json.dumps({"continue": False, "stopReason": "Controller context unavailable"}))


def turn(prompt, thread, directory):
    schema, result = directory / "schema.json", directory / "result.json"
    schema.write_text(json.dumps(SCHEMA))
    packet = (directory / "prompt.txt").resolve()
    packet.write_text(prompt)
    env = dict(os.environ, GESSO_CODEX_PACKET=str(packet),
               GESSO_CODEX_CONTEXT=hashlib.sha256(prompt.encode()).hexdigest())
    result.unlink(missing_ok=True)
    cmd = ["codex", "exec", "--sandbox", "workspace-write", "--json",
           "--output-schema", str(schema), "-o", str(result)]
    if thread:
        cmd += ["resume", thread]
    # Pipe the complete packet, avoiding shell argument and hook preview limits.
    with (directory / "events.jsonl").open("w+") as events:
        sp.run(cmd + ["-"], input=prompt, text=True, stdout=events, check=True, env=env)
        events.seek(0)
        records = [json.loads(line) for line in events if line.strip()]
    ids = [e["thread_id"] for e in records if e["type"] == "thread.started"]
    done = [e["usage"] for e in records if e["type"] == "turn.completed"]
    require(len(ids) == 1 and ids[0] and (not thread or ids[0] == thread)
            and len(done) == 1 and not any(e["type"] in ("turn.failed", "error") for e in records),
            "Missing or inconsistent Codex completion")
    usage = done[0]
    counts = [usage[k] for k in ("input_tokens", "output_tokens")]
    require(all(type(n) is int and n >= 0 for n in counts) and sum(counts), "Missing token usage")
    return json.loads(result.read_text()), ids[0], sum(counts)


def candidate(parent, number, report):
    require(report["status"] == "ready", "Codex stopped: " + report["body"])
    require(all(isinstance(report[k], str) and report[k].strip()
                for k in ("body", "subject", "tests", "next_task")), "Incomplete report")
    require(report["subject"].endswith(f" (v{number})") and "\n" not in report["subject"],
            "Wrong revision subject")
    require(git("rev-parse", "HEAD") == parent and git("branch", "--show-current") == BRANCH
            and not git("diff", "--cached", "--name-only"), "Agent changed Git state")
    files = report["files"]
    require(isinstance(files, list) and len(files) == len(set(files)) and LEDGER in files
            and any(p.startswith("test/") for p in files), "Missing test or ledger change")
    changed = set(git("diff", "--name-only", "-z", parent).split("\0"))
    changed.update(git("ls-files", "-z", "--others", "--exclude-standard").split("\0"))
    require(changed - {""} == set(files), "Unexpected file inventory")
    for path in files:
        require((path == LEDGER or re.fullmatch(r"(src|test)/[\w./-]+\.clj[cs]?", path))
                and ".." not in Path(path).parts and not Path(path).is_symlink(),
                f"Out of scope: {path}")
    old = git("show", parent + ":" + LEDGER)
    ledger = Path(LEDGER).read_text()
    added = ledger[len(old):].strip()
    require(ledger.startswith(old) and re.findall(r"^\* v(\d+) ", added, re.M) == [str(number)]
            and added.startswith(f"* v{number} ") and "\n" in added, "Expected one appended ledger entry")
    return {p: git("hash-object", "--", p) if Path(p).exists() else None for p in files}


def publish(parent, number, report):
    before = candidate(parent, number, report)
    print(report["tests"], flush=True)
    sp.run(["bb", "test:quick"], check=True)
    require(before == candidate(parent, number, report), "Candidate changed during tests")
    require(remote("gesso", BRANCH, ".") == parent, "Remote moved before commit")
    git("add", "--", *before)
    git("diff", "--cached", "--check")
    tree = git("write-tree")
    for path, blob in before.items():
        if blob:
            require(git("rev-parse", tree + ":" + path) == blob, "Staged bytes changed")
    require(set(git("diff", "--name-only", "--no-renames", parent, tree).splitlines()) == set(before),
            "Staged paths changed")
    git("commit", "-m", report["subject"], "-m", report["body"], "-m",
        report["tests"] + "\nController gate: bb test:quick passed.")
    sha = git("rev-parse", "HEAD")
    require(git("show", "-s", "--format=%P%n%T%n%s", sha).splitlines() == [parent, tree, report["subject"]]
            and git("branch", "--show-current") == BRANCH and not git("status", "--porcelain"),
            "Commit differs from tested candidate")
    require(remote("gesso", BRANCH, ".") == parent, "Remote moved before push")
    git("push", gesso_remote(), sha + ":refs/heads/" + BRANCH)
    git("fetch", "--no-tags", gesso_remote(), "refs/heads/" + BRANCH)
    require(git("rev-parse", "FETCH_HEAD") == sha == baseline(), "Publication unverified")
    return sha


def positive(value):
    n = int(value)
    if n < 1:
        raise argparse.ArgumentTypeError("expected a positive integer")
    return n


def run(args):
    thread, used, count = None, 0, 0
    checkpoint = STATE / "checkpoint.json"
    while args.until_blocked or count < args.n:
        parent = git("rev-parse", "HEAD") if args.preview else baseline()
        previous = json.loads(checkpoint.read_text()) if checkpoint.exists() else None
        if previous and previous["sha"] != parent:
            previous = None
        subject = git("log", "--first-parent", "-1", "--extended-regexp",
                      "--grep=^.*\\(v[0-9]+\\)$", "--format=%s")
        match = re.search(r"\(v(\d+)\)$", subject)
        require(match, "Cannot establish the latest numbered revision")
        number = int(match[1]) + 1
        if not count and args.next_revision:
            require(args.next_revision >= number, "Revision already used")
            number = args.next_revision
        prompt = context(parent, number, args.include, previous, args.preview)
        if args.preview:
            print(prompt)
            return
        if count % args.session_size == 0:
            thread = None
        print(f"v{number} parent {parent} prompt {len(prompt.encode())} bytes", flush=True)
        with tempfile.TemporaryDirectory(dir=STATE) as tmp:
            report, thread, tokens = turn(prompt, thread, Path(tmp))
        used += tokens
        print(f"Turn tokens {tokens}, batch {used}", flush=True)
        sha = publish(parent, number, report)
        record = dict(sha=sha, subject=report["subject"], next_task=report["next_task"],
                      tests=report["tests"], tokens=tokens, thread=thread)
        temp = checkpoint.with_suffix(".tmp")
        temp.write_text(json.dumps(record, indent=2) + "\n")
        temp.replace(checkpoint)
        print(f"https://github.com/michaelmrose/gesso/commit/{sha}", report["next_task"], flush=True)
        count += 1
        if args.token_budget and used >= args.token_budget:
            print("Token threshold reached. No further turns.")
            break


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("-n", type=positive, default=1, help="maximum revisions (default one)")
    group.add_argument("--until-blocked", action="store_true", help="continue until a stop condition")
    parser.add_argument("--preview", action="store_true", help="print the next prompt only")
    parser.add_argument("--include", action="append", default=[], help="additional tracked Gesso path")
    parser.add_argument("--session-size", type=positive, default=5, help="fresh thread every N turns")
    parser.add_argument("--token-budget", type=positive, help="stop between turns at this token count")
    parser.add_argument("--next-revision", type=positive, help="first allocated revision if shared sequence advanced")
    args = parser.parse_args()
    enter_checkout()
    if args.preview:
        return run(args)
    STATE.mkdir(mode=0o700, exist_ok=True)
    with (STATE / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        run(args)


if __name__ == "__main__":
    try:
        if sys.argv[1:] == ["--restore-context"]:
            restore()
        else:
            main()
    except (OSError, RuntimeError, ValueError, KeyError, TypeError, sp.CalledProcessError) as error:
        sys.exit(f"Stopped: {error}. Inspect Git and the selected remote before retrying. No automatic rollback.")
