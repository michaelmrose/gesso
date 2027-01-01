# Developing Gesso with Codex and a Clojure REPL

Use this walkthrough to take one Profile O change from a question to a
reviewed local commit. You drive the conversation in native Codex. A second
terminal lets you request a number of tested commits on that same thread.

For a question alone, run `bb codex`. It skips automatic reading. Tell Codex
to discuss only if you want the checkout left untouched. Native permissions
apply. For supervised implementation, start with the full reading below.

## 1. Prepare one checkout

Open two terminals in the **same Gesso checkout root**. This matters even
when both checkouts have the same branch name. Each has its own selected
thread, checkpoints and managed REPLs.

```sh
git rev-parse --show-toplevel
git status --short --branch
git log -3 --oneline
bb help codex
bb help repl
bb help test
```

Use a clean `application-assurance` branch with numbered implementation
history. Review existing changes before starting. A local Git origin or
no origin is fine. The supervisor commits locally. You decide when to push.

- **Launcher.** Use Babashka, Python 3.9+ with `websockets` 15+, and a signed-in
  Codex CLI supporting authenticated WebSocket App Server sessions.
- **Reading.** Keep Gessoskill, Gessoplan (r5.1) and Ygg (including Shard)
  available locally. Set `GESSOSKILL_ROOT`, `GESSOPLAN_ROOT` and `YGG_ROOT`
  for nonstandard paths. The selector does no fetch. Resolve any disagreement
  between local and remote-tracking r5.1 refs before reading.
- **Development.** Use the project JDK and Clojure CLI, with the dependencies
  and native tools for the selected tests. Check `codex mcp list` for
  ClojureMCP. Our CLI configuration uses the `:cli-assist` profile. If missing,
  [ClojureMCP](https://github.com/bhauman/clojure-mcp) provides the tools
  installed and registered by these one-time commands.

```sh
clojure -Ttools install-latest :lib io.github.bhauman/clojure-mcp :as mcp
codex mcp add clojure-mcp -- clojure -Tmcp start :config-profile :cli-assist
```

## 2. Read and agree on a change in terminal one

```sh
bb codex --preview | less
bb codex --context full --effort medium
```

Preview is local and can contain unpublished source. Full reading spends
model allowance before the discussion opens. To measure a small sample,
**replace** the second command with `bb codex --context full --effort medium --max-stages 1`.
Inspect `bb codex --status`, then finish with
`bb codex --resume THREAD_ID --context full --effort medium` using the
printed ID. Reuse the same extra `--include` paths. Medium selects reasoning
effort. Add `--model ID` to choose a specific supported model.

Once the native prompt opens, discuss the next observable behavior. For
example, ask Codex to investigate writer isolation.

> Discuss only. Trace a Claim writer from deployment selection to the
> live owner check. Show where a mismatched worker would be refused,
> which test exercises it and what legitimate case must still succeed.
> If that case is covered, identify the next unresolved behavior.

Use Gessoplan for intent, the [obligation ledger](claim-proof-obligation-ledger.org)
for prior evidence and current source and tests for actual behavior.
The [inventory](gesso-inventory.txt) connects topics to files. Try these
queries in terminal two to check the scope of the example.

```sh
bb codex:inventory --architecture database-ownership
bb codex:inventory --context database-ownership --depth 1 --manifest
```

Open the relevant files. A reading acknowledgment records delivery and
cannot guarantee recall after compaction. The supervisor restores selected
plan sections and recent direction after compaction. Ask Codex to reopen
the owning functions, callers and tests if its explanation loses detail.

## 3. Use the right REPL for the change

Codex can start and restart the JVMs itself. Ask it to reproduce the
behavior, change the smallest relevant code path and run both the positive
case and the counterexample. These commands also work for manual inspection
when a batch is idle.

```sh
bb repl:start jvm --edn
bb repl:status --edn
```

Choose `jvm` for ordinary assurance work, `formal` for Recife/TLC, `typed`
for Typed Clojure, `ansatz` for proofs, `aleph` for HTTP/SSE, `cljs` for
compilation or `browser` for outbox browser development. Multiple modes can
coexist. Use the **actual port** returned for the running mode. Preferred
ports start at 10000 and can move when occupied.

Pass that port to ClojureMCP's `clojure_eval`. Before loading application
code, verify the returned checkout and mode with this expression.

```clojure
[(System/getProperty "user.dir") (System/getProperty "gesso.repl.mode") (clojure-version)]
```

Reload ordinary function edits and their tests. Reload macro consumers
too. Restart after changing protocols, records, dependencies, JVM options
or branches, then reconnect and verify the port again. For example, use
`bb repl:restart jvm --edn`. See [AGENTS.md](../AGENTS.md#choose-a-local-repl)
for lifecycle rules. The browser and CLJS REPLs run on the JVM. Exercise
JavaScript and Chromium separately.

## 4. Request one commit in terminal two

Leave the discussion thread open and idle. Run the following in order.

```sh
bb revisions 1
git status --short --branch
git show --stat HEAD
git show HEAD
```

Check the supervisor's result before attributing HEAD to this attempt.
Codex reports the edited Clojure source, tests and appended ledger entry.
The supervisor runs `bb test:quick`, checks the staged files against the
tested changes and verifies the local commit. Only that commit counts.
Use a separate, explicitly scoped maintenance change for documentation
or tooling outside the managed file set.

Review whether the new test reaches the real decision, whether a valid
case still works and whether the ledger claims only what was observed.
A quick pass can miss changes outside its selected tests.

| Question | Command |
| --- | --- |
| Does the focused formal suite pass? | `bb test:formal` |
| Does the production runtime work in Chromium with HTMX and SSE? | `bb test:browser:integration` |
| Are there wider regressions across the suite? | `bb test -n 6` |
| Do we need fresh native Profile O evidence for this checkout? | Read `bb help qualify` before `bb qualify:operational -n 6` |

Ygg manages the isolated workspaces and Shard runs the parallel jobs.
Run broader checks between batches. Reserve expensive qualification for
a specific evidence question. The recovery option deliberately interrupts
an attempt. Review [Profile O requirements](claim-profile-selection.md)
before using it. A passing job report alone cannot establish release admission.

## 5. Keep control of a longer batch

After reviewing the first commit, request **additional** revisions in
terminal two. Keep terminal one on the same conversation.

```sh
bb revisions 10 &
```

When you want to redirect the work, run `bb revisions pause`. Wait for
**Paused** and the completed count. The current revision finishes first.
Discuss the change of direction in terminal one without editing files.
When idle, run `bb revisions continue &` in terminal two. If three of ten
commits were verified, seven remain. Starting another `bb revisions 10`
would request a new count.

## 6. Return after an interruption

Start with `bb codex --status` in the original checkout. Inspect
`batchCheckpoint`, the thread ID, Git status, staged and unstaged diffs,
and any new files. Stopping the supervisor can leave Codex working.

| Situation | What to do |
| --- | --- |
| Reading stopped before discussion | Resume with the same ID and `--context full` to retry changed or unconfirmed stages. |
| Paused for discussion | Wait for idle, then use `bb revisions continue &`. |
| Managed edit waiting for a usage reset | Leave both processes running. Check `waitingForReset` and the UTC deadline. Context exhaustion and missing reset times require inspection. |
| Supervisor stopped during a batch | If the launcher closed, reopen with `bb codex --resume THREAD_ID` **without full reading**. Avoid new turns. Once idle, run `bb revisions recover &`. |
| Recovery asks about partial edits | Review all changed and untracked files first. Use `bb revisions recover --accept-edits` only if those edits belong to the interrupted turn. |
| Abandon the saved remainder | Once paused or stopped, use `bb revisions cancel`. Files, commits and the conversation remain. |

Codex stores the resumable conversation. The supervisor stores checkout
checkpoints separately. If a Gessohistory checkout is available, the
launcher also archives finished turns privately under its ignored `.local/`
directory. Check `lastArchive` in status. Keep private history out of Git.

See the [Codex operator reference](codex-next.md) for reading budgets,
archive contents, recovery checks and inventory queries.
