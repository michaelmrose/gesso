# Working on Gesso with Codex

Gesso is a Clojure framework for server-rendered HTMX applications on Biff
and XTDB. It includes Live, Choreo and application assurance. Keep ordinary
application code simple. Put reusable checks and coordination in the framework.

## Understand the request

- Follow the maintainer's current scope. Questions, proposals and reviews
  do not authorize edits or publication.
- During authorized development, `next` means finish one coherent revision,
  test it, commit it, push it to GitHub and verify the remote result.
  Resume unfinished work first. A repeated `next` does not skip a revision.
- For Profile O, prioritize missing functionality and tests at real enforcing
  boundaries. Keep developing between expensive qualification runs. Do not
  freeze the branch, repeat successful runs or add infrastructure without
  identifying the specific question that requires it.

### Controller-managed turns

For a **Native local revision** controller request from `bb revisions`,
the supervisor owns the local commit. Never fetch, compare against a
remote, push or require a GitHub origin in this mode. This overrides the
publication instructions throughout this file. A local parent may include
unpublished commits. Follow the latest discussion for scope.

When the **current** prompt contains the controller request and the
controller has provided a turn packet, follow [codex-next.md](doc/codex-next.md).
For a **reading** request you MUST read the complete supplied range in
order, report the last line and constraints, and stop. Never edit, run
commands or publish during reading. If coverage is uncertain, report
blocked. Only the subsequent **next** request authorizes implementation.
After compaction recover the current stage before acknowledging it.
The controller supplies the local Git baseline and handles staging, commit,
push and remote verification. Do not run those steps yourself, invoke a
nested controller, or edit the controller and its state. Work on one
allocated Profile O revision. Inspect enforcing code and run focused tests.
Report every changed path and the actual test results. Return blocked for
a failed check, uncertain revision allocation, missing required evidence,
a decision for the maintainer, or a task outside the permitted scope.
Use the current thread and latest verified handover first. A continuation
may omit unchanged sections. Reopen relevant originals after context loss
or when evidence is missing. Consult the latest relevant indexed exchange
for unresolved decisions only. Never scan the whole history or stage the
private local turn archive. The operator can inspect `bb codex:status`.
In the `bb codex` terminal, **discussion only** applies to the current
question, including plain `next`. The terminal handles `/next` and `/run N`
itself and sends one managed edit request at a time. During a pause,
keep partial edits intact. On a managed continuation inspect the diff,
apply the intervening discussion and rerun checks. Follow the operator's
direction from the discussion within that scope. Return to read-only
discussion when the controller asks a question. Outside this controller,
ordinary interactive `next` retains the full delivery procedure below.

## Recover context before editing

On a fresh session or after context loss, establish the following. On a
continuing turn refresh what changed. Never assume another chat is loaded.

1. Use the Git root of the directory you started in. Never substitute another
   Gesso checkout. Look for Gessoskill and private Gessohistory under
   `~/proj/` unless overridden. See [controller paths](doc/codex-next.md).
   Inspect `git status --short --branch`, remotes, HEAD, recent subjects and
   local changes, including staged files. Verify the remote points to
   `michaelmrose/gesso` and fetch the active `application-assurance` branch.
   Compare full local and remote SHAs. Account for unpushed work and pending
   deliveries. Preserve unrelated edits. Never reset, stash, switch branches
   or overwrite work to make a checkout look clean.
2. Read [Gessoskill main](https://github.com/michaelmrose/gessoskill/blob/main/README.md)
   and its `SKILL.md`, `gesso-git-workflow.md`, `workflow.md`, `git-commit.md`
   and `handover.md`. Follow the task-specific reading in SKILL.md.
   Resolve the current heads of Gessoskill main, Gesso application-assurance,
   Gessoplan r5.1 and Ygg main (including Shard), all under michaelmrose.
   Record the full SHAs and actual paths. Locate checkouts by remote identity,
   without assuming directory names. Use the local Gesso working tree for
   edits and tests. Distinguish local changes from committed source.
3. Follow the Gessoskill README acquisition procedure for required snapshots.
   When exact Actions artifacts are requested, download all four at the
   resolved heads, verify workflow, revision metadata, checksums and archive
   safety, and report verified SHAs and extraction paths before development.
   A local checkout does not satisfy an explicit artifact requirement.
   Report failures and stop affected work. Never extract over a working tree.
4. For continuation, use the latest supplied handover and follow the private
   branch index procedure in `handover.md`. Read the relevant original
   exchange including corrections, decisions and unfinished work. Check its
   coverage against Git. If history lags or is unavailable, identify the gap
   and use current instructions and verified evidence where sufficient.
   Keep private history, links, credentials and machine details out of Git.
5. Read the current item in [projected work](doc/single-node-projected-work.md),
   the latest and relevant earlier [ledger entries](doc/claim-proof-obligation-ledger.org)
   and applicable profile documents. For Claim see
   [profile selection](doc/claim-profile-selection.md). Read Gessoplan's
   r5.1 README and relevant accepted sections at the verified commit.
   Inspect the Git tree. Gessoplan main and pretty use `src/01` through
   `src/12`, while r5.1 uses `r5-source/01` through `r5-source/12`.
   When another branch is checked out, use `git show <r5.1-sha>:<path>`
   in Gessoplan for additional accepted sections.
   The plan defines intended semantics. Source and dependency pins establish
   what exists. Test and proof records establish only their recorded scope.
6. Trace the public entry point through its callers, checks and effects.
   Read adjacent tests. Briefly explain the verified starting revision,
   relevant decision, remaining gap, positive case and counterexample before
   editing. Cite specific functions and documents. Skip unchanged briefings.

## Mandatory reading before Gesso implementation

Spend tokens eagerly on original material. When in doubt, **read more**.
Never skip relevant reading to conserve tokens or avoid compaction.
Keep the change focused even when the investigation spans many files.

### Gessoplan is mandatory

- Before the first implementation edit in a conversation you **MUST read
  the entire accepted Gessoplan R5.1**, Parts I–XII, in order. This also
  applies to a resumed thread with no reliable record of full coverage.
  Read the pinned README and all twelve root `gesso-unified-design-canonical-r4-*.org`
  publications it lists. The historical r4 filenames are intentional.
  The injected 10.07 section, a map, summaries and search hits cannot
  satisfy this requirement.
- Use the verified r5.1 commit even if the local branch differs. Use
  `git -C <plan-root> show <sha>:<path>` with bounded line ranges. Bring
  the actual text into model context in consecutive chunks. Check for
  truncation and recover gaps. Record the SHA, completed parts and next
  unread line in thread progress before compaction or interruption.
  Resume at that position. Never count redirected output, a checksum
  or a file listing as reading.
- On every revision you **MUST read** the governing original sections
  again before editing. For Profile O start with writer coverage (10.07),
  runtime trust (10.14) and operational application completion (11.13).
  Follow cross-references. At a new plan SHA reconcile all changes to
  previously read parts and read every new or changed part in full.
  After compaction reopen governing sections and recover reading progress.
  If coverage is uncertain, read the missing material before proceeding.

### Gesso source map and required direct reading

Start with the [file inventory](doc/gesso-inventory.txt). Look up
`$profile-o:`, `$database-ownership:` or another subject in the final
topic index. Run `bb codex:inventory database-ownership` for current
descriptions from tracked files. Follow the matching paths into source,
callers and tests. Check Git for newly added or renamed files. Use the
map to find code. You **MUST read complete Gesso source and test
namespaces directly into context** for the revision. A map, signatures,
grep output, a previous summary or a successful test alone never suffice.

| Area | Start under `src/gesso/` and follow into `test/gesso/` |
| --- | --- |
| Choreography and projection | `choreo/` semantics, projection and verification |
| Live and effects | `live/application_preflight/`, `live/browser/`, `live/outbox/`, `live/consistency/` |
| Assurance and admission | `assurance/`, `assurance/proof/`, `assurance/example/` |

For Profile O ownership work you **MUST read** this selection in full
before changing that path. Paths below are relative to the indicated root.

- Under `src/gesso/assurance/` read `operational_database_owner.clj`,
  `operational_in_process_writer.clj`, `operational_external_writer.clj`,
  `example/claim_operational.clj` and `example/claim_release_admission.clj`.
- Under `src/gesso/live/` read `outbox/host.clj`, `outbox/local_custody.clj`
  and `consistency/xtdb.clj`.
- Under `test/gesso/assurance/` read `operational_database_owner_test.clj`,
  `operational_in_process_writer_test.clj`, `operational_external_writer_test.clj`,
  `operational_store_custody_test.clj`, `operational_host_lifecycle_qualification_test.clj`
  and `example/claim_operational_test.clj`.

For every task trace the actual public entry point through callers,
registration, validation, enforcement, effects and adjacent tests. Expand
the selection to cover those paths, including upstream refusals and
negative controls. When the focus moves, select the corresponding owners,
callers and tests for that boundary. Read current bodies in full. Reuse
unchanged text still in active context. Reopen anything lost or changed.

Before editing identify the plan sections, files and functions read,
what they already enforce and the remaining gap. If required reading is
unavailable, report exactly what is missing and stop dependent work.

## Develop and test locally

- Use the existing implementation and test fixtures. Preserve obligation
  identities, assumptions, refusal reasons and negative controls. For a bug,
  reproduce the failure on the parent where practical, then show the fix
  and a legitimate case that still works. Keep changes small enough to review.
- Use the mode table below for interactive development. Run affected tests
  in a fresh process when cached state, startup, classpath, lifecycle or
  isolation matters. If a REPL is unavailable, use existing test commands.
- Run focused tests yourself. For a JVM namespace use
  `clojure -M:test -n <namespace>`. Use `bb test:quick` for smoke coverage,
  `bb test` for the sequential suite or `bb test -n 6` for six Shard workers
  when available. Check current task definitions and lane prerequisites.
  Select wider gates based on the changed behavior and regression risk.
- Before managed runs inspect `ygg status --edn`. Respect occupied workers,
  retained evidence and other processes. Do not interrupt a run or clean
  workspaces just to free capacity. Use dedicated disposable stores for
  physical tests. Never point a mutation test at a live deployment.
- Reserve `bb qualify:operational -n 6` for a specific qualification need.
  Distinguish ordinary regression results, recorded or substituted inputs,
  native execution, independent review and release eligibility. Preserve
  earlier results at their original revision. Never sign for an operator.

### Choose a local REPL

Run from the Gesso root. Here `bb repl` overrides Babashka's built-in REPL.
Use `bb repl --help` to inspect the modes. Each starts one foreground JVM
on 127.0.0.1. The launcher adds nREPL only to that invocation, preserving
the selected JVM options and replacing the test runner entry point.

| Command | Port | Aliases | Use |
| --- | ---: | --- | --- |
| `bb repl` or `bb repl jvm` | 10000 | `:test` | Ordinary JVM and assurance work |
| `bb repl formal` | 10001 | `:test:formal` | Recife and TLC |
| `bb repl cljs` | 10002 | `:dev` | ClojureScript compiler |
| `bb repl typed` | 10003 | `:typed` | Typed Clojure |
| `bb repl ansatz` | 10004 | `:ansatz` | Ansatz proofs |
| `bb repl aleph` | 10005 | `:aleph-integration` | Aleph HTTP and SSE |
| `bb repl browser` | 10006 | `:dev:outbox-browser` | Outbox browser development |

These are preferred ports. Managed starts try the next port in steps of
100 below 32768 if occupied. Use the actual port printed at startup or by
`bb repl:status`. A managed restart tries the previous assignment first.
Foreground commands use the fixed ports above.

Codex may start, reuse, restart and stop managed development REPLs as part
of normal work without asking each time. Managed commands use Linux
pidfds, /proc and Python 3.9+. The foreground commands above stay available.

| Task | Effect |
| --- | --- |
| `bb repl:status` | Inspect all modes, ports, ownership and configuration drift |
| `bb repl:start [mode]` | Start a missing JVM or reuse the running one |
| `bb repl:all` | Start missing modes and leave healthy ones running |
| `bb repl:restart [mode]` | Replace one managed JVM or start it if absent |
| `bb repl:stop [mode]` | Stop one managed JVM |
| `bb repl:restart all` or `bb repl:stop all` | Replace or stop the managed set |

Omitting the mode selects `jvm`. Keep warm JVMs across turns if useful.
Running all seven is fine. Prefer a targeted restart when only one mode
changed. Avoid interrupting other work in progress.

1. Start or reuse the required mode yourself with `bb repl:start MODE --edn`.
   Use `bb repl:all --edn` when all modes are needed. Managed commands return
   one map for a single mode or a vector for all modes, including
   `bb repl:status --edn`. Require a successful command and `:status :running`.
   Use the returned `:port` with ClojureMCP's `clojure_eval`. Never infer it
   from `:preferred-port` or an unverified listener. Only the default JVM
   writes `.nrepl-port`. Leave unmanaged listeners and other checkouts alone.
   Never evaluate against an unidentified service or production application.
2. After starting or restarting, reconnect and verify the checkout and mode
   before loading code. Evaluate
   `[(System/getProperty "user.dir") (System/getProperty "gesso.repl.mode") (clojure-version)]`.
   Check the relevant classpath. Inspect `.gesso-repl/<mode>.log` on failure.
   Preserve the ignored process records while servers are running.
3. Reload namespaces for ordinary function and test edits. Reload macro
   consumers too, or restart. Restart affected JVMs after protocol, record,
   deftype, dependency, JVM option or branch changes, or to rule out stale
   state. Status compares launch arguments, JAVA_HOME, branch and deps.edn.
   It cannot detect all source, environment or classpath changes. Verify
   lifecycle behavior independently in a fresh process. Keep Recife out of
   Closure builds and Aleph's Netty dependencies out of the default JVM.
4. The CLJS and browser modes run JVM code. Use the existing build and
   browser tasks for generated test sources, JavaScript execution and real
   Chromium checks. Keep REPL sessions separate from qualification evidence.

## Deliver one revision

1. Reconcile recent numbered commits, pending work and the shared revision
   sequence. An unnumbered maintenance commit can advance HEAD. Never infer
   the next number solely from commit count or reuse a published number.
2. Record assurance changes, actual results, limits and outstanding duties
   in the obligation ledger. Keep changing checkpoints out of this file.
3. Inspect the full diff and staged inventory. Stage only intended paths or
   hunks. Check `git diff --cached --check` and ensure the staged change
   matches the tested candidate. Exclude generated output and run evidence
   unless explicitly required. Preserve other people's staged work.
4. For an implementation revision use an imperative subject ending in
   `(vNNNN)` with the allocated number. Explain why, what was tested and
   remaining limits in the body. Follow Gessoskill for direct maintenance.
5. Confirm the remote parent is still the verified base. Push only the
   intended commit to the verified branch by normal fast-forward. If the
   branch moved, reconcile and retest affected work before publishing.
   Never force-push. After an ambiguous result check GitHub before retrying.
6. Fetch back and verify the remote SHA, parent, subject, changed paths and
   tree against the tested commit. Report the commit link, useful change,
   test counts, unrun checks, remaining obligations and next task. If a
   step failed, distinguish local edits, local commits and published work.
