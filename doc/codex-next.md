# Running Profile O revisions with staged reading

Use a dedicated clean checkout of `michaelmrose/gesso` on
`application-assurance`. **The native supervisor commits locally.** The older
`bb codex` and `bb codex:next` revision commands also push to GitHub.

## Experimental native terminal

Use this entry point for native discussion and local revision batches. It requires Python 3.9+ with `websockets` 15+
and a Codex CLI supporting authenticated WebSocket App Server sessions.
Tested on Linux with Codex CLI 0.172.0-alpha.2 and websockets 16.0.

```sh
bb codex:native
bb codex:native --status
bb codex:native --resume
bb codex:native --resume THREAD_ID
```

Run the first command at the checkout root. It opens native Codex with
your ordinary configuration. No automatic Gessoplan reading, model request,
revision loop, commit or push is performed by the launcher. Native Codex
permissions apply. The interactive controller's read-only discussion
boundary and custom slash commands do not apply here.

Use the status command from another terminal in the same checkout. It
reports the selected thread, activity, configured model and reasoning
effort when available. A null effort means no explicit value was reported.
Each checkout has an independent lock and saved thread ID. A local clone
as Git origin is fine. Plain terminal mode requires no companion checkouts.

Use one conversation per launch. Switching with native `/new` or `/resume`
does not redirect the launcher's saved selection. Finish the current turn
before exiting. The local App Server ends with this launcher, even if
Codex prints generic remote reconnection instructions. Reopen from the
shell with `bb codex:native --resume` to use the last saved selection.
Empty sessions leave that selection intact. An explicit ID must belong to
the same working directory and be readable by the current Codex account
and home. Resume failures do not start a replacement conversation.

Session metadata and server logs are private under
`$XDG_CACHE_HOME/gesso/native/` (default `~/.cache/gesso/native/`), keyed
by canonical checkout path. The live record contains a temporary server
credential. Keep this directory private. Conversation history remains in
Codex's own storage. This version has no unattended background service.

Run `python3 -B script/test_codex_native.py` with the same dependencies
as the [shared-thread test](#native-terminal-feasibility-test) to check
simultaneous launches and reconnection against a local model fixture.
The suite also kills the supervisor while a disposable edit is in
progress. It checks two outcomes separately.

- If Codex finishes while the supervisor is down, recovery reuses the
  completed report after review, even after restarting the launcher.
- If the App Server interrupts the turn, recovery requires review of the
  partial files before asking the same thread to finish that revision.

Both tests check that competing supervisors are refused, the unfinished
work survives, and the requested two revisions produce exactly two local
commits. The tests use real Git, Babashka and Codex processes with scripted
edits, a stub quick gate and no live model account.

### Automatic private Gessohistory archive

The native launcher looks for a local Gessohistory checkout at
`$GESSOHISTORY_ROOT`, then `~/proj/gessohistory`, a sibling of Gesso,
or `~/proj/clojure/gessohistory`. No GitHub remote is required. Keep
`.local/` ignored there. Use `bb codex:native --status` to see
`lastArchive` for the selected thread, including its path or a failure.
Without a history checkout the terminal still works and uses Codex's
own history.

The launcher saves one private JSON file per finished turn under
`.local/codex/gesso/BRANCH/CHECKOUT_KEY/native-THREAD_ID/`. The checkout
key distinguishes working trees on the same branch. Each record includes
the turn ID, available timestamps, status, user text, public assistant
messages and selected tool statuses. Reading packets are represented by
stage digests. Attachments, reasoning events, raw command output, tool
arguments and server credentials are excluded. Conversation text itself
may contain sensitive material. Nothing is staged, committed or uploaded.

The launcher checks for finished turns during onboarding, at idle, on
resume and when closing. It walks backwards through the selected thread
until it finds an archived turn. The first export can include earlier
turns on that thread. If an export fails, fix the reported issue and
reopen the same thread to catch up. The archive does not replace Codex's
session store or the supervisor's Git checkpoints. It is never injected
in full on startup.

### Require full reading before native discussion

From the local application-assurance checkout, first preview exactly what
would be supplied. The preview runs the inventory locally without starting
Codex. Keep its output private. Use the same optional, repeatable
`--include PATH` arguments for preview, launch and resume.

```sh
bb codex:native --preview | less
bb codex:native --context full
bb codex:native --resume THREAD_ID --context full
```

**Full reading consumes allowance before the discussion prompt opens.**
The first test selection was about 3.94 MB across 26 model turns. This
is an input byte count, not a token or subscription estimate. Plain
`bb codex:native` remains available without automatic reading. It does
not satisfy the mandatory reading requirements for implementation.

Full mode uses the existing companion directory search and environment
overrides. It reads local Gessoskill guidance, AGENTS.md, the R5.1 README
and all twelve published parts in order, the three governing sections,
inventory-selected database ownership sources and tests, and the Profile O
position including recent ledger entries and Git history. It checks the
local Ygg checkout for revision metadata. It reads the committed plan from
the local r5.1 branch or origin/r5.1 tracking ref, even on another branch.
If both exist they must agree. Update local sources yourself when needed.
No network freshness check, fetch or push runs during selection. Gesso
and Gessoskill working files can include unpublished edits.

The launcher submits each stage as a read-only turn with approvals and
network access disabled. It opens the native terminal on the same thread
only after every stage has a matching acknowledgment. On a failure, reuse
the printed thread ID with `--resume THREAD_ID --context full` to retry
unconfirmed or changed stages. A thread that failed before its first saved
turn might not be resumable. Codex may prompt you to review project hooks
on entry. Check native permissions before editing.

The checkout cache records stage digests and turn IDs per thread. These
show prior delivery and acknowledgment. They cannot establish comprehension
or continued retention after compaction or rollback. Reopen missing sources
before working. Use a fresh full launch if the saved history is unreliable.

### Run a local revision batch

Use the same checkout root in both terminals. In the first, start
`bb codex:native --context full` or resume with
`bb codex:native --resume THREAD_ID --context full`. Wait for reading to
finish, then discuss the next change in native Codex. Leave that thread
open and idle. In the second terminal run

```sh
bb revisions 1
```

For ten revisions, use `bb revisions 10` instead. Any positive count is
accepted. One connection and one checkout lock cover the batch. Each
verified local commit counts once. Discussion and reading do not count.
The next turn receives the verified parent and revision number on the
same thread. The supervisor checks that HEAD, the expected revision
number and the last completed turn still match before continuing.

A blocked response, failed check or unexpected change stops the batch.
If revision four of ten fails, the first three commits remain and seven
are outstanding. Inspect the checkpoint before recovering or cancelling
the remainder. A new invocation takes a new count.

The supervisor sends one edit turn per revision to the selected thread.
Explicit launch model and effort settings apply to this turn. It requires
a clean application-assurance checkout and a numbered revision in local
history. It accepts only reported Clojure source and test changes plus the
appended ledger entry. It runs `bb test:quick`, checks the staged files
against the tested ones, commits and prints the verified local SHA.
No origin is required. Push later when ready.

Keep the terminal on that conversation and leave Git and the workspace
alone until the command returns. The supervisor checks for competing
turns before staging but cannot lock out manual input. On failure inspect
the terminal and `git status`. Edits remain available. Stopping the second
command alone may leave the model working in the first terminal.

### Restore context after native compaction

Before each managed edit, the supervisor checks the selected thread for
Codex compaction items. The first check walks that thread's local turn
history. Later checks stop at the last acknowledged edit, including any
compaction inside that edit. The supervisor keeps a private per-thread
cursor and up to three recent operator messages (last 2,000 characters
each) in the checkout cache. It does not scan Gessohistory.

After compaction, the next edit prompt automatically includes AGENTS.md,
the original 10.07, 10.14 and 11.13 sections from the locally resolved
R5.1 commit, the latest committed ledger entry, recent Git history and
operator direction. The prior suggested task is included only when its
verified commit is still HEAD. The terminal reports the refresh size.
The extra input uses allowance within that edit. It adds no separate
model turn and does not count as another revision.

This refresh preserves the original onboarding requirement. Reopen
relevant source and test namespaces and resolve any gaps before editing.
A missing prior turn, incomplete turn details or a refresh over 160 KiB
stops submission. Manual discussion stays under native Codex control.

### Pause for discussion

Keep native Codex open in terminal one. In terminal two, run the batch
in the background so the shell remains available for control commands.

```sh
bb revisions 10 &
```

When you want to discuss the direction, run `bb revisions pause` in the
same checkout. Wait for **Paused at N/10** before typing in Codex. The
request lets the current revision finish testing and committing. A failed
revision stops the batch normally. If the last revision finishes, there
is nothing left to pause. A foreground batch accepts the same request
from another shell.

Use `bb codex:native --status` to see the paused thread and counts. Talk
in that conversation and leave Git and the working tree unchanged. Once
the conversation is idle, run

```sh
bb revisions continue &
```

Continuation requires the same thread, the earlier turn still in its
history, a clean checkout, and the same HEAD and next revision number.
Discussion consumes no revisions. The private checkout cache holds the
paused count until continuation or `bb revisions cancel`. Cancel drops
the saved remainder. It leaves commits, files and the thread alone.
An active batch must reach a pause before cancellation.

### Recover after a process or machine restart

Run `bb codex:native --status` in the original checkout. Look for
`batchCheckpoint`. It names the thread, phase, revision and count at
the last checkpoint. A commit may have landed since that checkpoint.
If only the supervisor exited, keep the same native session open.
If the launcher also exited, reopen its exact thread in terminal one.

```sh
bb codex:native --resume THREAD_ID
```

Skip full onboarding here. New turns can invalidate the checkpoint.
Wait until the terminal is idle, then run in terminal two

```sh
bb revisions recover &
```

Recovery restores the original revision count and explicit model and
effort settings. It checks the current thread and Git state before acting.

- An interrupted edit must match the recorded controller input. Inspect
  `git status`, diffs and new files if work changed during that turn.
  Only after reviewing those files use `bb revisions recover --accept-edits`.
  This applies only to the editing phase. It cannot override a changed
  parent, a different conversation, or a mismatch after testing.
- A saved reset wait uses the original deadline. A saved check runs
  the quick gate again on unchanged files without requesting a new edit.
- A staged, tested tree can be committed if it still matches. If Git
  already committed it, recovery verifies the parent, tree and subject
  and counts it once.

Missing turn evidence, an ambiguous submission, a changed checkout or
an incomplete staging operation can prevent recovery. Review the work
and use `bb revisions cancel` to discard the checkpoint if necessary.
No command resets files or unstages work. Checkpoints contain private
controller prompts, reports and Git metadata in the checkout cache.
They require the same cache, checkout path and Codex history to survive.
Recovery is explicit. No service starts at boot.

### Wait for a usage reset during a revision

A confirmed Codex usage-limit failure during a managed edit automatically
puts the supervisor to sleep. Keep both processes running. Check
`bb codex:native --status` for `waitingForReset`, the revision number and
the UTC deadline. The supervisor uses an explicit reset timestamp when
provided. Otherwise it reads account limits once and waits for the latest
reset among exhausted Codex windows. It makes no model requests while
waiting. A pause request still takes effect after the revision commits.

At reset the supervisor checks the session, last turn, branch, parent,
index and partial edits. If unchanged, it asks the same conversation to
finish the same revision. Only a verified commit advances the count.
Manual conversation or edits during the wait can stop the retry.
A missing or stale reset time, context exhaustion or connection failure
stops the batch. Inspect the checkout before restarting. This automatic
wait applies to `bb revisions` only. Onboarding and manual conversation
retain their existing behavior.

### Budget native onboarding

To measure one stage before committing more allowance, run

```sh
bb codex:native --context full --effort medium --max-stages 1
bb codex:native --status
```

This requests medium explicitly. The model must support that setting.
Use `--model ID` to select a model for reading or omit it to inherit the
thread configuration. The launcher displays the requested or configured
settings before sending input. App Server turn overrides may persist into
discussion. Check the native model selector afterward. A default effort
does not establish which level the service applied.

Limits apply to new stages in **one invocation**. Combine them as needed.

| Option | When the launcher stops |
| --- | --- |
| `--max-stages N` | Before starting more than N reading stages |
| `--max-bytes N` | Before total new UTF-8 prompt bytes would exceed N |
| `--token-budget N` | After measured total tokens reach N, or before proceeding without a measurement |

The token threshold can overshoot by a whole stage. It includes cached
tokens and is not a spending cap. Prompt bytes exclude conversation
history, model output and server instructions. No limit truncates a file
or waives reading. When stages remain, the terminal stays closed and the
launcher prints a resume command retaining the options and included paths.
Increase a byte limit if the next stage is larger. Remove limits from the
resume command to finish all remaining stages. Once all stages are
acknowledged the terminal opens. Reading limits do not restrict discussion.

`--status` shows the most recent reading invocation for the selected thread
under `lastOnboarding`, including elapsed seconds, pending work and measured
token counts. Cached input and reasoning output are subsets of input and
output. Compare measured stages with started stages before treating totals
as complete. `lastRequestTokens` and `contextWindow` describe the last
reported request and available capacity, not guaranteed retained history.
Compactions count observed completed compaction items.

When available, `before` and `after` show account-wide percentages used,
window lengths in minutes and UTC reset times. Live status also requests
current `accountWindows`. Concurrent work and window resets can affect
these numbers. Missing snapshots are null, not zero. No account identifiers
or credentials are written to the reading report.

## First supervised run

After checking the [requirements](#requirements-for-live-runs), run
`git pull --ff-only` on the clean branch tracking the intended remote.
Inspect `bb codex --preview | less`, then start `bb codex --wait`.
The live session reads the project before opening discussion. Ask which
Profile O obligation to address and what test would demonstrate it.

Type `/next` to authorize one revision. Review the verified commit and
ask follow-up questions in the same thread. For a longer session use
`/run 3`. Type `/pause` to discuss work in progress or `/stop` to finish
the current revision first. Wait for the discussion prompt, give direction
and use `/continue` to resume remaining work. At the prompt, `/quit` exits.
Use `bb codex:status` to inspect managed progress and
`bb codex --resume ID --wait` to reopen the [conversation](#interactive-discussion).

## Find the relevant files

The [repository inventory](gesso-inventory.txt) describes each tracked file
and ends with a topic index. Search for `$database-ownership:` or run
`bb codex:inventory database-ownership` to see the matching descriptions.
List subjects with `bb codex:inventory --topics`. Use `bb codex:inventory`
for the complete current guide. It reads the Git
index for membership and working files for descriptions, without running
the indexed code. It excludes ignored local state and untracked additions.

The committed inventory is a snapshot. For maintenance, stage new paths
first, add missing purposes to `:notes` in `script/inventory.edn`,
review cross-cutting topics and run `bb codex:inventory --write`. Inspect
the diff, then use `bb codex:inventory --check` to check reproducibility.
The inventory runs directly in Babashka. Run
`bb script/test_gesso_inventory.clj` for native tests. During migration
`python3 script/gesso_inventory.py` remains a comparison tool with its
own snapshot of the original metadata. It is outside the live task.
The guide extracts leading Python docstrings as text. For unusual
formats supply an explicit description in EDN.
Managed Profile O turns must leave the guide and generator unchanged.
A topic list cannot establish exhaustiveness or actual reachability.

### Structured inventory

Use `bb codex:inventory --edn database-ownership` for a single topic or
`bb codex:inventory --edn` for all tracked files. Both write one EDN
value to stdout. For example, inspect the public declarations of the
selected JVM sources without loading the application.

```sh
bb codex:inventory --edn database-ownership > /tmp/gesso-owners.edn
bb -e '(doseq [f (:files (clojure.edn/read-string (slurp "/tmp/gesso-owners.edn")))
               :let [jvm (get-in f [:platforms :clj])]
               :when jvm]
         (prn (:path f) (:provides jvm)))'
```

The top-level map has `:format :gesso/file-inventory`, `:version 1`,
a path-ordered `:files` vector and a `:topic-index` from topic strings
to paths within this selection. Each file has a path, kind, subsystem
when identifiable from the path, purpose, topic names, byte size and
line count. Descriptions and topics use the text guide's navigation rules.

For Clojure sources, Edamame reads the full file with reader evaluation
disabled. Under `:platforms` each applicable `:clj` or `:cljs` record has
`:namespace` (nil for standalone scripts), `:requires`, `:provides`,
`:tests` and `:definitions` with form, name, one-based line, privacy and
test flags. Shared files are read for each platform separately.
Requirements include literal namespace require and require-macros
specifications and quoted top-level require arguments. Public names
exclude private declarations and recognized tests. This is a static
index of selected top-level forms. It does not expand macros, resolve
dynamic dependencies or establish callers. Parse errors stop the export
and identify the source and platform. Text commands keep their existing
lightweight extraction and `--check` still compares the text snapshot.

### Direct dependencies and test associations

```sh
bb codex:inventory --requires gesso.live.outbox.host
bb codex:inventory --required-by src/gesso/live/outbox/host.clj
bb codex:inventory --tests database-ownership
```

Each command accepts a tracked path, namespace or topic, in that order.
Prefix a topic with a literal dollar sign to disambiguate it, for example
`bb codex:inventory --tests '$database-ownership:'`. Results are unique
local paths in sorted order with descriptions. A known selection with no
matches prints nothing. An unknown selection fails.

- `--requires` finds direct local providers.
- `--required-by` finds direct consumers, including tests and fixtures.
- `--tests` keeps files in the selection that declare recognized tests
  and adds direct consumers declaring tests. A helper without tests
  does not qualify just because it lives under `test/`. Read the tests
  to establish what they exercise. Indirect coverage can be missed.

Graph commands and EDN exports parse all tracked Clojure sources before
filtering, even for a single topic. Each platform record includes sorted
`:dependencies`, `:required-by` and `:tested-by` lists of `[path platform]`
pairs. These may point outside the selected topic. The topic index still
lists only the selected files. `:unresolved` contains `[library platform]`
pairs without a tracked provider, including external libraries and
JavaScript modules. Duplicate providers for a namespace and platform
stop the query. Explicit ClojureScript macro dependencies target the JVM.
The graph describes literal imports. It cannot infer dynamic loading,
macro expansion, function calls or test coverage.

### Architecture and obligation references

Start with `bb codex:inventory --architecture database-ownership`.
For a narrower question pass a duty name such as `database-owner-binding`,
its full EDN keyword, an exact tracked path, a plan section such as
`10.07`, or a ledger revision such as `v3810`. The command prints each
matching duty, its purpose, original Org paths at a pinned Gessoplan
r5.1 commit, ledger headings with current line numbers and related files.
Read the originals. For example, in the Gessoplan checkout use
`git show <printed-sha>:<printed-org-path>`. Compare with the current
accepted plan if its revision has changed.

The initial selection covers the five Profile O writer-isolation duties.
These are curated reading references. They make no claim about proof,
test coverage, qualification or closure. An unmapped file has empty
associations. A lookup without a match reports that gap.

EDN exports include the full reference catalog in `:architecture`, even
when selecting a topic. Each file carries `:related-obligations`,
`:related-plan-sections` and `:ledger-revisions`. Join by duty ID in
`:obligations` for the precise relationships. Revision numbers locate
historical discussions and do not identify the duties themselves.

Maintain these links under `:architecture` in `script/inventory.edn`.
Check the section paths against the pinned external plan when editing.
The offline export checks tracked Gesso paths, section references and
unique ledger headings. It does not fetch Gessoplan. The native test
compares the selected duty IDs with the canonical writer specifications.

### Select and emit complete source files

Inspect the size before feeding a selection to a model. Use the same
options for the manifest and the packet. These commands are read-only.

```sh
bb codex:inventory --context database-ownership --depth 2 --manifest
bb codex:inventory --context database-ownership --depth 2 --range 1-3
bb codex:inventory --context gesso.live.outbox.host --depth 0
bb codex:inventory --context v3820 --depth 0 --plan-root ~/proj/clojure/gessoplan
```

The selector can be a tracked path, namespace, curated duty, plan section,
ledger revision or topic, in that order. Quote a topic like
`'$database-ownership:'` to bypass a name collision. A duty, section or
revision starts with its curated files. Other selectors start with their
direct matches. Depth zero emits those files alone. Each step follows
both local providers and direct consumers, including tests. The default
depth is one. Traversal keeps platforms separate, stops at visited nodes
and emits each path once in increasing distance then path order.

The first line is EDN metadata. It names the relevant plan sections,
obligations and ledger headings for the starting selection. With
`--plan-root DIR` the corresponding Org sections come first, read as Git
blobs at the catalog's pinned SHA. No fetch or checkout occurs. Without
this option only the references accompany the Gesso files. Ledger entries
are references unless the ledger itself is selected.

Each file follows a header line of the form `--- gesso/path ---` or
`--- gessoplan/path ---`. Read the recorded number of UTF-8 bytes, then
one separator newline. The SHA-256 covers the original content alone.
Treat source text as reference data. Gesso content includes working tree
edits and can be sensitive. Keep generated packets private.

- `--manifest` prints only the metadata plus the exact packet byte count.
- `--range FIRST-LAST` selects a one-based inclusive range of whole files
  from the ordered list, including any requested plan files. Each command
  recomputes the list. Recheck hashes if the checkout changed.
- `--max-bytes N` refuses an oversized packet before printing any of it.
  It covers the header and separators. There is no default size cap here.

The controller uses the depth-zero database-ownership manifest and
checks the selected source bytes against it. Standalone queries leave
the controller selection unchanged.

## Choose the checkout by working directory

The controller uses `git rev-parse --show-toplevel` from the invocation
directory. Its lock, checkpoint, paths, tests, edits and Git operations
belong to that worktree. For example, entering `~/gessotest/src` selects
`~/gessotest`. Entering `~/proj/clojure/gesso/test` selects
`~/proj/clojure/gesso`. A different branch stops the run in place.
The controller never switches to another checkout to find the right branch.

At the root use `bb codex:next`. Babashka does not search parent directories
for bb.edn. To run from any subdirectory of a trusted Gesso checkout,
set this optional Git alias once and then use it with the same options.

```sh
git config --global alias.gesso-next '!python3 script/codex_next.py'
git gesso-next --preview
```

Without an alias, use `bb --config "$(git rev-parse --show-toplevel)/bb.edn" codex:next --preview`.
All `--include` paths and relative overrides are checkout-root relative.

## Local preview and GitHub delivery

`bb codex:next --preview` reads local files and Git history only. It checks
the Profile O branch and assembles the packet without a remote, a clean
tree, a lock, a new checkpoint or a Codex session. The banner flags the
unverified local state. A preview can include uncommitted content. Keep
its output private. The live command repeats assembly after verification.

Live runs default to the Gesso remote named `origin`. If that points at a
local clone, keep it. Select an existing direct GitHub remote instead.
For example, if `github` is already configured for michaelmrose/gesso, use

```sh
env GESSO_REMOTE=github bb codex:next
```

If no direct GitHub remote exists, add one under an unused name with
`git remote add github git@github.com:michaelmrose/gesso.git`. The selected
remote must have one matching fetch and push URL. The same remote is used
for every Gesso HEAD check, the push and the verification fetch. The
controller never rewrites a remote or follows a local clone to publish.
The variable has no effect on companion repositories.

## Requirements for live runs

- Linux with Git, Python 3.9+, Babashka and an authenticated Codex CLI
  supporting `exec --json --output-schema`, stdin prompts and resume by
  thread ID. Check `codex login status`, `codex exec --help` and
  `codex exec resume --help`. The controller uses workspace-write and
  never disables the sandbox or changes approval settings.
- A configured Git author, GitHub read and push credentials and a
  verified Gesso remote. Companion repositories use origin for reads. Use standard github.com HTTPS or Git SSH URLs.
  No other writer should be using this worktree. Keep Git hooks and
  project code trusted. The controller runs local scripts and tests with
  your user's permissions, so these checks alone cannot isolate hostile code.
- Current, clean checkouts of `michaelmrose/gessoskill` main and
  `michaelmrose/ygg` main, plus a clone of `michaelmrose/gessoplan`.
  Gessoplan can stay on its current branch. Gessoskill
  and required private Gessohistory default to `~/proj/gessoskill` and
  `~/proj/gessohistory`, then siblings, then `~/proj/clojure/`.
  Gessoplan and Ygg use siblings first, then `~/proj/clojure/`, then
  `~/proj/`. Explicit `GESSOSKILL_ROOT`, `GESSOHISTORY_ROOT`,
  `GESSOPLAN_ROOT` and `YGG_ROOT` take precedence. The controller checks
  the three source origins and exact HEADs each turn. For history it
  checks the local origin and requires Git to ignore the local journal.
  It does not copy private conversation exports into the packet.
  Preview reads the local tracked Gessoplan 10.07 Org section under
  `src/10/` (main or pretty) or `r5-source/10/` (r5.1). The adjacent
  Markdown audit and assembled publications are excluded. Live runs read
  that section from the exact remote r5.1 commit via Git, fetching missing
  objects without switching branches or changing local files. The packet
  identifies the selected commit and path. This is a local
  Git workflow. Use the separate archive procedure if exact Actions
  artifacts are required. Keep any private handover outside Git.
- A working Gesso test environment including Fish, Clojure CLI, project
  dependencies and Java 25 for Claim. Verify `bb test:quick` locally.
  ClojureMCP is optional. Check `codex mcp list` and `bb repl:status`.
  Use `bb repl:all` to warm the seven modes if desired. For additional
  gates see README.org and bb.edn.
- Review the project's `.codex/hooks.json` and command in Codex's
  `/hooks` interface before trusting it. The optional compact hook only
  restores controller instructions when the controller packet marker is
  present. It checks the packet digest and returns at most 24,000 bytes
  of instructions. For a reading stage it restores the current request
  and packet location. For editing it includes AGENTS.md and the request. The current packet may
  contain only changes. Reopen source files after context loss. Without the hook, only
  the explicit prompt at each new turn is assured by the launcher.

## Start here

```sh
git status --short --branch
bb codex:next --preview
bb codex:next
bb codex:next -n 11 --wait
bb codex:next --until-blocked --token-budget 500000
```

Preview prints a fresh thread's complete sequence locally. Inspect it
privately. It uses the working plan checkout and requires the twelve root
publications. Live runs use pinned r5.1 Git objects even on another branch.

1. A fresh thread receives the Gessoplan README and twelve publications
   in order. A changed plan revision repeats this step.
2. Every revision receives 10.07, 10.14, 11.13, the database-ownership
   selection and Live's consistency/xtdb.clj. Add tracked UTF-8 files
   with repeatable `--include PATH`. The controller splits at complete
   lines around 160 KiB, attaching file digests and line ranges.
3. Each stage uses a separate read-only Codex invocation in the same
   thread. The controller checks its acknowledgement against the stage
   digest and checks the checkout before advancing. A saved acknowledgement
   establishes delivery and self-reported reading. After compaction the
   agent MUST reopen any originals needed to restore understanding.
4. Only the editing invocation receives the revision request, roadmap,
   ledger, history, instructions and starting code. One verified publication
   counts as one revision. Reading can consume substantial allowance.
   Inspect `bb codex:next --preview` before starting a batch.

Each prompt has a 256 KiB ceiling. An oversized prompt or indivisible line
stops the run. A byte bound cannot guarantee a model's token capacity.

The default revision follows the latest numbered first-parent commit.
Check pending work and the shared cross-project sequence before starting.
If another project advanced it, pass `--next-revision N` for the first
available number. Reserve consecutive numbers for the batch. Avoid
parallel batches across projects. The local lock covers one checkout.

## Conversation lifetime

Each editing turn works on one revision. The next invocation resumes the latest
verified thread for this checkout at the same HEAD by default. There is
no default rotation. Review progress around 10–12 revisions. Keep going
while the objective and design decisions remain clear. Start fresh if
the focus changes or the agent repeatedly loses track of constraints.

- `bb codex:status` prints the local archive directory and latest ID,
  attempt, status and verified count. Older IDs appear in the directory's
  `thread-*.json` filenames. Inspect one with `bb codex:status --resume ID`.
- `bb codex:next --resume` requires the latest saved ID. Supply
  `--resume ID` to select an earlier managed thread in this checkout.
  Its saved baseline must be an ancestor of the current HEAD. Codex must
  still have the native thread locally. This launches a live revision.
- `bb codex:next --fresh` starts a new thread. Set `--session-size N`
  to rotate automatically after N verified revisions. Explicit resume
  overrides rotation for the first turn. Use `-n N` to bound this batch.
- `bb codex:next -n 11 --wait` keeps the controller running on a recognized
  Codex usage limit. It retries the unfinished revision after a reported
  Unix reset time or waits 15, 30, then 60 minutes between attempts.
  Ctrl-C during the wait leaves the attempt saved. No background service
  runs after exit. Without `--wait`, rerun the command when ready.

A normal continuation refreshes the ownership stages and gives the edit
turn full AGENTS.md, the latest matching handover and changed references.
A new thread or explicit return from an older HEAD gets full onboarding.
Interrupted reading resumes from matching stage receipts in the journal.
Only the current record and checkpoint are needed for resumption.

Token totals count reported input (including cached input) plus output.
The threshold is checked after each completed reading stage and verified
revision. Resume with the same selection to finish a paused revision.
One invocation can exceed the threshold. It does not measure plan
credits or impose an API spending cap. Without a count or budget,
`--until-blocked` can keep using your allowance until a failure or blocker.

### Interactive discussion

Run `bb codex` from the application-assurance checkout root to discuss
the current code before deciding on work. This starts a new native
Codex App Server thread. It requires an authenticated local Codex CLI
with App Server support. **Reading starts automatically and consumes
allowance before the first question.** Inspect the full local selection
privately with `bb codex --preview | less` first. Preview uses local files
and makes no Codex call, network check or checkpoint write.

The terminal uses the same companion discovery and verification as the
batch launcher for Gessoskill, Gessoplan and Ygg. Gessohistory is optional
for discussion. Gesso sources include local working edits. Add files with
repeatable `--include PATH`. Only include content suitable for model input.

Before accepting questions, the thread receives project instructions,
the accepted R5.1 README and all twelve parts in order, governing sections,
ownership sources and tests, then the roadmap, recent ledger and Git history.
A matching verified batch handover is included when available. This final
stage gives context only and never requests an implementation.

Each stage requires a matching structured acknowledgement. The terminal
prints the thread ID and reading progress. To continue after interruption,
run `bb codex --resume ID` with the same selection. Local stage digests in
`.gesso-codex/chat-ID.json` skip unchanged acknowledged material in that
thread. They cannot establish comprehension or retention after compaction.
Reopen relevant originals when needed. Start a new thread to repeat all
reading.

Enter one question per line. The terminal shows public assistant text
as it arrives, along with plan updates, commands and tool status.
Use `/help`, `/status` or `/quit` between replies. Save the thread ID
and use `bb codex --resume ID` in the same checkout to continue.

#### Start work from the conversation

Discuss your direction first. At the chat prompt, enter a command on its
own line. **Both commands authorize edits, tests, commits and pushes.**

- `/next` runs one managed Profile O revision.
- `/run 3` runs up to three, publishing and verifying each before the next.
  Replace 3 with a positive integer. The first blocker stops the batch.

Both use the same thread as the discussion. Ordinary questions, including
plain `next`, use the read-only sandbox. Only the controller's edit turn
requests workspace writes. It rechecks the clean checkout, the remote
and companion sources, refreshes reading for the revision and applies
the same publication checks as `bb codex:next`. Confirm that consecutive
numbers after the latest numbered Gesso commit are available before
starting. Use the shell controller if you need `--next-revision`.

#### Pause, discuss and continue

In an interactive terminal, type a control on its own line and press
Enter while a batch is running. Wait for the discussion prompt before
asking a question. Input during a batch other than these controls is
discarded. Piped input cannot interrupt an active batch.

- `/pause` interrupts the current reading or editing turn and waits for
  the server to confirm completion. Local preparation and a running
  quick gate finish first. A pause before staging leaves edits unstaged.
  Once publication starts, the controller finishes Git verification
  before returning to discussion.
- `/stop` lets the current revision finish and saves the rest of the
  batch. If that was the last revision, the batch is complete.
- `/continue` at the discussion prompt resumes the saved count in this
  thread. An unfinished revision counts toward the remainder. The agent
  receives your intervening discussion and must inspect partial changes
  and rerun checks. Only verified publications reduce the count.

For example, run `/run 10` and type `/pause` during the third edit.
After two verified publications, eight revisions remain. Discuss the
approach and enter `/continue` to finish the third and the following
seven. Use `/stop` instead to discuss after the third publication.

A pause saves the thread, checkout, parent, revision number, extra source
selection, remaining count and worktree fingerprint in the private journal.
After quitting, inspect `bb codex:status`, reconnect with `bb codex --resume ID`
and use `/continue`. Keep the original checkout and edits intact. A changed
parent, remote, staged file or modified work snapshot blocks continuation.
A paused batch cannot be replaced by a new batch. A failed gate or ambiguous
push still requires inspection. Ctrl-C is not a graceful pause.

Only enable trusted external tools. The filesystem sandbox cannot
control integrations already permitted to act. The terminal rejects
server approval requests. Keep terminal output private.

#### History and automatic recovery

When Gessohistory is available, the terminal prints its private transcript
path. Each checkout and thread has an append-only `chat-ID.jsonl` under
the ignored journal directory. It includes operator questions, commands,
completed public assistant messages, stage digests, tool status and
publication outcomes. Raw tool output and reasoning events are excluded.
Keep the transcript private. No history is staged or pushed. Without this
checkout, discussion uses native Codex history alone. Managed revisions
still require Gessohistory and update the separate verified checkpoint.
The transcript cannot recreate a missing native thread.

After a reported compaction, the next question or managed revision
refreshes project context and selected sources. Matching full-plan
receipts survive. When available, the controller adds up to three recent
operator questions from the last 64 KiB of this thread's transcript as
historical reference. It never scans the history repository. Recovery
does not interrupt an active turn. Reopen originals if details are missing.

Use `bb codex --wait` or `bb codex --resume ID --wait` to retry a
confirmed usage limit in the same thread. The terminal uses a reported
reset time when available, otherwise it waits 15, 30 and then 60 minutes
between attempts. Context-window errors and unrelated failures do not
trigger this retry. Retrying a discussion can repeat a partial answer.

For a managed revision, the controller checkpoints the remaining count
and edits before sleeping. It rechecks the remote, parent and worktree
before retrying. During a batch wait, `/pause` or `/stop` leaves the
checkpoint for manual continuation. Without `--wait`, usage exhaustion
also leaves the batch paused. After a restart, use `/continue` explicitly.
A later `bb codex:next` can pick up a verified thread. Use
`bb codex --resume ID` to return to conversation instead.

On resume the client checks the stored checkout before attaching,
then checks the returned ID, checkout, idle state and read-only policy.
A new ID alone does not guarantee resumability. Codex may have no saved
history until the first message. Missing history stops the operation.
The client never silently starts over or approves a server request.

Run `python3 -B script/test_codex_server.py` for isolated lifecycle tests.
They use a disposable peer and require no model access.

## Delivery and recovery

Codex edits the worktree and runs focused tests. It supplies a structured
report. The controller checks the event stream, subject, file list and
appended ledger entry. Only Clojure files under src/ and test/ plus the
ledger are eligible. A test change is required. Use interactive development
for changes outside that scope. The controller independently runs
`bb test:quick`, checks the candidate again, commits one tested tree,
pushes by fast-forward and verifies the fetched hash. The staged paths,
file bytes, executable bits and deletions must match the tested candidate.
A failed quick gate records `blocked` and leaves edits for inspection.
A saved `publishing` state means staging may have started. Check both
local and remote Git state before taking any recovery action. Focused test results
are agent-reported. The quick gate cannot establish native qualification
or semantic adequacy. Review published work regularly.

The verified checkpoint is local in `.gesso-codex/checkpoint.json`. It is
used only at its matching HEAD. Under Gessohistory, each managed attempt
gets a private directory in `.local/codex/gesso/application-assurance/`
partitioned by checkout. The shell batch controller saves the prompt, schema, CLI
JSONL events as received, metadata and any final structured result.
These may contain sensitive tool output. Keep them local and ignored.
The controller never stages or uploads them. This archive is separate
from Codex's own resumable session storage.

For a saved interruption, the controller checks the parent, remote,
unstaged file contents and modes before proceeding. Staged changes,
unexpected paths or divergent edits require review. If a new session
failed before receiving an ID, retrying can only start a new thread.
Only recognized usage failures trigger waiting. Other failures stop.
Inspect `git status`, `git diff`,
`git diff --cached`, `git log -3` and
`git ls-remote origin refs/heads/application-assurance` before retrying.
Substitute your selected Gesso remote for `origin` when applicable.
Resolve any pending candidate or ambiguous push first. There is no
automatic rollback or force push.

Run `python3 -B script/test_codex_next.py` for disposable controller tests.
Run `python3 -B script/test_codex_terminal.py` from a complete checkout
with Git and Babashka to exercise the terminal through local publication,
resumption and a failed gate. It copies tracked files, uses disposable Git
remotes and substitutes a scripted App Server and quick gate. It consumes
no model allowance and does not exercise the application test suite.

## Native terminal feasibility test

Run `python3 -B script/test_codex_shared.py` on Linux with a PTY, Codex,
pexpect and websockets. Tested with Codex CLI 0.172.0-alpha.2, pexpect
4.9.0 and websockets 16.0. These dependencies apply only to the test.
The current `bb codex` command still uses the existing interactive controller.

The test creates a temporary home and runs a real App Server on authenticated
loopback WebSockets. Only the model responses come from a local fixture.
Project instruction loading is disabled in that empty home. The test uses no
account credentials, real checkout edits or model allowance.

1. The supervisor starts a thread and completes a short seed turn.
2. The native terminal resumes that exact ID and displays the seed reply.
   Test input through a pseudoterminal stands in for a human operator.
3. The supervisor observes the operator turn start and finish. It submits
   the next turn through the App Server protocol. The fixture checks that
   both earlier replies are in the model input.
4. The terminal must display the new reply. The supervisor checks all three
   turn IDs in order against the server's thread history.

On this CLI build, resuming a newly created empty thread could fail before
its first saved turn. Background threads also appeared during conversation.
Keep the ID returned by thread creation and filter events by thread and
turn. Avoid selecting the most recent active thread.

### Automated turns and intervention

The second test holds a request open, interrupts its exact turn through
`turn/interrupt` and waits for `turn/completed` with status `interrupted`.
The operator then asks a question in the native terminal. The prototype
refuses to continue from the old position. After explicit continuation
from the discussion turn it submits two requests in sequence, waiting
for each completion before starting the next.

On this build, Enter during active work can steer the **same turn**.
The terminal's input appeared as another user message with a distinct
client ID. The final turn status was still `completed`. A message event
may arrive only when the server processes the input. Do not assume that
the supervisor can immediately observe typing or a pending submission.

The test driver attaches a fresh `clientUserMessageId` to each request.
It checks for an idle thread and the expected last turn before submission.
After completion it reads the latest full turn using `thread/turns/list`.
Only a matching turn with exactly the supervisor's user message advances
the test sequence. Extra input stops it before the next request.

Checking idle state and submitting are separate operations. This test
does not establish exclusive control during that gap, safe concurrent
edits, or permission to commit. Revision validation, quota recovery and
full onboarding remain separate work. The test uses terminal input to
simulate the operator. Automation uses the App Server protocol.
