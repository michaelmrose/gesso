# Native Codex and local Profile O revisions

For a first session, follow the [development walkthrough](development-workflow.md)
from REPL selection through local commit review.

From the checkout root, `bb codex` opens native Codex for conversation.
For a supervised batch use a clean `application-assurance` checkout and
two terminals. Full reading uses model allowance.

1. Preview with `bb codex --preview | less`.
2. In terminal one run `bb codex --context full --effort medium` and
   discuss the next change. Leave that thread open and idle.
3. In terminal two run `bb revisions 1` and inspect the resulting local
   commit. Use `bb revisions 10 &` for a longer batch. Push when ready.

`bb codex:native` is an alias for `bb codex`. Use `bb codex:status` or
`bb codex --status` for the same native status. The previous chat client,
its custom slash commands and `bb codex:next` have been retired. Existing
native threads and checkpoints retain their paths. Old controller journals
remain on disk and are not imported. Inspect unfinished work before
starting a new batch. No Gesso remote is required.

## Native terminal

Use this entry point for native discussion and local revision batches. It requires Python 3.9+ with `websockets` 15+
and a Codex CLI supporting authenticated WebSocket App Server sessions.
Tested on Linux with Codex CLI 0.172.0-alpha.2 and websockets 16.0.

```sh
bb codex
bb codex --status
bb codex --resume
bb codex --resume THREAD_ID
```

Run the first command at the checkout root. It opens native Codex with
your ordinary configuration. No automatic Gessoplan reading, model request,
revision loop, commit or push is performed by the launcher. Native Codex
permissions apply. The launcher does not restrict manual turns to read-only access.

Use the status command from another terminal in the same checkout. It
reports the selected thread, activity, configured model and reasoning
effort when available. A null effort means no explicit value was reported.
Each checkout has an independent lock and saved thread ID. A local clone
as Git origin is fine. Plain terminal mode requires no companion checkouts.

Use one conversation per launch. Switching with native `/new` or `/resume`
does not redirect the launcher's saved selection. Finish the current turn
before exiting. The local App Server ends with this launcher, even if
Codex prints generic remote reconnection instructions. Reopen from the
shell with `bb codex --resume` to use the last saved selection.
Empty sessions leave that selection intact. An explicit ID must belong to
the same working directory and be readable by the current Codex account
and home. Resume failures do not start a replacement conversation.

Session metadata and server logs are private under
`$XDG_CACHE_HOME/gesso/native/` (default `~/.cache/gesso/native/`), keyed
by canonical checkout path. The live record contains a temporary server
credential. Keep this directory private. Conversation history remains in
Codex's own storage. This version has no unattended background service.

Run the local checks from the checkout root. Both use disposable Codex
homes under `~/.cache/gesso-test/` and a local model fixture.

- `python3 -B script/test_codex_shared.py` uses two authenticated WebSocket
  clients on one App Server thread. It checks live completion events and
  saved messages across discussion, interruption and steering. A turn
  steered by the operator must stop automatic continuation.
- `python3 -B script/test_codex_native.py` also requires a Linux PTY and
  pexpect. It launches the native terminal and checks concurrent checkouts
  and reconnection. One smoke check submits a message through the terminal
  and checks the reply on resume. Batch discussion uses the App Server.

The native suite also kills the supervisor while a disposable edit is in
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
`.local/` ignored there. Use `bb codex --status` to see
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
bb codex --preview | less
bb codex --context full
bb codex --resume THREAD_ID --context full
```

**Full reading consumes allowance before the discussion prompt opens.**
The first test selection was about 3.94 MB across 26 model turns. This
is an input byte count, not a token or subscription estimate. Plain
`bb codex` remains available without automatic reading. It does
not satisfy the mandatory reading requirements for implementation.

Full mode looks for Gessoskill under `~/proj`, beside Gesso, then under
`~/proj/clojure`. For Gessoplan and Ygg it searches siblings first, then
`~/proj/clojure`, then `~/proj`. Override paths with `GESSOSKILL_ROOT`,
`GESSOPLAN_ROOT` and `YGG_ROOT`. It reads local Gessoskill guidance, AGENTS.md, the R5.1 README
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
`bb codex --context full` or resume with
`bb codex --resume THREAD_ID --context full`. Wait for reading to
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

Use `bb codex --status` to see the paused thread and counts. Talk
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

Run `bb codex --status` in the original checkout. Look for
`batchCheckpoint`. It names the thread, phase, revision and count at
the last checkpoint. A commit may have landed since that checkpoint.
If only the supervisor exited, keep the same native session open.
If the launcher also exited, reopen its exact thread in terminal one.

```sh
bb codex --resume THREAD_ID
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
`bb codex --status` for `waitingForReset`, the revision number and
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
bb codex --context full --effort medium --max-stages 1
bb codex --status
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

From a subdirectory, pass the configuration explicitly.

```sh
bb --config "$(git rev-parse --show-toplevel)/bb.edn" codex --preview
```

All `--include` paths and relative overrides are checkout-root relative.
