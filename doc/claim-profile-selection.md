# Selected Claim profile: freeze and enumerate

Gesso owns the versioned Claim requirements and job selection. From the
checkout root, create an EDN request (the artifact location is a selected
checkout-relative locator, not a build or receipt verification):

```clojure
{:profile-id :claim-profile/selected-qualification-v1
 :artifact-path "target/claim.js"}
```

```sh
bb assurance:plan request.edn > plan.edn
cat plan.edn
bb assurance:shard-config plan.edn > shard-config.edn
shard enumerate shard-config.edn /tmp/new-claim-enumeration
```

Omit `:selected-job-ids` to select every mapped job, or provide a set such
as `#{:claim-job/requirements}`. The plan always retains all 21 original
controls, including missing controls. `:observers` may record the same
caller-reported statuses accepted by `claim-profile-jobs/selection!`;
omission means unobserved. A selected artifact-requiring job needs a
relative path; a path does not establish the artifact's existence or
correspondence. Inspect the plan's application, source and profile
fingerprints, commands, uncovered requirements and blocked observers
before proceeding. The export recomputes the plan from current declarations
and rejects an altered or stale plan, not merely an altered digest.

Shard's version-1 enumeration config uses existing subprocess command
entrypoints, a 30-minute default per job, and a plan fingerprint in each
unit. `shard enumerate` only creates the job manifest. Do not use
`shard run --inventory` in Gesso: the current Shard implementation rejects
that override in favor of Gesso's exactly-once preflight. Managed dispatch
and receipt correlation are separate work. This plan does not bind Git
revision, environment or artifact bytes, does not establish actual observer
availability, and does not grant qualification or permission.

## Repair a refused source before dispatch

A planning refusal prints a versioned `:gesso.assurance/planning-diagnostic`
EDN record on stderr, followed by the original exception, and exits nonzero.
No plan is printed on stdout. For example, change only the invariant entry
`:claim/nonnegative-revision` in `claim-model/catalog` from `revision` to
`(assoc-in revision [:expression 2 1] "0")`, then run:

```sh
bb assurance:plan request.edn > plan.edn
```

The canonical original-source checker reports the named rule and source
paths, integer/string operands, and its repair hint. The diagnostic retains
`:candidate/original-source`, the application and source owner, the selected
planning-only scope and all five writer premises as `:unexamined`. It does
not claim that any job ran or that the full candidate source gate passed.
Restore `revision` and repeat the command: the plan is again constructible,
with its original controls, source duties and observer dispositions intact.
Omitted observers still mean unobserved; `:ready-to-dispatch` with reported
available observers is not execution or release authority. Invalid request
fields are not mislabeled as a source error. The successful stdout format
is unchanged; do not consume the diagnostic as a frozen plan.

## Bind a run and correlate execution

Keep request, plan and run files **outside** the Git checkouts. From the
clean source checkout, use the same wrapper Java/Clojure environment that
will be used by Shard workers. For artifact-requiring selections, first build
the selected artifact and its adjacent receipt in the source checkout:

```sh
bb assurance:bind-run /tmp/plan.edn > /tmp/claim-run.edn
bb assurance:run-config /tmp/claim-run.edn > /tmp/claim-shard-config.edn
bb assurance:run-shard /tmp/claim-run.edn /path/to/independent-checkout /tmp/new-claim-run
```

The last command uses the existing **standalone** `shard enumerate` and
`shard worker` commands, not the managed `shard run` path. Supply a separate
clean checkout of the exact same revision; the basket, source and workspace
must be disjoint. Gesso runs repository integrity once on the source before
enumeration. Shard retains its own sandbox and process ownership checks.
Each selected lane runs serially in that checkout. Prepare any required
ignored browser artifact in that checkout first, with exactly the same bytes
and receipt as the source checkout. No cross-clone build or artifact copying
is inferred. An infrastructure failure stops dispatch;
there is no unsandboxed or direct test fallback. A previously created basket
is not overwritten. To inspect a stopped run later:

```sh
bb assurance:collect /tmp/claim-run.edn /tmp/new-claim-run
```

The run binding includes a fresh run UUID, Git revision, profile, plan and
original source fingerprints, and the enclosing wrapper JVM's observed Java
runtime/vendor, OS/architecture, Clojure version and timezone. If an artifact
is required, binding verifies the current manifest and actual artifact bytes
against the adjacent receipt and includes the selected relative path and full
receipt in the run fingerprint. Dispatch checks both checkouts before and after
preflight, after enumeration, after each returned worker invocation and after
collection; each job also checks its clean Git revision, environment and bound
artifact before and after its command. No matching exit marker is emitted on mismatch.
A successful supervisor return does not excuse a changed checkout or artifact.
Standalone collection verifies the current origin before reading the report and
after evaluating the observations; it cannot recheck a worker checkout it was
not given. The `:collection-boundary` records origin and workspace rechecks
separately, and records stopped workers as a trusted premise, not a verified
termination theorem. Use stored historical reports for historical comparison,
not a changed checkout to collect an old run as current evidence.
Missing files and symlinked artifact or receipt paths are refused. Retry retains
the original artifact binding; a changed build requires a new run. Old run
bindings must be recreated, not upgraded as current evidence. The collector invokes Shard's
own report validation and then matches the exact manifest, raw terminal
receipts and markers. Missing receipts, missing observations and no process
exit are explicit. Duplicate, crossed and stale evidence is rejected.
Correlated failure is still failure; correlation does not evaluate a control
or grant qualification. Collection requires one report row per original
selected job, the selected runtime even for nonterminal rows, and matching
terminal receipt fields (including exit code when the report supplies it).
A supervisor `:pass` requires all selected jobs to have passing terminal
receipts and no unpublished work. An unsuccessful or incomplete report
remains diagnostic. Re-read the manifest and supervisor report after
reading receipts and logs; reject changes in the manifest, report identity,
overall result, unpublished work or job rows. This detects observed changes,
not continuous isolation or proof of process termination. Collect only
after workers stop.

This does not yet implement managed Ygg profile scheduling or fully attest
dependencies/child process environments. The artifact checks are discrete
observations, not continuous filesystem isolation or compiler correctness. The wrapper
JVM observation is not a browser, native toolchain, or static/model-checker
observation. The local development environment cannot execute Shard's
sandbox; actual standalone and managed execution remain to be qualified.

## Selected gate report

Collection includes `:gate-report`, using the existing release gate statuses
for every mandatory control, independently of job selection. A known job
omitted from the run is `:skipped`; an absent mapping is `:missing`; an
unavailable mandatory observer is `:unavailable`; a mapped control with no
implemented observation contract is `:unsupported`. Implemented controls
without observations remain incomplete (or missing if no receipt exists).
A failed job or contradictory observation cannot qualify its control.

The strict selection also freezes an independent inventory of eleven required
job IDs. All 21 controls and all five lanes may be mapped even when the
support-only framework browser job is omitted; this is not a complete
selection. Missing, duplicate or unreviewed routes in the underlying job
inventory are rejected. Partial selections retain the required IDs and list
`:missing-job-ids`. Collection separately reports `:job-gates`, `:job-counts`
and `:job-blockers`, including omitted, unavailable, missing, failed and
incomplete job executions. A job pass requires its correlated zero exit
and matching run marker, not a Claim control observation. The job row records
its own accepted observer premises; control evidence and premises are unchanged.
Strict success requires every required job, every original control and all
required observers to be ready; a supporting job cannot fill a missing control.
The narrow diagnostic still requires a nonempty original-control set for each
selected job. No qualification or admission follows from these diagnostics.

The twenty-one implemented contracts (two construction, two subject-admission,
three physical authorization, four transaction/recovery, two bounded model,
two static, one Aleph delivery, three browser matrix and two paired startup controls) can produce `:passed` only for their named observed
scenarios, with evidence class `:tested`. The construction job checks the real Claim backbone and a valid smaller
execution assembly at the same original-inventory preflight. Both reports
retain the complete original inventory, including the explicitly unobserved
requirements; the smaller assembly must be refused before execution.
The collector compares both reports to the current original source and
checks matching paired facts, refusal reason and zero observed executor calls.
The physical job emits a common observation triple for an authorized helper
command, an authenticated reader write refusal and wrong-scope SSE refusal.
The collector checks the original construction inventory, helper settlement,
principal and journal identity, selected request/assignment rows, unchanged
selected state and zero constructor/submission/projection/journal/outbox counts
for the reader refusal, and the subscription count and positive same-reader
scope control. These are selected fixture-session and HTTP observations, not
production authentication, browser adoption or universal authorization proof.
The commands job emits a paired winning/losing observation from the actual
competing HTTP sessions and a separate canceled-response recovery observation.
The collector checks installed source identity, selected command and execution
identities, journal bindings and original outcomes, ordered retained transaction
IDs, actual commit/abort flags and selected physical rows and writes. Recovery
additionally requires observed cancellation, a new execution of the same
command, an unchanged retained cut, no repeated invocation and unauthorized
recovery refusal. This is a selected historical fixture, not arbitrary
transaction refinement or a browser adoption trace.
The conflicting-replay job observes the installed Ring command boundary
for changed arguments and changed principals, both durable outcomes and
both submit/reconcile modes. It checks exact no-disclosure responses,
actual disclosure callbacks, adapter/frame capture origins, unchanged
retained rows and history, and no new construction, projection or
submission. This is not a separate network or browser observation.
The static job retains the shared structural-admission check and checks
actual Claim source: the surface operation and role fields, alternative
vector and alternative-ID constructor. It extracts the original forms,
checks them without evaluation and requires structured type-mismatch
errors from four targeted invalid-source mutations. The collector rederives
ordered case identities from current source, checks the exact positive and
negative results and rejects contradictory paired facts. This is selected
shape checking, not a universal typing, authorization or refinement proof.
The browser matrix job requires all ten ordered observation stages and
successful installed-host cleanup. It matches the pre-dispatch artifact receipt
and paired startup observations to the actual browser command identities,
settlements and retained XTDB race history. The reader's captured advisory
payloads, carried progression header, request counts, before/after DOM and
stable owner/refresh elements must match. The first real reader fragment
response is intercepted and only its root ID changed to the foreign target.
Observe cancellation of beforeSwap, unchanged target and owner identities,
no foreign insertion, and the original progression carried again by the
second, unmodified response. All three controls use the same facts;
missing, crossed or contradictory evidence cannot pass. The collector test
uses real HTTP/XTDB and explicitly synthetic browser facts and receipts;
that test is not browser qualification. Actual Chromium remains required.
The Aleph job retains the existing framework HTTP/1 qualification and
adds the original Claim race fixture served through an explicit lexical
Aleph test listener around the exact installed host handler. It observes
the authorized reader's actual SSE frame and HTTP fragment response,
original winning journal and publication intents, actual worker lease
transaction bases, and the request and read progression. The collector
requires the delivered bases to be observed leases for those intents,
advancing the Claim commit, and the read to cover the delivered requirement.
It checks source, route, scope, authority, returned projection, target,
HTTP version, no-store and confirmed channel retirement. This selected
external test adapter is not the host's production listener or a browser
adoption observer. No server write or subprocess exit alone counts as delivery.
The bounded job executes Recife/TLC on the original and deliberately mutated
Claim catalogs at depth two. Its paired observations identify the current
source, both catalog fingerprints, initial state, domains and ordered operation
inventory, original checker success and actual mutant violation and trace.
The collector replays the mutant trace with the shared bounded semantics,
checks the source coordinate and transition fingerprint and requires the
original guard to disable the failing step. The actual checker execution
is a trusted observer premise; this is finite testing, not universal induction.
The startup job emits both
controls from its actual paired fixture, only after a successful observed
run. Collection rechecks the current original source and browser manifest,
receipt descriptor, ordered pre-traffic probes, source identities,
refusal/cleanup and served runtime bytes. Both markers carry the same
paired facts; conflicting pairs cannot match. A missing marker or failed
correlated execution still blocks its required control. This binds observed
job-time bytes to the pre-dispatch receipt under the trusted fixture and
wrapper premises. The plan remains descriptive until bound to actual files.
The report records the selected-test-code, Shard-collection and wrapper-
runtime premises wherever observations are interpreted, separately from
status and evidence strength. These are adopted trust premises, not
proved propositions. A stale selection is rejected rather than rewritten.
No gate result claims absence of arbitrary forbidden effects, a universal
proof, current installation or activation. The report is historical and
non-authoritative; the four-phase release evaluator is not invoked here.
`assurance:run-shard` exits unsuccessfully if any mandatory gate remains
blocked, even if all selected subprocesses exit successfully. `collect`
remains a diagnostic reader of stopped runs.

## Current candidate evidence assessment

`gesso.assurance.example.claim-candidate-evidence/assess!` is an opt-in
JVM diagnostic taking the origin checkout, bound run, complete collected
attempt and ordinary Claim candidate preparation options. It rebinds the
current checkout before and after evaluation, reconstructs the entire
attempt, and requires the candidate path, source and complete artifact
receipt to correspond to the bound run. It uses the original candidate
preparation checks, including the live induction admission handle, not a
serialized substitute. A blocked strict execution or unobserved worker
checkout blocks the combined diagnostic. Both original inventories and
conditional induction premises remain visible. The result never grants
candidate admission, a certificate or runtime permission. No installation,
activation or four-phase release evaluation is performed. This is an
explicit evidence applicability interface, not a new prerequisite for
ordinary example startup or authentication of stored observations.

## Selected current-candidate release evaluation

`gesso.assurance.example.claim-release-evidence/assess!` connects the current
candidate assessment to the existing four-phase release evaluator. Its fixed
selected scope retains independent installation, activation, completion and
adverse completion gates. The candidate gate retains the entire original
21-control and 11-job diagnostic and all conditional induction obligations.
Reconstruct the complete candidate assessment at each candidate subject
observation; changes block progression. No caller-defined release intent or
gate callbacks are accepted. The phase subject IDs name run-relative slots,
not independently observed installed resources. The ordinary `assess!` diagnostic
has no installation, activation or completion observer and starts no listener.
The explicit `assess-installation!` diagnostic uses the same owner startup path
with a fenced installation probe. A passing candidate can start actual providers,
writer policy, durable initialization and listener, then inspect the exact installed
handler, publication manifest, initialization root and served-byte descriptor before
traffic. The probe checks Ring refusal and a waiting worker with zero cycles on
each observation, and ties a fresh probe identity to the current candidate and
complete artifact receipt. The lexical observer expires before deliberate startup
abort and normal cleanup. A cleanup error is not probe success. A blocked
candidate never starts a probe. Initialization may have durable effects on the
supplied store; choose a dedicated diagnostic store. Even a matching installation
stops at activation, and the completion phase remains unexamined. The returned
installation evidence is historical after retirement, not a current running subject.
The explicit `assess-activation!` diagnostic captures that same fenced
installation, permits normal owner activation, then observes the actual
listener returning the bound runtime bytes and the same managed lifecycle
having completed a worker cycle. It rechecks installed correspondence and
live activation evidence while the lexical observer is valid. Installation
and activation IDs bind the same probe identity; the pre-activation fence
is a retained observation, not a claim that the active host is still fenced.
For activation-only diagnostics the completion subject remains unavailable.
The explicit `assess-completion!` diagnostic additionally exercises both
completion gates on that same activated host. Supply a fresh dedicated
selected Claim store and trusted helper, reader and denied request headers;
the probe performs real durable changes. Require distinct header sets and an
actual open, unassigned read-only reader fragment before submitting commands;
claim-capable readers and malformed fragments are refused before submission.
It derives the command from the actual rendered control, observes a refused
HTTP submission with unchanged selected protected rows, outbox and retained
transaction inputs, then admits one Claim and checks its correlated settlement,
selected fixture journal, complete request and primary assignment rows and
exact two-field reader section. Partial row matches and substring-only fragment
matches are insufficient; unrelated request fields must be preserved. The selected
journal contract retains the example's fixed t1 timestamp convention.
Reobserve the protected post-state while the owner is live. Both completion
gates bind the same probe identity as installation and activation; the
observer expires before cleanup. These are selected HTTP and durable
observations, not proof of arbitrary forbidden external effects, general
transaction refinement, or browser adoption. All five selected release gates
may report checks passed only, not a completion claim or release credential.
The owner retires the host before returning the diagnostic; the observer
expires and any cleanup failure prevents successful return. Use a dedicated
store: unlike the fenced installation probe, this probe starts a real worker
and admits traffic through the selected listener during its lifetime.
No runtime effect permission or release credential is issued, and ordinary startup
is unchanged. This selected scope is not the complete R5.1 release denominator.

## Retry and historical job accounting

Retry completion requires both a passed job disposition and every original
control assigned to that job to have a matching observation. A successful
support-only exit does not become reusable across attempts. The retry
history retains all required job IDs, latest selected-job dispositions with
their original run bindings, and skipped rows for the original omissions.
Its required-job blockers describe job execution, separately from unfinished
control observations. Completing a selected retry history does not complete
the strict profile or merge historical observations into a fresh pass.

Collected attempts retain the normalized supervisor report and collection
boundary in their replayable input. Retry reconstructs the entire result,
including execution summary, and rejects missing or inconsistent fields.
A failed supervisor disposition with otherwise complete jobs, or any
unpublished work, requires rerunning the original selection without reusing
its job results. Localized job failures may still use the existing limited
retry policy. The history records each attempt's supervisor disposition and
collection boundary and exposes the latest supervisor blocker. Earlier
attempt records lacking these inputs must be recollected where applicable;
they are not silently upgraded. Replay checks consistency under the trusted
collection premise, not authenticity or actual worker termination.

Current retry (including the direct JVM API, not only the CLI) rebinds the
original full plan against the actual clean checkout, environment and original
artifact receipt before and after reconstruction. Each managed attempt is
recollected from its original stopped basket; any difference blocks retry.
Changing the checkout or even recording a new valid artifact receipt requires
a new run, not relabeling previous successful rows. Only the two existing
source/nominal JVM jobs may retain completed observations inside an unchanged
original run lineage; artifact, physical and external observer jobs remain
non-reusable. Standalone stored collection is still a trusted premise. These
are discrete observations, not a snapshot, child dependency attestation or
independent worker termination proof. Retry history remains inadmissible as
release candidate evidence.

Each run binding fingerprints the independent job disposition inventory
(ID, lane, original controls and supporting controls). Historical comparison
checks this inventory, job counts, blockers and original control routes,
then reports job changes alongside control changes. Older reports without
the bound inventory are refused rather than guessed or silently upgraded.
The inventory fingerprint is structural integrity evidence, not authentication
of stored reports or attestation of complete child execution. Previous passing
jobs remain historical only, or stale for reuse when applicability changes.

## Read a blocker

The selected gate report includes `:first-blocker` and `:blocker-details`.
Failures take precedence over unavailable, missing, unsupported, incomplete
and skipped gates; ties sort by control ID. This is a diagnostic priority,
not a causal ordering or a change to required controls. Each blocker names
the Claim operation, original requirement keys, expected boundary, observed
facts (if any), selected jobs and a suggested next action. No observation
means no observed target or refusing boundary. The Claim-specific wrong-target browser control names its original declared
`request-list-l1` target and requires an actual correlated browser observation.

An invalid Claim view declaration is separately refused before Hiccup
button construction. For example, a control target of `request-list-l2`
with the original reader still targeting `request-list-l1` reports the
operation `:request/claim`, both target IDs, `[:control :target-id]`, and
`:boundary/claim-view`, with a repair hint. This is an actual server-side
construction refusal, not a browser-adoption observation; it does not
satisfy the browser gate.

## Narrow diagnostic versus strict profile

For a narrow subject-admission diagnostic, freeze this request:

```clojure
{:profile-id :claim-profile/selected-qualification-v1
 :selected-job-ids #{:claim-job/subject-admission}
 :observers {:jvm {:status :available}
             :chromium {:status :unavailable
                        :reason "Browser observer unavailable in this checkout"}}}
```

Use the same plan/bind steps and a fresh basket:

```sh
bb assurance:run-narrow-shard /tmp/claim-run.edn /path/to/independent-checkout /tmp/new-claim-run
```

The narrow command requires a passing Shard report, correlated successful
exits for all selected jobs, a nonempty mapped control set for every selected
job and a passing observation for every selected control. A selected job
with no original controls or an unavailable selected observer blocks it.
The existing strict command still requires the entire original profile and
all required observer lanes. The collected `:execution-summary` reports
both statuses, selected and original controls, unselected controls and
observer reasons. In particular, two passing admission controls can give
narrow diagnostic exit 0 while all 21 original controls remain required,
19 are unselected and strict exit is 1. Neither result issues a certificate,
qualifies an application or permits a protected effect. An unavailable
browser is a reported blocker, not a passed or omitted strict requirement.

The diagnostic exit distinction and missing-browser report have local
fixture regression coverage. Actual Shard dispatch remains to be exercised
in a Ygg-capable checkout; this example is a procedure, not a recorded
successful Shard run.

## Prepared managed inventory boundary

The run-bound prepared projection is available separately from standalone
Shard dispatch:

```sh
bb assurance:managed-inventory /tmp/claim-run.edn
bb assurance:managed-manifest /tmp/claim-run.edn /path/to/jobs.edn
```

The first command emits only the project inventory (`:jobs`, `:runtimes`)
for the unchanged frozen selection, after reobserving the bound checkout
and any selected artifact. The second compares an independently supplied
version-2 managed manifest against that exact inventory, canonical root,
job ordering, runtime descriptors and digest, including the complete
original strict and supplemental denominators in its diagnostic report.
The initial contract accepts only the original hard deadlines and disabled
soft timeouts. It refuses altered timeout policies rather than silently
normalizing them. Neither command executes or qualifies a job.

The projected command is the existing assurance wrapper's `prepared-job`
entrypoint with the frozen request, binding and job ID embedded as one EDN
argument. A managed coordinator must provide `SHARD_JOB_ID` and
`GESSO_SHARD_PREFLIGHT_COMMIT` after its actual successful preflight. The
wrapper checks the binding, worker source and artifact before launch, and
rechecks source and artifact after the child exits. The support-only
framework browser job retains its original advanced-build and integration
work through `gate:prepared browser:integration`, not the ordinary task
that repeats repository integrity. No control is credited to that job.

**Upstream dependency:** Ygg/Shard main at
`e98f498419b6980411530748b99738e76ba0efbc` rejects `--inventory` for a Gesso
project in `run!`; `prepare-run-plan!` calls the ordinary prepared inventory
and `verify-prepared-jobs!` admits only the existing prepared Gesso test
entrypoints. A compatible Shard extension must explicitly select this
run-bound inventory and admit its exact wrapper while preserving the
one-time preflight and clone barrier. Do not use legacy `--inventory` as a
workaround, remove the project marker, or forge the preflight environment.
Current managed Shard manifests include a version-2 timeout envelope;
the existing standalone version-1 collector is not a managed collector.
Source/basket, preflight, worker and terminal receipt correlation for the
managed path remain subsequent work. The prepared inventory and manifest
comparison are tested locally with synthetic supervisor manifests; no
managed enumeration or execution is claimed.

## Native managed custody review (Operational)

Use Ygg/Shard v3525 (`bef67923a592925d6af15ee8314eb65950c1b429`)
or a verified compatible successor. In particular, v3417 is not sufficient:
it predates managed-workspace retention and the forward declaration needed
to load the JVM session code. Verify the *installed* executable on PATH,
not just an unrelated checkout's Git revision. For the cross-repository
wire regression, put the reviewed Ygg checkout on PATH and run from the
Gesso root with the ordinary development/test classpath:

```sh
export PATH="/absolute/path/to/reviewed/ygg:$PATH"
command -v shard
java -Xss2m --add-opens=java.base/java.nio=ALL-UNNAMED \
  --enable-native-access=ALL-UNNAMED \
  -Dio.netty.tryReflectionSetAccessible=true -Dio.netty.noUnsafe=false \
  -cp "$(clojure -Spath -A:dev:test)" clojure.main \
  -m gesso.assurance.example.claim-shard-compatibility
```

The opt-in regression uses actual Shard manifest, claim, start and receipt
publication and the real `shard report` CLI. Gesso must correlate the
incomplete 18-job basket, distinguish claimed-before-dispatch from
started-without-result, and refuse an interrupted start preceding the
bound preflight, a changed deadline, foreign source and invalid receipt.
Restoring the original start must reproduce the same collection. It must
also block qualification of a second basket with
all 18 jobs passing and all wrapper exits correlated, but no application
observations: all 21 Claim controls and seven supplemental jobs remain
blocked. The source, artifact, observer availability and dispositions are
synthetic; no worker or native custody is qualified. Run Ygg's own retention
regression separately.

### Prepare the complete native selection

For a new managed attempt from the current clean release checkout, use:

```sh
bb qualify:operational -n 6
```

After a successful Shard run and collection the launcher rechecks the
candidate in the original checkout while its mounts remain available.
Recovery runs this check only on the verified successor. The handover
contains `candidate.edn` beside the corresponding `attempt.edn`. To
repeat just this observation in the unchanged checkout, pass the original
pair to `bb assurance:candidate RUN.edn ATTEMPT.edn`. Keep both baskets,
the bound browser build, receipts and retained workspaces intact.

Inspect `:managed-execution-matched?`, `:retained-workspaces`,
`:mount-observations` and `:worker-records` separately. The check runs
candidate preparation with runtime callbacks that refuse all effects.
It exercises the real executor assembly and re-collects the original
basket. The launcher has no deployment policy or provisioned store, so
writer readiness stays unexamined. The five writer rows remain missing
here. A completed diagnostic can report blockers. Only the trusted
launcher with deployment options can proceed to writer review.

A thrown refusal makes the launcher exit nonzero and keeps
`candidate.partial` and `candidate.stderr` alongside the collection.
The recorded Shard exit and collection status retain their own meanings.
A stale run remains evidence about its recorded revision. Rebinding it
to a changed checkout would lose that distinction.

Both launcher modes check `ygg status --edn` before creating a build
or handover directory. If a previous run still owns clones, the launcher
reports its run ID and stops. Check the current status and inspect the
corresponding original basket. A retained successful candidate may
still need its mounts for independent review. Neither mode cleans
pre-existing workspaces. Shard checks again under its run lock because
another run may start during preparation.

For the interrupted attempt and full rerun in packet 61, use the opt-in command below
on an idle host with Ygg v3791 or later. This starts a new build and
an adverse attempt followed by a fresh full run. **Recovery automatically removes the interrupted
run's verified worker clones** after checking termination and collecting
its evidence. The ordinary command retains its workers.

```sh
bb qualify:operational -n 6 --recovery
```

The launcher checks the reported basket against the run binding, waits for Shard to report
an unfinished job with start evidence, a subprocess session and output,
then requests graceful termination of its own Shard supervisor. If the
monitor cannot establish that condition it leaves Shard to finish.

The launcher checks the retained basket after supervisor exit
143 and the interruption message. A Shard warning that cleanup is
unsafe blocks verification. The checker matches the bound source and
worker phases to the job sessions, namespace pins and retirements on
this boot. It requires matching Ygg ownership before and after inspection.

The Linux host must permit noninteractive `sudo -n` for read-only
`ps -e -o pid=,pgid=,sid=`, `lsns -t pid -n -o NS` and
`fuser -mM <mountpoint>` on each clone. A live or reused identifier,
missing record, probe error or busy mount leaves `stop-not-established`.
Inspect `shard.log` and `recovery.stderr` on refusal. Ygg also requires
its usual noninteractive ZFS access.

The launcher saves the original verified Ygg status in `stop-check.edn`
and the time it observed the stop in `adverse-stopped-at.txt`. It collects
`adverse-attempt.edn` from the original basket with `run.edn`. Only a
started adverse attempt on that binding can proceed. After collection
it rechecks inactivity and ownership, then calls `ygg clean --expect-status`
with the original status. A refusal never triggers unguarded cleanup.
If cleanup fails, check `clean.stderr` and live Ygg status. Some clones
may already be gone.

After Ygg confirms the original workspace is idle, the launcher collects
`adverse-recollected.edn` from the same path and compares both complete
parsed attempts. The launcher records `adverse-preserved` in
`recovery.status` after a match. Keep both files and the original basket, snapshot and build.
Do not proceed to a successor after a mismatch.

After preservation, the launcher binds a new run under `successor/`
using the original `plan.edn` and build. It repeats the release input,
compiler and inventory checks. Only the run ID and derived fingerprint
may change in the binding, and both must change. Shard runs all 18 jobs
without the interruption monitor. No predecessor result counts toward
the successor.

A successful command records `successor-passed` in `collection.status`.
It requires 18 passing receipts, the combined selected checks passing,
a later or simultaneous preflight relative to the recorded stop, distinct
Ygg run and snapshot names, disjoint clone GUIDs and matching retained
workspaces. The two `shard.exit` files preserve separate supervisor
outcomes. A failed successor still returns nonzero even if its attempt
was collected. Keep the original baskets, successor clones, build and
records for independent review. The stop time and selected results do
not establish custody or Profile O admission.

For recovery, read `summary.txt` in the handover directory or the private
archive. The launcher prints the same report on exit, including on
partial runs. It shows the revision, run and basket IDs, Shard exits,
job counts, stop time, preservation result, combined selected checks and
observed retained clone count when available. On failure it identifies
records to inspect. The stage `collected` can accompany a failed successor.
Check the exit and the outcome together.

The report uses records saved by this invocation. It does not recheck
the host or make an independent custody decision. If summary generation
fails, the launcher still attempts to archive diagnostics, preserves
any existing failure code and returns nonzero.

The ordinary task asks the operator to confirm actual native prerequisites, builds
at a fresh ignored path, freezes and binds all eighteen jobs, compares the
reviewed compiler inputs, and invokes managed `shard run`. It keeps
records in the ignored `target/gesso-operational.<suffix>/` directory
and captures the supervisor output. The exact basket named by this
invocation must match the bound manifest; the launcher never uses the
latest-run pointer. After Shard reports completed worker retirement
(`SHARD RETAINED`), it runs the original collector on both passing and
failed-job runs. A missing or ambiguous basket, refused collection or
unestablished termination remains explicit; interrupted runs require
independent confirmation of worker stop before manual collection.

The launcher prints the path to `target/gesso-operational.<suffix>.tar.gz`.
This private diagnostic handover contains the preparation records, supervisor
log and exit statuses, matched basket (when identified), build artifact
and sidecars (when available), and collected attempt (when successful).
It also attempts to archive preparation failures after creating the record
directory. A copied basket is not custody evidence at its original path.
Inspect the archive for sensitive logs before sharing. Do not remove the
original records, basket, mounted clones or release outputs, including
by cleaning `target/`. For interrupted or pre-dispatch failures also
retain the terminal diagnostics. Six workers are the default. No separate
Git worktree is
required for managed execution: Shard owns the isolated worker clones.
Keep the origin at the bound revision and preserve its release outputs
through collection and qualification. The ordinary task does not sign evidence,
clean retained workers or manufacture an adverse predecessor. Use the
same-plan retry procedure below for a manually interrupted attempt.
Starting this task again creates a new build. An existing bound run must remain on its original
revision; the convenience task cannot migrate it to a newer commit.

The following explicit preparation procedure remains available.

From the exact clean release checkout, use Java 25, the reviewed Shard
executable and the supported native ZFS/sandbox environment. Verify the
checkout identity and installed tools before building or binding:

```sh
git rev-parse HEAD
git status --porcelain --untracked-files=all
java -version
command -v shard
command -v zfs
```

The status output must be empty. For manual preparation, keep the request,
plan, run and collected reports outside the checkout or in ignored outputs. The following request selects all eleven
strict jobs (by omission of `:selected-job-ids`) and all seven original
supplemental jobs. Save it as `/tmp/gesso-operational-request.edn`:

```clojure
{:profile-id :claim-profile/selected-qualification-v1
 :artifact-path "target/claim.js"
 :selected-operational-job-ids
 #{:operational-job/claim-orders :operational-job/claim-acquisition
   :operational-job/reservation-installed :operational-job/portable-rules
   :operational-job/claim-browser :operational-job/claim-recovery
   :operational-job/writer-isolation-lifecycle}}
```

This request leaves all five observers unobserved. Before an actual
qualification run, independently check the JVM, Typed Clojure, formal,
Aleph and Chromium lanes on the native host and add `:observers` with a
status for each of `:jvm`, `:typed`, `:formal`, `:aleph` and `:chromium`.
Use `{:status :available}` only for an available observer, and record
unavailability with its reason. The original admission floor requires
all five to be available; a planning-only selection does not establish
that fact.

Build the original Claim artifact using the **reviewed release builder**
on the exact `:dev` basis and Java 25, not the ordinary browser builder
used for diagnostic or hosted browser execution. The release builder
observes the actual compiler inputs before and after compilation and
produces the artifact, its receipt and the required release-input record.
Use a fresh checkout-relative ignored output path. The artifact, its
`.gesso-artifact.edn` receipt and `.release-inputs.edn` sidecar must all
be absent and ignored; symbolic paths are refused before compilation.
Choose another unused path rather than overwriting a retained receipt.
Never retrofit a record to existing bytes. Freeze and bind the exact
request (stop if any command fails):

```sh
clojure -M:dev -m gesso.assurance.operational-release-build target/claim.js
test -s target/claim.js
test -s target/claim.js.gesso-artifact.edn
test -s target/claim.js.release-inputs.edn
bb assurance:plan /tmp/gesso-operational-request.edn > /tmp/gesso-operational-plan.edn
bb assurance:bind-run /tmp/gesso-operational-plan.edn > /tmp/gesso-operational-run.edn
clojure -M -e '(require (quote [clojure.edn :as edn]) (quote [gesso.assurance.operational-release-build :as release])) (let [bound (edn/read-string (slurp "/tmp/gesso-operational-run.edn"))] (when-not (release/read-current! (.getCanonicalPath (java.io.File. ".")) (:binding bound)) (throw (ex-info "Missing or stale release inputs; do not dispatch." {})))) (shutdown-agents)'
bb assurance:managed-inventory /tmp/gesso-operational-run.edn > /tmp/gesso-operational-inventory.edn
```

Successful plan binding alone does not check the release-input record.
The additional read uses the same current-record check as candidate
assessment. It does not qualify the release: the production issuer still
compares the reviewed release, Node and browser compiler bases, exact
source cuts, Java inputs and observations. Retain all three original
files at the bound checkout through admission and final completion.
For the required adverse attempt and fresh full rerun, reuse the same
bound artifact and release-input record, not a new compilation.

Before spending native worker time, check the other two reviewed compiler
bases against the release-input record. Run each observation in its actual
job alias, using the same Java 25 and selected Chromium executable that
will be used by the managed workers. Save the snapshots outside the checkout:

```sh
clojure -M:dev:portable-rule-job -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire])) (println (wire/encode (inputs/observe! :node nil))) (shutdown-agents)' > /tmp/gesso-operational-node-inputs.edn
clojure -M:dev:outbox-browser -e '(require (quote [gesso.assurance.operational-build-inputs :as inputs]) (quote [gesso.assurance.wire-edn :as wire]) (quote [gesso.live.browser.chromium :as chromium])) (println (wire/encode (inputs/observe! :browser (chromium/chromium-executable)))) (shutdown-agents)' > /tmp/gesso-operational-browser-inputs.edn
clojure -M -e '(require (quote [clojure.edn :as edn]) (quote [gesso.assurance.operational-release-build :as release])) (let [read! #(edn/read-string (slurp %)) bound (read! "/tmp/gesso-operational-run.edn") r (release/read-current! (.getCanonicalPath (java.io.File. ".")) (:binding bound)) n (read! "/tmp/gesso-operational-node-inputs.edn") b (read! "/tmp/gesso-operational-browser-inputs.edn")] (when-not (release/reviewed-inputs-match? (:snapshot r) n b) (throw (ex-info "Compiler input bases do not correspond; do not dispatch." {}))) (println "Reviewed compiler input comparison matched; diagnostic only.")) (shutdown-agents)'
```

This comparison uses the same reviewed basis pins, source/configuration
cuts and Java binary identities as the final release-build evaluator.
An extra or reordered dependency, changed source cut or different Java
binary is not repaired by a green job result. Investigate the mismatching
inputs; do not change the pins merely to pass this check. The pre-dispatch
observations are diagnostic only; the worker jobs must still compile and
observe their own unchanged inputs and actual artifacts. A launcher
version probe does not establish working Chromium confinement or execution.

Inspect the full eighteen-job selection and original denominator before
launching. A reconstructed source tree with old Git HEAD metadata is not
a clean release checkout, even if its bytes match the desired commit.
Never substitute a fabricated revision, preflight marker or run binding.
With the bound run and supported native environment:

```sh
shard run --workers 6 --assurance-run /tmp/gesso-operational-run.edn
bb assurance:collect /tmp/gesso-operational-run.edn /absolute/path/to/stopped-basket > /tmp/gesso-operational-attempt.edn
```

The managed inventory uses its declared 30-minute per-job hard deadline.
Keep the stopped basket, receipts, source and mounted worker clones. On a
completed managed run expect `SHARD RETAINED`, not `SHARD CLEANED`; treat
unexpected cleanup as missing custody, not a successful qualification.
Do not clean the successful candidate until independent inspection and
final qualification are finished. The independently inspected adverse
predecessor is the exception described below. Retention after worker
retirement is not itself custody evidence.

In the trusted application launcher, use the same root, bound run,
collected attempt, live candidate options and original duty submissions
that will be supplied to `admit-operational!`:

```clojure
(require '[gesso.assurance.example.claim-release-admission :as release])
(release/request-managed-custody-review! root bound attempt options submitted)
```

These arguments are the actual current inputs, not example data or a
serialized substitute for the live admission handle. The request uses the
original admission precheck and rechecks the current assessment before
returning. It contains `:decision-format`, `:subject` and
`:required-observations`, but deliberately no accepted decision. Keep it
outside Git and restrict access to the execution owner. The owner must
independently establish historical workspace custody, worker confinement
and descendant termination for that subject, not merely sign the request.

If those observations are established, the independent owner may create
an EDN record with `:format` equal to the requested decision format, the
exact `:subject`, `:decision :accepted`, `:observations` equal to the
required observation set, and ISO-8601 `:issued-at` and `:valid-until`
instants. Sign the exact file bytes with the independently held Ed25519
key and place the raw 64-byte signature in the adjacent `.sig` file.
Before the custody namespace loads, the trusted launcher provisions
`gesso.operational.custody.public-key` (Base64 X.509 public-key bytes) and
`gesso.operational.custody.decision` (absolute path to the record) as JVM
system properties. Never give the application the owner's private key.
Keep the decision and its signature outside the release checkout or in
an ignored output directory. Admission rechecks Git cleanliness, so
untracked review files at the checkout root prevent candidate preparation.

The version-1 signature clears only the scoped workspace custody premise.
Packet 61 additionally requires an actual unsuccessful or interrupted
18-job managed attempt and a separately successful full rerun on the
same bound plan, revision, environment and artifact. Stop and independently
inspect the predecessor workers, retain its original basket and collected
attempt, and bind a fresh run ID before the full rerun. Its managed basket,
snapshot and clone GUIDs must be distinct. Do not merge partial results or
reuse predecessor observations in the successful basket; Operational
supplement retries by partial selection remain unsupported. Preserve the
predecessor basket at its original `.ygg/runs/run-<Ygg-run-id>` path.

Use `bb qualify:operational -n 6 --recovery` for this sequence on an
idle host. Keep the original work directory, both baskets and the
successor mounts. The recovery launcher records the stop observation,
checks the collected predecessor across guarded cleanup and runs the
successor against the same build.

In the trusted launcher JVM, pass that work directory to the review
function along with the checkout root, executor policies and host
configuration described below. Relative directory names resolve under
the checkout root.

```clojure
(require '[gesso.assurance.example.claim-operational :as operational])

(operational/request-retry-review! root recovery-directory policy host)
```

This reads both bindings and attempts, the original plan, the second
collection of the interrupted attempt and its stop time. It assesses
the successor with the supplied deployment configuration. Missing
submission inputs appear under `:unresolved` in the exception data.
The existing admission checks reconstruct the current assessment and
recollect the predecessor at its original location. The launcher checks
the files again before returning the unsigned request. It never uses
the retained diagnostic report as approval. No private key is needed
to prepare the request.

The unsigned version-2 request additionally contains `:retry`. The owner
must independently verify the predecessor's confinement and descendant
termination, and that it stopped before the fresh full rerun. Copy the
exact `:retry` into the accepted version-2 decision, in addition to the
same subject, observations and time fields described above. Provision the
same independently held signing key and decision path. Gesso reconstructs
the original predecessor binding and recollects its stopped basket, checks
the signed input and chronology, then requires the complete current
managed execution floor independently of the predecessor. A v1 decision
cannot qualify packet 61. A v2 decision alone cannot qualify it either.
Neither request nor signature grants release authority or starts traffic.
Do not sign observations that were not independently established.

### Admit the reviewed recovery pair

After independent review, use the same original recovery directory in
the trusted launcher with the owner's public key and signed decision
provisioned before namespace loading.

```clojure
(operational/admit-retry! root recovery-directory policy host)
```

The launcher reads the records again and reassesses the successor with
current deployment options. It requires the signed v2 decision to match
the selected predecessor run ID, attempt input, exact recorded stop time
and required observations. A valid signature for another retry or a v1
decision yields `:retry-subject-mismatch` under `:custody-refusal` when
the successor subject and other signature checks pass.

The issuer retains this selection for subsequent qualification checks.
It still recollects the predecessor basket and checks the complete
successor independently. A custody match alone cannot satisfy the other
Operational duties. Only a fully qualified candidate receives a
single-use admission handle. Installation is a separate step.

Installation consumes the handle before it checks custody again. Each
v2 check verifies the signature both before and after recollecting the
predecessor. If the two verified records differ, the check returns
`:decision-changed-during-retry` under `:custody-refusal`. These reads
cannot detect a temporary change undone between them. After a refusal,
review the current decision and obtain a fresh admission. Restoring the
original file cannot revive a consumed handle.

When the issuer refuses with `:qualification-incomplete`, inspect
`:unqualified-duties` for the remaining packet and source-duty
requirements and `:unprepared-writer-premises` for the remaining
writer readiness requirements. These are computed from the original
required sets and the current qualification result. The existing
`:workspace-custody` and `:custody-refusal` fields describe the
separate custody decision. A complete submission is only a precheck;
references and a successful managed retry do not prepare writer premises.

## Explain a missing Claim operation

For a narrow diagnostic, select `#{:claim-job/requirements}` in the request
and use the existing plan, bind and `assurance:run-narrow-shard` workflow.
Alternatively, collect the stopped managed basket using `assurance:collect`.
Inspect `[:gate-report :blocker-details :claim-control/missing-operation]`
in the resulting EDN (including when narrow dispatch exits nonzero).
The report identifies the Claim operation declaration and the enforcing
`require-original-assembly!` function by repository-relative path and var.
It distinguishes the expected refusal before application construction
proceeds from the observed outcome, refusal data and executor-call count.
A control that returns without refusing the deliberately smaller assembly
is a contradiction, even if no command executor has yet run. Restore the
coverage check; deleting the original requirement is not a repair. Missing
markers do not establish this contradiction and receive no such diagnosis.
The selected diagnostic cannot establish full qualification or authority.

### Construct the selected Claim executor and mapped inputs

Build the deployment once in the launcher JVM. Supply trusted callbacks
for choosing submission mode and checking current journal disclosure.

```clojure
(require '[gesso.assurance.example.claim-deployment :as deployment])

(defn claim-inputs! [submission-mode! may-disclose?]
  (deployment/executor-inputs! {:submission-mode! submission-mode!
                                :may-disclose? may-disclose?}))
```

The first callback receives the invocation and returns `:submit` or
`:reconcile`. Honor recovery-only requests with `:reconcile`. The second
receives the requested binding and durable record and must check current
permission to disclose the result. Both policies remain launcher duties.

Keep `:executor`, `:admission`, `:mapped-source` and `:initializer` together
for startup. The registered executor captures this exact admission and
the Claim settlement projector. Calling `mapped-inputs!` separately
creates a different admission. Use that lower-level constructor only
when checking the model and initializer in isolation.

This deployment covers one request, two helpers and one command slot
per helper. It uses the selected model's fixed revisions and logical
times. Construction reads the request, memberships, assignment and
journal at one completed snapshot and valid time. Acceptance guards
membership, updates the request and creates the assignment. After a
definite abort, the refusal plan guards the claimed request and writes
only the journal. Framed admission checks the actual writes, assertions
and publication intents. The settlement projector reads current state
for incorporated and replayed outcomes.

Building the inputs starts no host and submits no transactions. The
launcher still owns startup, access policy and writer isolation.
The conditional proof leaves its deployment obligations open.

### Prepare startup and assemble Operational evidence

In the trusted launcher JVM, supply the checkout root, bound Operational
run, collected attempt, executor policies and host configuration.

```clojure
(require '[gesso.assurance.example.claim-operational :as operational])

(defn review-claim! [root bound attempt policy host]
  (let [result (operational/assess-operational! root bound attempt policy host)]
    (prn (:unresolved result) (select-keys (:assessment result) [:blockers :candidate-blockers]))
    result))
```

Host configuration must provide the callbacks `:principal-fn`, `:may-read?`,
`:may-claim?`, `:csrf-for`, `:authorize-request?` and `:observe!`. Keep the
returned `:options` in process with the same executor and admission. These
options include the bound browser path. The launcher still supplies the
deployment configuration needed by the host and writer checks.

Candidate assessment rechecks the checkout, reconstructs the attempt
and prepares the application before evidence selection. A failed check
throws at its owning boundary. On return, inspect both `:unresolved` for
missing inputs and `:assessment` for rejected submissions and blockers.

Each packet with observation jobs requires all its selected markers.
The single submitted row uses the first job in keyword order. The
`:jobs` map names the full contributing set and the assessment retains
the reconstructed attempt. The Reservation initializer uses the
installed Reservation observation. Other source duties and packets
without observation jobs point to reviewed source symbols. These
references carry no qualification. Keep the host stopped during this
review.

The launcher also runs the issuer's writer checks on the reconstructed
attempt and the supplied deployment options. Each match adds a reference
to its evaluator. Each refusal leaves the row missing and records the
first failed check for that premise in `:unresolved`.

| Refusal | What to check |
|---|---|
| `:managed-execution` | Check the original run binding, retained basket, receipts and controls. |
| `:claim-deployment`, `:claim-writers` | Inspect the Claim acquisition, writer and publication reports. |
| `:database-owner`, `:external-writer`, `:storage-and-log` | Check the provisioned local store, custody declaration and provider configuration. |
| `:in-process-writer` | Check the reviewed sources and current launcher classpath. |
| `:host-lifecycle`, `:release-lifecycle` | Inspect the retained host and release controls for this candidate. |
| `:writer-dependencies` | Resolve the earlier writer checks before reviewing lifecycle isolation. |

For a Claim publication mismatch, inspect both helper orders in
`operational-job/claim-orders`. Join `:writer :transactions` to
`:publication-history :steps` by `:tx-id`. Each committed writer must
match the audited `:alternative` at that ID. An acceptance publishes
refresh intents, while a committed refusal has an empty publication.
An aborted attempt must match an aborted stutter. Earlier reports without
the committed alternative cannot establish this correspondence.

Use the returned `:options` and `:submitted` together for custody review.
An empty `:unresolved` map only means that the launcher found inputs for
each row. Inspect the assessment blockers too. After independent custody
qualification, the issuer repeats the writer checks with the current
options. Installation and activation still require the live owner.

### Operational deployment writer readiness and live owner binding

The production issuer separates the forty packet/source duties from the
five writer premises. A candidate decision must qualify the former and
prepare every original writer premise; it must not claim that a not-yet
installed deployment has been observed. `:prepared-writer-premises` is
not `:qualified-duties`. At v3569 database-owner, in-process and external writer readiness are
implemented. By v3577 the storage/log and lifecycle readiness evaluators
are also implemented. The production issuer refuses incomplete readiness;
implementation of an evaluator does not establish its premise.

For the selected local Claim deployment, provide `:writer-isolation` in
startup options using the existing host declaration (`:deployment-id`,
`:database-id`, `:isolation-boundary`, `:acceptance :trust-open-premises`,
`:premise-ids` containing the five original IDs) and the existing
`:local-custody` declaration with actual provisioned directory identities,
UID/GID, network namespace and standard I/O identities. The database ID
is a deployment-owned label, not an external provider attestation. The
issuer checks the declared effective provider and actual local store before
acquisition; the host checks cold process custody during acquisition.

For the first start of a dedicated store, provision empty `log` and
`storage` directories under the custody root. Build the host once in the
deployment environment using the six callbacks above and the original
provisioning records.

```clojure
(def host
  (operational/fresh-local-host!
    (assoc callbacks :source-id source-id
                     :writer-isolation isolation
                     :local-custody custody)))
(review-claim! root bound attempt policy host)
```

The helper derives both XTDB paths, selects an ephemeral loopback port,
disables the read-only port and refuses a supplied `:xtdb-config`.
It checks owner readiness and reports `:claim-store-not-empty` with
`:directory` set to `:log` or `:storage` if either contains data. It
opens no node and deletes nothing. Keep exclusive custody through
acquisition. The emptiness check observes only that moment. Use the
existing reopen path for an initialized store.

The actual privately installed owner must match the captured declaration,
source ID, local directory identities, initialization root and generation.
The activation check reobserves that owner under its retirement lock and
refuses unless all original live writer premises match. No historical fixture can satisfy the live check. The database-owner
observation is conditional point evidence, not a proof of exclusion
throughout the deployment lifetime. Completion also reobserves the exact
owner. The v3587 final consumer exists, but no production completion has
been earned.

In each readiness evaluation, the in-process, external and storage/log
writer checks all depend on a matched database-owner result. A failed
owner check blocks all three until a fresh evaluation. After a match,
each check observes ownership again. Loss of custody at that point
blocks the affected writer and therefore lifecycle readiness.

For a lifecycle refusal, inspect `:unresolved` from `writer-submission`.
`:writer-dependencies` means at least one of the four checks above is
unresolved. Correct that prerequisite first. If all four match,
`:lifecycle-requirement` points to the declared duty or its scope, while
`:release-lifecycle` points to the bound controls or regression report.
Earlier submission references cannot satisfy a fresh evaluation.

Run owner preparation in the dedicated launcher. It checks process and
thread credentials, confinement, the provisioned network namespace and
loopback-only topology. Private acquisition additionally checks open
sockets, standard I/O and inherited handles before XTDB starts. A passing
readiness review cannot establish those later conditions.

The in-process writer premise additionally requires original Claim writer
and maintenance evidence, the reviewed writer resource digests and the
ordered full-byte JVM classpath/selected Var-root observation. The issuer
captures the code cut in its single-use admission and rechecks it before
acquisition, after installation, at activation and at completion. The
registered host compares that cut with its startup code observation and
requires its exact mapped policy token and activated root to remain open
under the retirement lock. These are conditional checks of applicability
under the explicitly accepted trusted-JVM premise, not a sandbox or proof
that arbitrary in-process code cannot bypass the adapter.

The external writer premise additionally requires the selected effective
local provider to have loopback pgwire, disabled Flight SQL and no remote
extensions (remote providers, log clusters or additional modules). After
private acquisition, compare the actual registered XTDB listener sockets
and ports with that configuration, and recheck the provisioned network
namespace and loopback-only topology. The same observation is required
at activation and completion. The existing cold inherited-handle checks
remain mandatory at acquisition. Neither loopback binding nor a successful
point observation proves exclusive namespace membership or exclusion of
privileged launchers and other external writers; those remain explicit
trusted environmental premises. The native isolated-network experiment
is a separate bounded validation, not lifetime isolation proof.


### Execute and review the exact deployment lifecycle

After genuine managed qualification and the version-2 execution custody
review, use the original candidate inputs in one trusted launcher JVM.
Do not restart that JVM between steps or substitute deserialized maps for
its issued handles. Before loading the custody namespace, provision the
managed execution key and decision described above and the separately
held deployment review public key and two absolute decision paths:

- `gesso.operational.deployment.public-key` (Base64 X.509 Ed25519 public key)
- `gesso.operational.deployment.decision` (active-prefix EDN)
- `gesso.operational.deployment.closed-decision` (closed-interval EDN)

Each decision file has an adjacent raw 64-byte `.sig`. No private key
belongs to the application. Use the actual candidate options and complete
original submissions; string references alone do not qualify any duty.

The actual owner and its completion review must remain live across these
calls. The following are successive REPL expressions, not a fixture or an
automatic signing script. The trusted operator supplies the actual
`root`, `bound`, `attempt`, `options`, `submitted` and `headers` (the
selected helper, reader and denied access headers).

```clojure
(require '[gesso.assurance.example.claim-release-admission :as release])
(def handle (release/admit-operational! root bound attempt options submitted))
(def owner (release/install-admitted! handle))
(release/activate-admitted! owner)
(release/complete-admitted! owner headers)
(def active-request (release/request-operational-completion-review! owner))
```

Completion commits a real Claim and requires a fresh dedicated store. Do
not call it twice to obtain a review. A failed attempt before command
submission may be retried after correcting the refusal and rechecking the
original owner. Once a POST may have been submitted, any failure leaves
that owner with an unresolved completion outcome. Do not retry or seek a
signed completion review for it, even if the store currently looks fresh.
Use ordinary same-owner shutdown, preserve the evidence and start a new
qualification attempt with a fresh dedicated store. This is not a claim
that the previous command was rolled back. Export the exact unsigned request
using the EDN wire format, outside Git. The independent deployment reviewer
must establish the original five writer observations for that actual
prefix. If established, sign the exact record bytes with `:format` equal to the request's
`:decision-format`, its exact `:subject` and `:review-scope`, `:decision :accepted`,
`:observations` equal to `[:subject :matched-writer-premises]` in the request,
and ISO-8601 `:issued-at` and `:valid-until`. The signature must be valid
when the prefix is consumed and when drain begins. A fixture key, point
checks alone or the existence of an unsigned request is not custody.

Once the prefix decision exists, consume it and close the same owner:

```clojure
(release/approve-operational-completion! owner)
(def closed-request (release/close-admitted-for-review! owner))
(release/request-operational-closed-review! owner)
```

A failed drain yields no closed review subject. Use the ordinary owner
cleanup procedure on failure; do not fabricate a successful retirement.
The independent reviewer must then establish the full acquisition-through-
close interval, including the drain suffix, and sign the closed request's
exact `:subject`, `:decision-format` (as `:format`), `:review-scope`,
`:decision :accepted`, `:observations` equal to the active prefix's
`:matched-writer-premises`, and the issuance and expiry fields. Issuance
must follow observed closure. For both decisions the record field is
`:format`, not `:decision-format`.

```clojure
(release/approve-operational-closed-review! owner)
(release/finalize-operational-completion! owner)
```

The final result requires all 40 candidate duties and five original writer
premises for the same retired generation, with current candidate evidence
and signed review. Retain the exact disposition and underlying evidence.
Even successful finalization does not authorize traffic or a successor
owner. Do not treat hosted CI, a selected diagnostic, or fixture-signed
completion as the native managed and independently reviewed result.
