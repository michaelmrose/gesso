# Gesso R5.1 completion profiles and single-node closure ledger — v2319

Re-estimated November 23, 2026, against the accepted Gessoplan R5.1
Stage 1–17 roadmap and Part XI completion scopes, the prior v2257 ledger,
and the clean Gesso `typed-clojure` source at `4996190cecaefc79ef28693cbd4f7c5f26113e6a` (v2319).
The uploaded archive and GitHub branch match. Published as the
documentation-only revision v2320.

**Scope of the existing 62-package cost ledger:** Framework-owned
single-node construction, authoritative operations, Live, browser,
compositional certification, independent formal soundness/selected
S0–S4 transfer, and release. HumanHelp Stage 12 and multi-node
Stage 18 were **excluded from those cost estimates, not completed**.
The three release profiles below separately account for these
missing original R5.1 subjects wherever mandatory. A Gesso-owned
proving example is not a substitute for HumanHelp acceptance.

**Interpretation:** The packages below represent *remaining acceptance
work*, not absent modules or earned progress points. A closed package
requires its original requirement, an enforcing physical boundary,
positive/adversarial evidence, a current applicability statement and a
qualified completion decision. Additional tests alone do not close it.

**Unvalidated forecasting scenario (not a completion measurement):**
approximately **380 further numbered revisions from v2319** if
the larger-objective workflow actually yields **15% more qualified
work per revision** (452 × 0.85 ≈ 384). The historical scenario
range is **300–550**, with independent formal proof potentially
exceeding it. No measured package-closure throughput validates
this scenario; it is not used in the progress measures below.

**Undiscounted remaining work:** **452 old-workflow-equivalent
revision units** across **62 still-open acceptance packages**,
with **zero newly qualified closed**. The prior v2320 document
incorrectly presented 452 as the directly comparable central
numbered-revision forecast. Without demonstrated acceptance
throughput improvements, the more conservative planning center
moves toward 452. Neither number is a proven delivery bound.

## Operational checkpoint — v3807

**Profile O remains open.** This checkpoint supersedes the near-term
ordering for v3808–3831. Keep the v3068 scope below. The earlier cost
estimates are historical. Gessoplan R5.1 §11.12 requires an explicit
denominator and applicable evidence for each claim.

### What the issuer actually saw

At [v3806](https://github.com/michaelmrose/gesso/commit/80588ddd8da78616d6d53c58bd41465849b9b98b),
the managed execution regression built the Claim candidate. The launcher
stopped on five unresolved writers. A separate direct issuer call supplied
unverified references for those five rows to exercise the full refusal.
The table partitions the result of **that fixture call only**. Its test key,
simulated worker observations and opaque browser bytes confer no production
credit. Every duty still needs applicable evidence for the release candidate.

| Issuer disposition | Original identities | Count |
|---|---|---:|
| Qualified packets in fixture | 12, 23, 59, 61 | 4 |
| Unqualified rules and construction | 1, 3, 5, 11, 19, 30 | 6 |
| Unqualified host, authority and recovery | 8, 9, 10, 14, 15, 17, 27, 31 | 8 |
| Unqualified browser, Live and acceptance | 21, 22, 24, 26, 28, 29, 34 | 7 |
| Unqualified release, envelope and build | 35, 36, 37, 38, 39, 60, 62 | 7 |
| Unqualified source duties | supported-public-constructors, role-knowledge, rendered-surfaces, claim-deployment, claim-writers, reservation-deployment, reservation-writers, reservation-initializer | 8 |
| Unprepared writers | database-owner-binding, in-process-writer-exclusion, external-writer-exclusion, storage-and-log-writer-exclusion, lifecycle-isolation | 5 |

[The issuer](../src/gesso/assurance/example/claim_release_admission.clj)
compares against [the original requirements](../src/gesso/assurance/operational_release_requirements.clj).
Packet 35 also needs the release decision report after the candidate
precheck. Packet 62 needs the release, Node and browser build observations.
A missing fixture observation alone gives no evidence of a production bug.

### Which blocker to address first

The saved 18-job successor at `bcc816736b6e2c2bb3fa5fb3f6bdb4fbbcdcbad3`
allowed a separate offline comparison. The managed execution check matched.
Without the source inventory comparison, the writer checks stopped at Claim
deployment (three), Claim writers (one) and dependencies (one), just as in
the synthetic fixture. Adding the original source comparison from the
saved run's plan made construction, installed adoption, host lifecycle,
Claim deployment and Claim writers all match. The synthetic fixture itself
already checks source identity and lacks the full native observations.

With the historical reports and empty deployment options, `writer-submission`
reached the following checks. This comparison did not rebind the checkout,
recollect mounts, verify live custody or issue an admission.

| Premise | First refusal | Next evidence |
|---|---|---|
| Database owner | `:database-owner` | Source ID, declared writer premises and provisioned store |
| In-process | `:database-owner` | Resolve owner first, then check reviewed code and classpath |
| External | `:external-writer` | Owner and effective provider configuration, then installed sockets |
| Storage and log | `:storage-and-log` | Actual local directories, permissions and provisioned identities |
| Lifecycle | `:writer-dependencies` | Four prepared predecessors, release lifecycle reports and later interval review |

The empty options intentionally omit deployment declarations. The external
and storage checks both depend on owner preparation. Resolve the shared
prerequisite before diagnosing individual provider failures.

### Revised work order

| Planning window | Work and stopping condition |
|---|---|
| v3808–3809 | Bring database ownership forward. Pass one selected host configuration through launcher startup and owner preparation. Check the same source ID, writer declaration, local custody and XTDB configuration at private installation. A changed store identity must fail before acquisition. |
| v3810–3812 | Use those inputs for in-process, external and storage readiness. Check lifecycle dependencies. Establish which checks require a dedicated host and preserve their explicit refusals. |
| v3813–3815 | Check Claim deployment and writers against installed policy, principal, initializer, publication and maintenance. Reuse the existing report checks. |
| v3816–3819 | Reconcile constructors, roles, rendered surfaces and the three Reservation duties. Exercise missing consumers and a legitimate smaller application. |
| v3820–3831 | Spend the remaining physical integration budget on live owner observations, competing ownership, substituted providers, retirement and transaction history. Carry forward any unresolved source checks explicitly. |

These windows are provisional. Advance when existing evidence meets the
criterion. Preserve the later browser and Live, deployment lifecycle,
downstream, compatibility and release reviews. Reuse
[Downstream Note](../examples/downstream-note/README.md) for the clean
consumer exercise. Reserve a fresh native recovery run for a candidate
with usable deployment inputs and independent review available, or a
change that specifically requires new execution evidence. Follow the
[launcher and review procedure](claim-profile-selection.md). Completion
requires the same generation through closure and final qualification.

## Profile scope amendment — v3068 (v3067 source baseline)

The project owner selects the broader operation portfolio for Profile C
and the stronger completion targets. This amendment governs current
release planning; the dated v2319–v2322 definitions, 62-package ledger,
footprint counts and forecasts below remain historical accounting, not
updated requirement denominators. No existing R5.1 requirement is
removed. The amendment does not itself implement executable gates,
qualify an operation, issue a certificate or change Gessoplan R5.1.

- **O — Operational:** unchanged. Qualify the existing supported
  vocabulary, installed representative application, assurance CLI and
  operational/release boundaries. Do not delay O for portfolio breadth.
- **C — Compositional:** retain all original C requirements, including
  genuine HumanHelp Claim using public production models, and require
  reusable compositional certification of the operation portfolio below.
- **Formal single-node framework (excluding HumanHelp):** a distinct
  engineering target, not C's HumanHelp acceptance milestone. Require
  O, framework-owned compositional certification across the expanded
  vocabulary, independent S0–S4 and applicable production transfer,
  within the declared single-node envelope. Exclude HumanHelp and
  multi-node product acceptance, not the generic framework duties that
  those applications would depend on.
- **F — Full R5.1 plus portfolio:** retain all original F requirements,
  including complete HumanHelp and real multi-node qualification; inherit
  the expanded vocabulary and its applicable formal/physical obligations.
  Distinguish this expanded release intent from canonical R5.1 itself.

### Portfolio acceptance scope

Use [the operation portfolio](gesso-provable-operation-portfolio.org)
as the design basis. Its proposed families become required planning
subjects for C and stronger targets, not prequalified features:

| ID | Required family or capability |
|---|---|
| P01 | Nominal lifecycle and guarded conditional replacement; monotonic versions, epochs and generations |
| P02 | Creation, deletion, identity, uniqueness and referential integrity |
| P03 | Relationship updates, set membership, cardinality, disjointness and scoped quantification |
| P04 | Exact arithmetic, bounded quantities and inventory allocation |
| P05 | Fixed-point monetary domains and conserved-quantity transfers |
| P06 | Deterministic aggregation over authoritative selections |
| P07 | Temporal intervals, nonoverlap, expiration and leases |
| P08 | Atomic compound effects and command incorporation, replay and recovery |
| P09 | Hierarchical authorization, delegation and scoped capability lifecycle |
| P10 | Durable multistage workflows, compensation and progress |
| P11 | External-effect intent, dispatch, receipts, retry and reconciliation |
| P12 | Authorized reads, disclosure, caches, invalidation and presentation |
| P13 | Checked cross-family composition and permanent transfer regressions |

These IDs are planning groups, not an authoritative gate count. For each
family freeze supported domains, original-source obligations, typed
semantics, dependency/effect/frame rules, applicable proof and execution
correspondence, initialization and nonvacuous positive cases, adverse
mutations, and fail-closed admission at the actual enforcing boundary.
Use the portfolio's seven-step qualification discipline. Preserve exact
source and subject identity, protected predicate dependencies, permitted
premises and unsupported cases; no blanket claims about arbitrary Clojure,
external providers, unbounded liveness or general noninterference.
Stronger formal targets additionally require independent applicable
soundness and production transfer, not merely finite model checks.

Prefer small transfer fixtures (lifecycle, quantity reservation, ledger
transfer, booking, organization administration, fulfillment, messaging)
that reuse the same constructions and lowering. They need not become
seven production applications, and no fixture replaces real HumanHelp.
Close the current Claim vertical slice first. Broaden reusable semantics
rather than adding domain-specific executors; rerun affected earlier
examples when shared primitives change. No expansion of O's acceptance
scope or diversion from its current qualification path is authorized.

### Provisional planning scenario

From v3067, conversation-level engineering estimates were 50 revisions
for O, 115 for original C, 180 for formal single-node excluding HumanHelp,
and 350 for original F. The portfolio increment is roughly 100–150 for
compositional breadth (central 125), or 150–220 for independently
verified breadth including that compositional work (central 185).
The latter increment is not additive to the former.

| Target | Central remaining revisions from v3067 | Illustrative checkpoint |
|---|---:|---:|
| O (unchanged) | 50 | v3117 |
| Expanded C | 240 | v3307 |
| Expanded formal single-node, excluding HumanHelp | 365 | v3432 |
| Expanded F | 535 | v3602 |

These are unvalidated cumulative scenarios, not an audited package budget,
measured closure rate, upper bound or release decision. Overlap with
existing R5.1 duties and new research gaps must be reconciled before a
fresh cost ledger is claimed. The 39 general CLM-R2 conditions and 32
historical Operational packets remain open; the full original denominator
is unverified. No closure credit is earned by this documentation revision.


## Current Operational closure checkpoint — v3085

See [Operational closure review](operational-closure-v3085.md) for the
v3084 source-based 32-packet crosswalk, remaining acceptance boundaries
and next execution order. The selected Claim infrastructure now has all
21 observation contracts and five release gate observers, not a qualified
strict run or an independently complete O denominator. No scope, historical
cost or completion decision changes.

## Three explicit release profiles and measured nearness — v2321 review (v2322)

**Authority and date.** This is a human-readable planning view
over the original R5.1 requirements, not an issuer, a release
admission decision or the authoritative requirement denominator.
The Gesso source baseline remains **v2319** at
`4996190cecaefc79ef28693cbd4f7c5f26113e6a`. Revisions
v2320 and v2321 changed **only this documentation**; the
`typed-clojure` head examined for this review is v2321 at
`577d583c145079e1c8e060be7e35d49d14ffa7a6`. Canonical scope and evidence policy:
Gessoplan R5.1 on `main`, especially Part XI
`11.12`–`11.17` and Part XII `12.10`–`12.11`.
The profile names below are new *release intents*, not
renamings or purported completion of stronger Part XI milestones.

### Profile O — Operational Gesso and usable assurance CLI

**User value:** A documented, genuinely usable **single-node
Gesso framework** for supported typed rules, admitted operations,
Biff/XTDB authority, Choreo, server-rendered browser effects
and Live, with a **Ygg-mediated CLI** capable of selecting its
original source-derived checks, executing them and reporting
the exact checked scope, failures, missing coverage and trusted
premises. Include a genuinely installed representative
Gesso-owned application, portable positive and adversarial
examples, reproducible toolchain and selected host/release
qualification. A green run is not a substitute for actual
application behavior or mandatory current enforcement.

**Boundaries:** This is a newly named *narrower Gesso-framework
release intent*, **not** the original Part XI
`milestone-operational-application`, which specifically requires
the complete independent HumanHelp Part VIII product capability
inventory. Independent S0–S4 theorem transfer, the full HumanHelp
product and multi-node Stage 18 are not requested for O.
No guarantee required for the O profile may be silently
downgraded; dynamically enforce the actual selected contracts.

**Bookkeeping subset:** Tracks O and Q, nominally packages
**22 + 10 = 32** (202 undiscounted old-workflow-equivalent
units). Any original mandatory cross-track prerequisite must
still be included when the real profile is derived; 32 is not
a complete original-requirement denominator.

### Profile C — Compositional single-node certification

**User value:** O plus reusable, source-complete, non-vacuous
typed-rule/proof/issuer and assembly certification at the
supported original-source scope, current dependency/evidence
rechecking, truthful opaque premises, actual writer and
initializer coverage, paired negative/positive checks and a
**genuine multi-record HumanHelp Claim pilot using its public
production models**, as required by R5.1 Part XI 11.14.
A simplified Gesso-owned Claim-like example (#42) may prepare
the infrastructure but **does not satisfy the HumanHelp pilot**.
The genuine Claim pilot is an **additional, unestimated
subject outside the present 62-package ledger**; it is not
to be silently included as a fictitious passed package.

**Boundaries:** This aims at the selected Part XI *compositional
certification* milestone, not the separate complete HumanHelp
*operational-application* milestone. Independent S0–S4
meta-theorems and all production transfer remain separately
open unless the selected claim itself requires them. The
certification result must name any accepted trusted premises;
an unavailable mandatory proof is never a passing certificate.

**Bookkeeping subset:** Tracks O, Q and C, nominally
**22 + 10 + 21 = 53** single-node packages (348 undiscounted
units), **plus the separately unmeasured actual HumanHelp
Claim-pilot requirements** and any mandatory cross-track edges.

### Profile F — Full Gessoplan R5.1 completion

**User value:** Every applicable original R5.1 requirement
within the expressly selected completion envelopes, including
**all four independent Part XI milestone judgments**:
(1) full real **HumanHelp operational application** against
Part VIII's independent capabilities; (2) genuine
**compositional certification** with actual Claim; (3) exact
independently checked **external S0–S4 formal/production
correspondence frontier** from Parts IX–X and Stage 16–17,
with warranted trust assumptions; and (4) **multi-node
production** Stage 18 on real independent processes/hosts,
router failure/recovery, authorization, durable Live,
mixed-release compatibility and measured fault/scale envelopes.
A full profile composes four separately justified decisions;
it does **not** turn them into a single theorem that proves
arbitrary Clojure, browsers or all possible network schedules.

**Boundaries:** All original chosen mandatory gates, real
positive capabilities and adversarial paths must be
qualified, not inferred from a generated partial catalog.
No narrower O/C result counts as F. Full R5.1 explicitly
includes HumanHelp and multi-node, which the earlier
single-node forecast excluded. The accepted environment,
premises, topology and theorem scope remain explicit, never
universalized.

**Bookkeeping subset:** All **62** framework single-node
packages (452 undiscounted units), **plus** the separately
required complete HumanHelp Stage 12/Part VIII acceptance
inventory and the multi-node Stage 18 production acceptance
inventory. These outside inventories have **not** been
enumerated or estimated in this 62-package report. Therefore
**452 is not a full-R5.1 remaining-work forecast**.

### How close are we, based on current evidence?

The following counts are **exactly reproducible from the
62 current work-package rows below**, not from a claimed
percentage of R5.1 completeness. A "substantial base",
"advanced partial", or "partial" means an *implementation
footprint reported in the ledger*, not an established gate.
"Early", "open" and "research" are also not formal gate
results. Every package currently remains **unqualified for
full package closure**. A package can contain many original
mandatory assertions and tests; one package is never
one original obligation.

| Profile | Ledger subset | Described implementation footprint | Early / open / research | Qualified packet closures | Extra original-profile subjects |
|---|---:|---:|---|---:|---|
| **O** | **32** (O+Q) | **29/32** (substantial 5, advanced 5, other partial 19) | early 3, open 0, research 0 | **0/32** | Ygg assurance-profile admission, completeness and CLI execution/reporting not yet qualified |
| **C** | **53** (O+Q+C) | **45/53** (substantial 6, advanced 5, other partial 34) | early 4, open 4, research 0 | **0/53** | Actual multi-record HumanHelp Claim acceptance not measured in this ledger |
| **F** | **62** (O+Q+C+F) | **46/62** (substantial 6, advanced 5, other partial 35) | early 4, open 4, research 8 | **0/62** | Original HumanHelp whole-product and real multi-node denominators unassessed, not zero |

The footprint counts describe **how widespread current partial
implementation work is**, not how near completion is as a
percentage, and they do not earn any Part XI gate `:passed`
status. The **0 qualified packet closures** comes from the
existing ledger's deliberately strict package-complete
criterion, not from a new execution of every underlying
test. The two selected exact-v2319 CI workflows (Typed
Clojure assurance and Ansatz regressions) passed; that
is useful local evidence, **not** source-complete operational,
compositional, formal or multi-node admission.

**Currently knowable distance:** O needs qualification of
all 32 selected framework packets and the CLI/evidence
interface; C needs the 53 selected packets **plus**
real HumanHelp Claim and issuer/source completeness; F
needs all 62 **plus** the independently required
HumanHelp operational and multi-node inventories.
Because the external F denominators and exact executable
profile gates are **not yet frozen**, the percentage
distance to C and F is **unknown**, not 0%, 50% or
`46/62`. A 0/32 or 0/53 packet-closure ratio is
**not** a claim that zero useful work is complete.

**Most consequential unsatisfied joins:**

| Profile | Principal currently unqualified acceptance links | Existing ledger pointers |
|---|---|---|
| O | Complete original feature and source inventory; one real admitted Biff→guarded XTDB→durable Live→authorized browser positive/rejection/recovery path; real four-phase release decision and full current test/adoption/CLI output | #01, #10–12, #15, #23–24, #29–31, #34–39, #59–62 |
| C | Independently complete physical writer/initializer and original operation inventory; source-complete issuer and effect/consequence checking; true multi-record positive/adversarial Claim pilot in production HumanHelp models | #16, #18, #25, #32–33, #40–49 and separate HumanHelp Claim |
| F | Genuine independent theorem and checker/issuer/typed atom/physical transfer with S0–S4 honesty; all required HumanHelp capabilities; actual qualified two-host/router/Live/rolling-release/failure histories | #50–58 plus Part VIII/Stage 12 and Stage 18 |

### Proposed Ygg measurement contract — not implemented

Make **Ygg** the generic CLI and Shard its execution engine;
Gesso retains all semantic/checker/release authority. The
following commands describe the *desired* UX, not
currently supported Ygg commands:

#+begin_src sh
ygg check --profile operational -n 8
ygg check --profile compositional -n 8
ygg check --profile full-r5.1 -n 8
ygg report --profiles
ygg explain --profile full-r5.1
#+end_src

Before executing a selected profile, Gesso must freeze the
**original** requirement IDs and their independent owner/
scope, explicit exclusions, required positive and negative
histories, checker or physical-observer identity, actual
source/installation/served asset version, environmental
premises, complete selected job and proof inventory, and
release intent. Shard then executes the *predeclared
inventory* with durable attributable receipts. Gesso
checks actual results, provenance and dependency
applicability. Ygg may render and compare them; it
cannot invent missing passes or issue its own semantic
certificate.

The root progress view should preserve separate totals
for independently required product capabilities, source/
assembly closure, physical execution, typed judgments,
S0–S4 proof and transfer, mutation rejection, recovery,
compatibility and all mandatory test coverage. Every
original gate receives the exact Part XI classification
`:passed`, `:failed`, `:incomplete`, `:unavailable`,
`:unsupported`, `:skipped`, `:stale` or `:missing`;
trusted premises and conditionality stay attached.
Report `qualified_passed / all_mandatory_original`
**only after independently validating that denominator**.
If that validation itself is incomplete, print
`denominator: unverified` and `completion: not established`,
not a conveniently smaller percentage. A passing checker
job is evidence for only its checked proposition, not
automatic completion of a higher profile.

To measure actual convergence from run to run, report
each newly qualified original gate, reopened/stale gate,
newly discovered original requirement, supported
unexamined boundary, explicitly approved profile
change, and the **first required missing boundary**
for each profile. The report must separately show
*runner success*, *assurance claim disposition*,
*release admission* and the four independent Part XI
milestone results. Persist the immutable source/profile
identity for comparisons. Do not let a successful weaker
profile or a copied EDN receipt upgrade a stronger one.

**Next evidentiary objective:** Freeze O's complete
original-source denominator and deliver one fully
qualified original admitted operation through actual
Biff/XTDB/Live/browser/release boundaries, then a
materially distinct second operation using the same
assurance machinery. This is a proposed priority,
not a claimed new gate or source implementation.

## Maintenance and re-estimation policy

This is a **dated planning snapshot**, not a live task queue, a release gate,
or the authoritative R5.1 requirement denominator. Actual code, tests,
installed evidence and the original R5.1 obligations remain authoritative.

- **Do not update this document after each source revision, test, or CI run.**
  Ordinary Gesso development proceeds without a corresponding plan edit.
- Revisit it when the project owner **asks for a progress estimate** or
  explicitly requests a change to the selected completion scope. A major
  change in technical feasibility may prompt a discussion, but should not
  silently rewrite the estimate.
- When re-estimating, inspect the then-current branch, the original R5.1
  obligations, the actual evidence and this existing ledger. Record the
  baseline revision/date, *which packages really closed*, new obligations,
  changed scope, revised package costs and revised forecast. Do not merely
  subtract commits elapsed.
- Keep the work-package IDs as stable references where practical. If an item
  splits, merges or is superseded, explain the mapping. A package is closed
  only when its selected acceptance evidence is qualified; additional
  defensive tests alone do not automatically count as closure.
- Maintain a short revision-history note when this planning document is
  deliberately refreshed. Update it in a separate numbered commit, not
  bundled into routine feature or bug-fix commits.

**First publication:** v2210 adds this document to the repository while
preserving its **v2209 estimate baseline**. That documentation-only commit
does not close any work package or change the original forecast.

**Re-estimation:** v2230 revises this document from the **v2229 source
baseline**. It does not count as framework closure work, and the 470-revision
forecast is measured from v2229, not from the documentation commit.

**Re-estimation:** v2258 revises this document from the **v2257 source
baseline**. The planning commit itself does not qualify a new feature or gate,
and the 464-revision estimate is measured from v2257, not v2258.

**Re-estimation:** v2320 revises this document from the verified
**v2319 source baseline**. The documentation-only commit closes no new
framework work package; the *undiscounted* 452-unit estimate is
measured from v2319, not from v2320.

**Forecast reconciliation:** v2321 corrects a method mismatch in
v2320's report: it keeps the 452-unit package budget but restores
the *conditional* roughly 380-revision working forecast consistent
with the 375-revision v2290 discussion. This documentation-only
correction does not close an acceptance obligation.

**Three-profile measurement:** v2322 records provisional O/C/F
completion intents and baseline evidence-footprint versus qualified
closure counts. It expressly adds unmeasured HumanHelp and
multi-node R5.1 responsibilities to F, without counting those
as closed, editing the original specification or modifying
the framework source. The CLI commands are proposals only.

## Re-estimation ledger — v2229 source baseline (published v2230)

**Evidence interval:** v2210–v2229 on `typed-clojure`, from original
v2209 estimate commit `43bc18dc193e42613fda8f3f1f38b90190bcc440` to
`1b1e1d4a71f7c6075be99ecc40ae21c35af3d372`. The only planning-only
revision in the interval is v2210. v2211–v2225 primarily strengthen the
single-node durable outbox, worker/lease identities, Biff host restart,
receipt reconciliation, partial-emission uncertainty, and physical
late-interest/reconnect/reclaim scenarios. v2226–v2229 add bounded source
error retention, active coalescing state, unresolved puts per consumer and
SSE frame-write timeout/retirement. These are *verified narrower results*,
not a certificate for all applications or subscribers.

**Observed qualified CI at exact v2229:** Typed Clojure assurance
(`45056470053`), Ansatz proof regression (`45056470060`), and strict
Chromium/HTMX/XTDB outbox convergence (`45056470113`) all completed
successfully. These jobs do not constitute a full, predeclared release or
independent S0–S4 production transfer gate. No new work from this interval
establishes R5.1's four independent completion milestones.

**Package accounting:** 62 still open, zero newly *fully closed*. In
particular, #27, #28 and #29 are materially stronger but still depend on
source-to-authority joins, current client permission, a complete
registration/reacquisition seam and declared physical load/recovery bounds.
The v2229 changes expose/handle resource risk inside these *existing*
packages; no R5.1 requirement was dropped or newly invented.

**Remaining-work estimate adjustment (expert planning, not measured velocity):**

| Package(s) | v2209 → v2229 estimated revisions | Evidence-based reason |
|---|---:|---|
| #09 host lifecycle | 5 → 4 | Concrete Biff worker restart, ownership and termination cases |
| #25 served browser correspondence | 7 → 6 | Strict physical browser recovery and reconnect gates, not full served-asset proof |
| #27 durable outbox reconciliation | 7 → 4 | Receipt, lease, worker, cold-host and uncertain-submission evidence |
| #28 source/interest/SSE resources | 7 → 4 | Bounded source errors, coalescing scopes, pending puts and SSE frame timeout |
| #29 real recovery and convergence | 9 → 5 | Restart, late interest, missed-notice, lease-race and real Chromium gates |
| #59 cross-suite qualification | 6 → 5 | Expanded current CI selection; full suite and release gate still needed |
| All other packages | unchanged | The v2229 interval supplies no qualified closure evidence sufficient to lower them |
| **Total** | **483 → 470** | **13 fewer remaining, zero packages closed** |

Stage 9 now estimates 19 revisions remaining instead of 29; the other
changed stages together account for 3 revisions of reduction. Operational
track O falls from 140 to 129, C from 147 to 146, Q from 92 to
91, and F remains 104. The original-range uncertainty remains high. A smaller
remaining estimate does *not* imply that 13 of the 20 elapsed commits
were equivalent to completed mandatory acceptance gates.

## Re-estimation ledger — v2257 source baseline (published v2258)

**Evidence interval:** v2230–v2257, exactly **31 Git commits** after the
v2229 source baseline, including the v2230 estimate edit and **30 source,
test or CI commits** (some commits reuse a revision label, notably v2252
and v2256). The baseline-to-head diff touches **25 files**, with **6,128
insertions / 71 deletions**. This is not 28 independently closed gates.

**Verified advances, by original boundary:**

- v2231–v2244: bound active Live consumers, expose HTTP capacity refusal,
  retire stalled SSE streams, retain failed-release debt, add bounded and
  paced scheduler retries/backoff, and test shutdown and admission races.
  Neither a dead subscriber nor a failed cancellation silently transfers
  its authoritative notice or proves browser adoption.
- v2245–v2249: define concrete JDK listener lifetime and a distinct actual
  Netty final-write completion observer. The latter is **not** TCP delivery,
  producer quiescence, an authorized DOM swap, or general host shutdown.
- v2250–v2257: add a **separate opt-in Aleph 0.9.11 HTTP/1 qualification**
  and tests with real peers. Bind authorized source-backed SSE sessions to
  physical channel-close callbacks, route-owned cancellation/recovery debt,
  bounded reconciler scheduling and later terminal disposition; preserve a
  healthy peer while recovering a failed dead-peer release. The test harness
  exercises a real Biff/XTDB-backed host and actual source interest.
- The exact v2257 head has **four completed successful GitHub Actions lanes**:
  [Typed Clojure assurance](https://github.com/michaelmrose/gesso/actions/runs/45077519299),
  [Ansatz proof regression](https://github.com/michaelmrose/gesso/actions/runs/45077519296),
  [strict Chromium/HTMX/XTDB outbox](https://github.com/michaelmrose/gesso/actions/runs/45077519295),
  and [real Aleph HTTP/1](https://github.com/michaelmrose/gesso/actions/runs/45077519339).
  These attest their **selected** executable scopes, not the full JVM,
  browser, deployment, release or independent S0–S4 transfer denominator.

**What did not change:** No new source-to-selected-installation proof spans
an original admitted command, every guarded production writer, durable
publication intent, a currently authorized subscriber and the exact
browser-adopted result. The optional Aleph adapter is **not automatically
installed** as Gesso's production server. HTTP/2, arbitrary asynchronous
continuations, real load/security bounds, application-wide writer/route
inventory, four release decisions and independently justified S0–S4 transfer
remain open at their respective profiles. In particular, a channel close
is not proof of effect completion, and a green proof regression is not a
universal kernel theorem.

**Package accounting:** IDs **01–62 remain open**; **zero packages closed**
and **zero new packages added**. The v2257 work strengthens the existing
host/resource/recovery/test packets, not their original requirement denominator.
Costs below are *planning judgments* based on reduced implementation risk for
particular supported paths, **not earned progress points**:

| Package | v2229 → v2257 remaining revisions | Justification and surviving gap |
|---|---:|---|
| #09 host lifecycle | 4 → 3 | Actual listener and Biff-backed route cleanup tests; whole installed host, provider and failed compensation still open |
| #28 source/authorized SSE lifecycle | 4 → 2 | Bounded consumers and retries, route-owned release plus physical Netty handoff; source-wide current admission and arbitrary continuations remain open |
| #29 physical recovery/convergence | 5 → 3 | Real disconnect, held healthy peer, recovery and hosted Chromium evidence; no one-application complete adoption/fairness proof |
| #59 selected cross-suite CI | 5 → 4 | Fourth strictly executed real-Aleph lane; no full predeclared complete release gate |
| Other 58 packages | unchanged | No qualifying new closure or measurable supported-scope reduction |
| **Total** | **470 → 464** | **6 fewer estimated remaining revisions over 31 commits; no package closed** |

Stage 4 falls **15 → 14**, Stage 9 **19 → 15**, and cross-stage **21 → 20**;
all other stages are unchanged. Track **O 129 → 124**, **Q 91 → 90**,
**C 146 → 146**, and **F 104 → 104**. The new project arithmetic
(v2257 + 464 = v2721) is **22 revision numbers later** than the earlier
v2229 + 470 = v2699 illustration; this is a calibration warning that
physical qualification can consume more commits than prior packet costs
anticipated. It is **not** a reason to count narrow safety work as failure,
nor to forecast by simple subtraction.

### Completion and release reading against R5.1

R5.1 §11.17 requires independently justified **operational application,
compositional certification, external formal verification and multi-node**
milestones, not a single completion percentage. Stage 12 HumanHelp and
Stage 18 multi-node are **excluded from this forecast**, *not completed*.
The three included framework-owned profiles should be read distinctly:

- **Operational/release profile O+Q:** physical XTDB guards, Choreo and
  Live/browser pieces exist, and the physical SSE/host envelope is stronger.
  Original-operation-to-installed-application coverage, trusted current
  access, full UI adoption, release activation and compatibility remain
  **partial/unestablished**.
- **Compositional profile O+Q+C:** source checking, typed interfaces,
  internal proof checking, substantial physical test witnesses and negative
  cases exist. The **independently supplied requirement/writer inventory**,
  original-source-to-issued semantics, multi-record canonical proving
  application and one joined end-to-end acceptance path remain **open**.
- **Independent formal frontier O+Q+C+F:** Typed Clojure and Ansatz run
  in exact-head CI. They **do not establish** the requested general S0/S1
  theorem or selected S2/S3/S4 transfer and running physical correspondence;
  the independent theorem boundary remains **open**.

The four release decisions of R5.1 §11.02 (candidate, installation,
activation, completion) are still a separate unclosed system; passing CI
or a source-only preflight is not a release admission certificate. This
is an accounting of *supported evidence*, not a newly weakened completion
claim, and it does not pronounce HumanHelp complete by substituting a
Gesso-owned test fixture.

## Re-estimation ledger — v2319 source baseline (published v2320)

**Evidence interval:** v2258–v2319 is **62 commits** after the v2257
baseline, comprising one planning-only revision (v2258) and 61 source
or test commits. The complete baseline-to-head diff touches 24 files,
with 8,351 insertions and 128 deletions including the prior planning
edit. Commit count and lines changed are **not** evidence of completed
original requirements.

**Qualified advances, with explicit boundaries:**

- **v2259–v2266:** Selected release-phase diagnostics now evaluate an
  original operation catalog, including source omissions and a selected
  physical Biff installation. This does **not** independently inventory
  all application capabilities or grant release/activation authority.
- **v2267–v2279:** Actual selected Biff HTTP traffic can be fenced by
  a host-local Ring mechanism; SSE/continuation leases can retain
  physical work through known Aleph/Netty endpoints. A Netty write
  completion is **not** receipt or browser adoption, and an opt-in
  mechanism is not proof of its installation in every application.
- **v2280–v2295:** Failed stop and bounded retry remain visible;
  selected private assurance probes can no longer bypass a retired
  fence. Real HTTP and adversarial tests exercise selected original
  startup, probe draining, stop and failed-cleanup transitions.
- **v2296–v2319:** Real deadlocks, lock-order problems and races in
  original Biff/host, installed-source, guarded-adapter and consumption
  probe paths were repaired and permanently tested. In particular,
  v2319 verifies that a racing stop cannot overwrite the original
  consumption probe's provisional `:starting` ownership. This does not
  prove general deadlock freedom, comprehensive resource bounds or
  fault-free recovery for unregistered work.

**Exact-head CI evidence:** At `4996190cecae`, GitHub Actions shows
[Typed Clojure assurance](https://github.com/michaelmrose/gesso/actions/runs/45284438539)
and [Ansatz proof regression](https://github.com/michaelmrose/gesso/actions/runs/45284438558)
completed successfully. This review did not execute a complete local
Ygg, JVM, CLJS, Chromium/HTMX/XTDB, real Aleph, load, security or
deployment suite. The four exact-v2257 selected CI lanes described
earlier are *historical*, not fresh exact-v2319 results.

**Still open:** One original source-to-enforcing Biff handler-to-all
authorized XTDB writers-to-commit-bound Live publication-to-current
subscriber-to-served browser-adopted result has not been independently
qualified. Four phase diagnostics do not issue production release
admission; selected HTTP/transport tests do not establish whole
deployment inventories, true rollback, rolling browser generations
or all host producers. Independent S0/S1 soundness and selected S2–S4
production correspondence remain unproved. Neither HumanHelp nor
multi-node completion is claimed here.

**Package accounting:** All **62 IDs remain open**, with no new
package, no newly closed packet and no expansion of the accepted
requirements denominator. The estimates below adjust costs, *not*
the definition of acceptance:

| Package | Remaining at v2257 → v2319 | Evidence and residual gap |
|---|---:|---|
| #09 host lifecycle | 3 → 2 | Actual selected Biff startup/stop, retry and concurrency safety; full producer/provider termination remains open |
| #31 installed Biff source | 8 → 6 | Source-pinned HTTP installation and fence; all deployed routes/writers unproven |
| #34 installed canonical acceptance | 12 → 11 | Stronger physical negative cases, not an end-to-end source→browser certificate |
| #35 release decisions | 10 → 7 | Four selected phase diagnostics; release authority explicitly not issued |
| #36 source/build reuse | 12 → 11 | Original selected source binding, not full build/cache/proof provenance |
| #37 activation/rollback | 12 → 10 | Selected traffic activation and failed-stop refusal, not general rollback |
| #39 retirement/completion | 12 → 10 | Continuation leases and tested retirement; whole release completion open |
| All other 55 | unchanged | No additional complete accepted evidence supports reducing costs |
| **Total** | **464 → 452** | **12 fewer estimated revisions after 62 commits; zero packets closed** |

Stage 4 changes **14 → 13**, Stage 10 **44 → 41**, Stage 11
**58 → 50**; all other stages are unchanged. Track O changes
**124 → 121**, Q **90 → 81**, while C stays **146** and F
**104**. The updated cumulative profiles are operational/release
**202**, compositional **348**, and selected independent formal
frontier **452**.

**Calibration:** The earlier illustration v2257 + 464 = v2721
becomes v2319 + 452 = **v2771**, *50 revision numbers later*
despite useful physical safety work. This is a warning against using
elapsed revisions to assert closure, not a delivery target or reason
to weaken any R5.1 gate. Prioritize a selected joined installed
source→operation→XTDB→publication→authorized browser path and
predeclared release acceptance over indefinitely expanding adjacent
shutdown and transport wrappers.

## Forecast reconciliation — v2321

The assessment at **v2290** gave **375 numbered revisions remaining**
(range **300–550**) for the same single-node R5.1 scope, excluding
HumanHelp and multi-node. It estimated roughly **440 remaining
old-workflow-equivalent units**, then provisionally discounted the
future commit count by **15%** for the larger acceptance-oriented
one-file revision workflow: 440 × 0.85 = 374 ≈ **375**.

The v2320 progress ledger updated the itemized **undiscounted**
sum to **452** units at v2319, but silently dropped the workflow
adjustment. Its headline of 452 *numbered revisions* was therefore
not directly comparable with 375. Holding the v2290 method constant
gives 452 × 0.85 ≈ **384**, expressed as **about 380 remaining
numbered revisions from the v2319 source baseline**.

This does **not** establish that larger source edits have produced
15% more *accepted R5.1 requirement closure*. All 62 packages are
still open, and real independent S0–S4 formal transfer remains
uncertain. Treat **380** as a conditional working estimate, **452**
as the undiscounted package sum, **300–550** as the provisional
forecast range, and **300–800+** as a wider stress scenario.
If the next genuine installed source-to-production acceptance paths
do not retire work packages faster, remove the 15% discount
rather than counting lines or tests as earned completion.

## Upcoming single-node work — recommended execution order

This is an **ordered working hypothesis**, not permission to skip other
R5.1 obligations or replace their original denominator. Each next
revision should select one current source boundary and prove its narrow
claim with a positive and an adversarial control. Re-plan at the next
owner-requested estimation, not after every commit.

| Priority | Current packet(s) | Concrete next boundary and accepted evidence |
|---|---|---|
| 1 | #26, #14–#18, #30–#34, #40–#43 | **Close one selected original-source-to-installed application path:** authoritative actor/operation and guarded XTDB effect, atomic publication intent, selected writer/initializer inventory, authorized interest and one actual browser adoption. The positive and a bypass/adversarial control must reach the real enforcing boundary |
| 2 | #09, #28–#29 | Complete the **actual selected host/transport profile**, joining admitted SSE route, bounded source state, failed release, Netty/producer quiescence and shutdown. Keep optional Aleph qualification separate from automatic installed-host adoption, HTTP/2 and unproved continuations |
| 3 | #25, #28–#29, #31–#32 | Demonstrate **initial authorized interest, source-to-browser identity and post-disconnect reacquisition** across actual served assets. An advisory cannot create a new read/refresh permission, and a physical write is not a DOM adoption |
| 4 | #27, #12, #17 | Reconcile committed/attempted/acknowledged/uncertain command and outbox evidence across cold host, late send and lease reclaim. Retain the selected result and retry scope under failure |
| 5 | #35–#39, #59–#62 | Create a single-node **predeclared release decision and artifact/handler gate**, with failed activation, genuine rollback, directional compatibility, whole selected suite and load/security envelopes |
| Parallel | #03–#07, #40–#58 | Advance Typed Clojure, source-derived certification and **independent Ansatz S0–S4** only against still-open exact proof/transfer obligations. Positive examples or bounded sample checks cannot be promoted to unconditional soundness |

**Near-term stopping rule:** v2231–v2319 has strengthened the selected
physical SSE/host/release boundaries, including concrete concurrency
repairs. **Do not continue indefinitely through neighboring transport
and shutdown wrappers** unless a reproduced defect requires the fix or a
predeclared original acceptance gap is actually being closed. Prioritize a complete selected
original-source-to-Biff/XTDB-to-publication-to-authorized-browser path,
including positive and adversarial evidence and the independent writer/
capability denominator. Keep incorporated, attempted, acknowledged,
observed and browser-adopted outcomes distinct.

## Budget by stage

| Stage | Theme | Closure packets | Undiscounted revision-equivalent units |
|---|---|---:|---:|
| 1 | Source ownership | 2 | 6 |
| 2 | Typed rule semantics | 3 | 12 |
| 3 | Propositional proof checking and induction | 2 | 10 |
| 4 | Biff/host context | 3 | 13 |
| 5 | Authoritative operations | 3 | 17 |
| 6 | Physical XTDB mediation | 5 | 35 |
| 7 | Choreo and projection | 3 | 22 |
| 8 | Browser effects and continuity | 4 | 28 |
| 9 | Live publication and recovery | 4 | 15 |
| 10 | Application assembly and installed closure | 5 | 41 |
| 11 | Release integrity/compatibility | 5 | 50 |
| 13 | Source-derived certification | 4 | 40 |
| 14 | Mutation and negative coverage | 3 | 22 |
| 15 | Counterexamples and explainability | 3 | 17 |
| 16 | Independent proof-kernel soundness | 4 | 39 |
| 17 | Formal-to-production transfer | 5 | 65 |
| Cross | Cross-stage verification and packaging | 4 | 20 |
| **Total** |  | **62** | **452** |

## Cost by practical track

| Track | Undiscounted units | Interpretation |
|---|---:|---|
| O — Operational/semantic core | 121 | Finish actual source→host→command→browser/Live runtime contract |
| C — Compositional assurance | 146 | Source completeness, writer coverage, conditional certification, negative conformance |
| Q — Release/integration | 81 | Selected release qualification, activation/compatibility, whole-suite test and packaging |
| F — Independent formal transfer | 104 | S0/S1 theorem and selected S2–S4 production-applicability frontier |

## Source-based stage evidence and remaining packets

### Stage 1 — Source ownership

Existing evidence: Source-owned semantic identities are extensively modeled; independent required product denominator not complete for generic release.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 01 | Freeze original semantic identities and a concrete framework-owned requirement inventory | O | 3 | partial |
| 02 | Trace actor, target, relationship, source owner and operation IDs through consumers | C | 3 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 2 — Typed rule semantics

Existing evidence: Closed rule language, evaluator, typed semantics and negative tests exist; complete supported use-site scope remains qualified.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 03 | Close rule-reader, absence/nil/false and ordered-evaluation use cases | O | 4 | substantial base |
| 04 | Qualify use-site knowledge, authorization and dynamic premises | C | 4 | partial |
| 05 | Complete eligible/negative portable JVM/CLJS rule corpus | O | 4 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 3 — Propositional proof checking and induction

Existing evidence: Production seven-rule kernel and conditional checkers exist; universal independent soundness explicitly open (Stage 16).

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 06 | Close limited inference/induction checker contract and unsupported outcomes | C | 5 | substantial base |
| 07 | Bind issued proof conclusions, open premises and source-derived dependency inventory | C | 5 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 4 — Biff/host context

Existing evidence: Checked Biff hosts/routes, opt-in physical Aleph HTTP/1 and bounded SSE cleanup. v2267–v2319 adds selected original Biff HTTP traffic fencing, private-probe closure, failed-stop/retry qualification and permanent deadlock/race tests. Complete installed-host adoption, other producers and load bounds remain open.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 08 | Pin actual Biff/Ring/Aleph/XTDB/CLJS provider profiles and host constraints | O | 5 | partial |
| 09 | Close host startup, lifecycle, termination and failed-compensation behavior | O | 2 | advanced partial: original Biff startup/stop, retry and race controls; whole host closure not established |
| 10 | Prove correct request principal/context forwarding and host/handler adoption paths | O | 6 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 5 — Authoritative operations

Existing evidence: Command, certified-plan, outcome and recovery modules exist; full source-to-authority adoption remains partial.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 11 | Close the public operation catalog and source-to-command identity | O | 6 | partial |
| 12 | Complete command-unknown recovery, deduplication and settlement semantics | O | 5 | partial |
| 13 | Connect authorization, guard/frame obligations and after-commit effects to originals | C | 6 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 6 — Physical XTDB mediation

Existing evidence: Numerous physical XTDB gateway tests and correspondence modules; actual installed writer/initializer exhaustiveness and universal refinement remain open.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 14 | Connect one original declared operation to the exact immutable one-shot XTDB submission | O | 7 | substantial base |
| 15 | Qualify multi-document atomic guards, prestate, poststate and full write frame | O | 8 | partial |
| 16 | Establish actual writer and initializer completeness, including bypass-negative controls | C | 8 | open |
| 17 | Bind backend transaction, readback, receipt and commitment identity under failure | O | 6 | partial |
| 18 | Reconcile abstract steps to observed physical histories with explicit trust ledger | C | 6 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 7 — Choreo and projection

Existing evidence: Executable Choreo semantics, projection and JVM/Node parity tests; whole real-application coverage/correspondence partial.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 19 | Complete Choreo global admission and distributed knowledge/premise checks | O | 7 | substantial base |
| 20 | Establish same-subject global-to-role projection/trace correspondence | C | 8 | partial |
| 21 | Test role-local recovery branches, portable CLJC/CLJS execution and negative histories | O | 7 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 8 — Browser effects and continuity

**v2464 evidence checkpoint (not a re-estimate):** See
[managed acquisition assurance checkpoint](gesso-managed-acquisition-checkpoint.org)
for the v2429–v2463 restricted acquisition implementation, fresh focused
results, physical qualification blocker and next operational boundary.
No original gate or packet is declared closed by that checkpoint.

Existing evidence: Large adapter/CLJS/browser infrastructure and real Chromium convergence, extended through v2218–v2221 Biff recovery, late-interest and reconnect scenarios; general shell effects/served-generation correspondence remains partial.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 22 | Close pure adapter event/effect/continuity semantics for chosen canonical flow | O | 8 | substantial base |
| 23 | Enforce shell target, generation and last-effect permissions on real browser paths | O | 7 | partial |
| 24 | Close optimistic settlement, supersession, retry and continuity across swaps | O | 7 | partial |
| 25 | Bind the actual served artifact, HTMX/SSE configuration and browser observation | C | 6 | partial: stricter hosted browser/recovery gates |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 9 — Live publication and recovery

**v2473 evidence checkpoint (not a re-estimate):** See
[selected read authority and temporal correspondence](gesso-selected-read-authority-checkpoint.org)
for bounded v2465–v2472 authority, frame lifecycle, completed frontier and
valid-time evidence, the fresh four-namespace regression run and residual
cross-layer assumptions. This advances packets 28–29 and 31–32 without
qualifying their full closure. Return to priority 1: the original declared
operation, installed guarded XTDB submission and durable publication intent.

Existing evidence: Durable outbox/receipt/worker audits, real Chromium restart/reconnect tests (v2211–v2225), bounded source diagnostics, coalescing, pending puts and frame writes (v2226–v2229). v2231–v2257 adds active-consumer caps, HTTP capacity refusal, source-release recovery, bounded scheduled retries, concrete JDK listener and opt-in real Aleph HTTP/1 physical disconnect/Netty completion/healthy-peer recovery. The exact-head four-lane CI runs passed. This does **not** establish original mutation/publication completeness, authorized initial acquisition, whole application read permissions, physical HTTP/2, a universal load envelope or exact browser adoption for the same subject.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 26 | Prove commit-bound publication intent is captured for every selected mutation | O | 6 | substantial base |
| 27 | Complete outbox uncertainty/receipt reconciliation and supported lease-reclaim races | O | 4 | advanced partial: receipt, lease, worker, cold-host recovery evidence |
| 28 | Qualify Live source/interest, authorized SSE and resource-lifecycle boundaries | O | 2 | advanced partial: bounded consumers, route-owned cleanup and real Aleph channel-close observation |
| 29 | Exercise loss/reconnect/restart, backpressure and genuine multi-client adoption histories | O | 3 | advanced partial: live two-peer HTTP/1 and Chromium paths; not one full app adoption trace |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 10 — Application assembly and installed closure

Existing evidence: Extensive application preflight now includes selected original-catalog rechecking, Biff HTTP installation, final-handler physical liveness and a selected traffic fence. These do not independently inventory all deployed routes, writers, providers and browser generations.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 30 | Inventory independently required app operations, routes and protected capabilities | O | 8 | partial |
| 31 | Close actual installed Biff handler/route/executor/source adoption joins | O | 6 | advanced partial: selected installed original Biff HTTP and fence; whole application inventory open |
| 32 | Bind rendered affordances, generated browser assets and Live requirements to originals | C | 8 | partial |
| 33 | Audit all protected writers, initializers, providers and unchecked escape paths | C | 8 | open |
| 34 | Demonstrate complete positive/negative installed canonical application acceptance | Q | 11 | partial: selected real HTTP adversarial controls; whole canonical acceptance open |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 11 — Release integrity/compatibility

Existing evidence: Selected four-phase source-release diagnostics, catalog omission tests and physical Biff traffic-fence/retirement machinery exist. Production release authority, genuine rollback, directional old/new compatibility and complete release-record issuance remain open.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 35 | Implement exact selected release intent, four decisions and mandatory gate ledger | Q | 7 | partial: source-selected four-phase diagnostics; no release credential issued |
| 36 | Bind current source/build/issuer/cache invalidation and proof-evidence reuse | Q | 11 | partial: source-pinned selected issuer; complete build and proof reuse open |
| 37 | Implement physical install, activation, failed activation and checked rollback | Q | 10 | partial: selected fence activation and failed-stop refusal; genuine rollback open |
| 38 | Qualify directional old/new compatibility and active client/command generations | Q | 12 | early |
| 39 | Qualify continuation, asset retention, retirement and release completion record | Q | 10 | partial: selected continuation and release retirement; full completion record open |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 13 — Source-derived certification

**v2489 evidence checkpoint (not a re-estimate):** See
[Claim obligation reconciliation](claim-proof-obligation-ledger.org#v2489-reconciliation--selected-installed-multi-record-witness)
for the v2474–v2488 installed correspondence, multi-record contention,
guarded rejection, authenticated Live acquisition and qualification results.
The selected HTTP readiness gate passed 12 cases / 619 assertions; strict
Chromium remains blocked. This advances packets 14–15, 26, 28, 31–32,
42–43 and 45, without retiring any package. The selected witness is not
the same issued proof subject or actual HumanHelp Claim. The guarded loser
record needs an explicit abstract transition or a narrower abstraction;
next bind original semantics to the installed path rather than inflate
report verdicts or add more unrelated proving fixtures.

Existing evidence: Many conditional proof and source-derived reports; application assurance report explicitly marks full certification and physical writer/HTMX correspondence unestablished.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 40 | Close original source-derived operation/obligation/certification catalog | C | 8 | partial |
| 41 | Bind proof checker, premises and issuer to current specific installed subjects | C | 10 | partial |
| 42 | Build substantial framework-owned multi-record Claim-like proving application | C | 10 | open |
| 43 | Pass source→guard→XTDB→Live→browser positive/adversarial certification gate | C | 12 | open |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 14 — Mutation and negative coverage

Existing evidence: Large negative regression coverage in selected domains; independent mutation-corpus completeness and first-effect refusal not system-wide.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 44 | Freeze the generic per-boundary mutation corpus and valid control cases | C | 7 | partial |
| 45 | Verify negative cases fail before forbidden physical effects across boundaries | C | 7 | partial |
| 46 | Automate reproducible first-failure provenance and reject synthetic evidence inflation | C | 8 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 15 — Counterexamples and explainability

Existing evidence: Diagnostic/counterexample interfaces exist; current complete source repair and evidence requalification are not demonstrated.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 47 | Derive source-relative explanations from actual authoritative ledgers | C | 5 | partial |
| 48 | Bind model/checker counterexamples to original-source locations and evidence | C | 6 | partial |
| 49 | Enforce authorized source-level repair and dependent requalification | C | 6 | early |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 16 — Independent proof-kernel soundness

Existing evidence: 15 Ansatz pilot namespaces with passing CI; not equivalent to universally quantified independent S0/S1 theorem or production-checker soundness.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 50 | Obtain actual independently kernel-checked S0 rule-schema soundness theorem | F | 10 | research |
| 51 | Prove S1 arbitrary finite valid derivation with open premises, not samples | F | 12 | research |
| 52 | Define faithful formal syntax/normalization and reject unsupported proof gaps | F | 9 | research |
| 53 | Reproducibly import checked theorem and fail closed on forged/stale evidence | F | 8 | partial |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Stage 17 — Formal-to-production transfer

Existing evidence: Many bounded physical/semantic witness modules; separately justified production S2/S3/S4 transfer proof remains open.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 54 | Qualify S2 production parser, validator, normalizer and checker correspondence | F | 12 | research |
| 55 | Qualify S3 typed atom semantics and actual reader/use-site correspondence | F | 13 | research |
| 56 | Qualify S4 issuer, complete obligation inventory and generation binding | F | 12 | research |
| 57 | Transfer checked abstract safety to selected actual XTDB writer/host execution | F | 14 | research |
| 58 | Qualify selected browser/Live progression and source-to-release evidence assumptions | F | 14 | research |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

### Cross-stage — Cross-stage verification and packaging

Existing evidence: Two exact-v2319 GitHub Actions workflows, Typed Clojure and Ansatz, passed. The four exact-v2257 selected lanes are historical; there is no verified complete current combined JVM/CLJS/browser/XTDB/Aleph/formal/release/deployment certificate.

| # | Work package to close | Track | Estimated revisions | Status at v2319 |
|---:|---|:---:|---:|---|
| 59 | Add predeclared full-suite JVM/CLJS/browser/XTDB/restart coverage with clean exits | Q | 4 | partial: two exact-v2319 CI lanes; other selected suites not requalified at head |
| 60 | Run reproducible load/fault/security bounds and resource limits for selected profile | Q | 6 | early |
| 61 | Write runnable canonical example, supported boundaries and versioned integration docs | Q | 5 | partial |
| 62 | Stabilize dependency/toolchain versions, compatibility checks and release cut | Q | 5 | early |

**Definition of complete:** All selected profile gates represented by these packets have current applicable evidence; negative tests demonstrate refusal at the enforcing boundary; residual assumptions are explicitly qualified, rather than promoted to proven.

## Forecasting restrictions

1. One revision here means a tested, coherent commit, **not** a guaranteed fixed unit of acceptance work. Historical v2166–v2209: 43 revisions, 34 changed files, 4,629 added source/test lines. v2210–v2229: 20 commits including one planning-only commit; 22 changed files and 3,996 added lines (including planning). v2230–v2257: **31 commits**, of which v2230 was planning-only, across **25 changed files, 6,128 added / 71 deleted lines**. v2258–v2319: **62 commits**, including one planning-only, across **24 changed files, 8,351 added / 128 deleted lines**. Some earlier commits reuse a `v2252` or `v2256` label. No R5.1 release or independent formal-completion claim follows from raw code/commit volume.
2. These 62 packets are an expert decomposition, *not* the original requirement denominator. R5.1 explicitly forbids replacing required original obligations with a generated closed subset.
3. The practical operational release under a narrower predeclared conditional assurance profile may be achieved substantially earlier than the full reusable formal-completion profile. The totals should not be mistaken for the schedule of a critical path; parallel development is possible.
4. Research uncertainty is not Gaussian and is not a strict upper bound. Especially S2/S3/S4 and general physical refinement could demand a changed technical approach. If a theorem is impossible under the selected implementation assumptions, it is not an additional fixed number of commits.
5. A generic framework-owned multi-record proving case does not establish the original HumanHelp Claim milestone. Keep that a separate open milestone until HumanHelp is actually qualified.
6. To make convergence measurable: for each packet record its original gate ID, first enforcement point, positive/negative test references, independently required scope/denominator, current evidence status, and a closure decision. Only then can revision forecasts be recalibrated by observed completed packets.

## Explicit accounting for R5.1 cross-stage Gates A–P

These gates are *included inside* the stage packets above; they are not 16 extra cost rows. The following maps each gate to its principal charged stages. The mapping is a planning hypothesis, not a proof the gate is discharged.

| Gate | Normative question in brief | Charged to stages |
|---|---|---|
| A | No silent semantic downgrade | 2, 3, 5, 13 |
| B | One connected semantic subject | 1, 5, 7, 10, 13 |
| C | Single original source owner | 1, 10, 13 |
| D | Trusted enforcement owns authority | 4, 5, 6, 8 |
| E | Exact artifact and implementation binding | 8, 10, 11, 17 |
| F | Dynamic premises remain live/dynamic | 2, 5, 6 |
| G | Actual physical integration required | 6, 8, 9, 10 |
| H | Contradictions rejected at first knowable boundary | 9, 10, 11, 14 |
| I | Representation never grants admission | 3, 10, 13 |
| J | Required capability set independent of discovered closure | 1, 10, 13 |
| K | Incorporation, delivery, knowledge are distinct | 5, 8, 9 |
| L | Recovery preserves scope and adoption permission | 8, 9, 11 |
| M | Evidence retains scope through composition | 3, 13, 16, 17 |
| N | Policy visibility has an honest inspection boundary | 10, 15 |
| O | Formal assumptions imply physical production obligations | 6, 16, 17 |
| P | Intent review and repair retain evidence trust | 11, 14, 15 |

## Incremental planning profiles

| Profile | Work tracks counted | Undiscounted remaining units from v2319 | Limitation |
|---|---|---:|---|
| Qualified framework-owned single-node operational/release profile | O + Q | **202** | Declares accepted bounded assumptions; not the original HumanHelp operational milestone |
| Same profile with reusable compositional certification | O + Q + C | **348** | A framework-owned Claim-like witness cannot fulfill R5.1's real HumanHelp Claim pilot |
| Same plus selected independent S0–S4 formal frontier | O + Q + C + F | **452** | Source-to-production universal proof beyond a declared supported subset may remain open |

These are cumulative *effort budgets*, not serial implementation waves; results can be reused and tracks may be developed concurrently. Stage 11's rolling compatibility applies to old/new live browser or host generations even in a one-node deployment; general multi-node routing remains out of scope.

## Specific possible re-estimation blockers

- **Source completeness:** If arbitrary application-provided handlers/direct writers are in scope, there is no sound inference from a declared catalog to the absence of undiscovered bypass paths. A narrower admitted/checked application profile or real installation inventory is essential.
- **Physical refinement:** A bounded real XTDB test cannot by itself establish universal implementation refinement; closure may depend on a qualified trusted serialization/transaction premise or a new independently verified gateway.
- **Formal correspondence:** Ansatz pilots and Typed Clojure gates cannot replace an independent S0/S1 theorem and a justified production S2/S3/S4 translation; a formalization or extraction design may take an unpredictable number of iterations.
- **Liveness:** Browser eventual convergence requires explicit scheduler, network, retention and availability premises. No number of tests proves unconditional delivery under arbitrary permanent failure.
- **Actual HumanHelp acceptance:** Excluded from this estimate; a framework-owned demonstration cannot legitimately change its evidence status.

## Planning revision history

| Publication | Source baseline | Open packages | Undiscounted additive units | Decision |
|---|---|---:|---:|---|
| v2210 | v2209 | 62 | 483 | Initial single-node closure estimate |
| v2230 | v2229 | 62 | 470 | Revised selected Stage 4/8/9 and cross-test costs after real outbox/Live convergence work; none fully closed |
| v2258 | v2257 | 62 | 464 | Real source/SSE capacity and HTTP/1 listener-disconnect/reconciliation evidence reduced #09/#28/#29/#59 costs; none fully closed |
| v2320 | v2319 | 62 | 452 | Selected release diagnostics, installed Biff traffic fence and original-host concurrency regressions reduced seven packet costs; no gate fully closed |
| v2321 | v2319 | 62 | 452 | Corrected forecast methodology: 452 undiscounted units versus conditional ≈380 numbered revisions at 15% higher per-revision delivery; no package closed |

## Revision-number projection and calibration

The itemized **undiscounted** 452-unit budget from v2319
would arithmetically point to v2771 (v2319 + 452), but this is
an **old-workflow-equivalent effort estimate**, not a forecast of
how many current-style atomic Git commits are needed.

The comparable revised-workflow estimate is 452 × 0.85 ≈ **384
additional commits**, or **about 380** (illustrative v2703 using
the unrounded number). It is conditional on proving actual
per-revision acceptance throughput, not merely on larger commits.
The earlier v2290 estimate was 375 remaining (illustrative v2665)
using the same provisional discount. Thus no unexplained
375-to-452 jump should be inferred.

The working planning range is **300–550** with the throughput
assumption; the broader stress range is **300–800+**, and
independent theorem/production transfer might exceed it.
Earlier *undiscounted* arithmetic centers were v2209 + 483 = v2692,
v2229 + 470 = v2699, and v2257 + 464 = v2721.

At the next owner-requested review, identify closed original gates
and accepted installed-source-to-production evidence, not simply
nearby module growth. If another development interval creates
substantial tested work but retires no packet, reconsider packet
granularity and estimate calibration rather than mechanically
subtracting commits or calling a partial predicate a certificate.
