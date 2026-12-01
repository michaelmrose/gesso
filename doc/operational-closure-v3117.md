# Operational qualification checkpoint — v3117

This is the first roadmap review of the original Profile O after the
v3106–v3116 implementation tranche. It records a **blocked**, not a qualified,
Operational disposition. It is not a release gate, admission credential or
certificate. The v3068 scope amendment and the original Profile O remain
unchanged. See [v3085 closure review](operational-closure-v3085.md) for the
original crosswalk and [the obligation ledger](claim-proof-obligation-ledger.org)
for the exact selected observations and limits of the intervening revisions.

## Reviewed subject and execution boundary

- Reviewed GitHub parent: `ae27a927056814f79c9291c867ca14ebf0fe8aa9` (v3116),
  tree `b8530b80dce4636473f998ee34be74c3eb096291`. The supplied source archive
  and subsequent indexed revisions reconstruct that tree exactly. The local
  diagnostic checkout has a reconstructed commit, not the remote commit ID.
- OpenJDK 25.0.2, Clojure 1.12.5, CLJS 1.12.145, Node 22.16.0; Pacific TZ;
  ordinary relocated offline dev/test classpath, 270 entries. The classpath is
  not an exact tools.deps alias resolution. The earlier clean-checkout stale
  input refusal and fresh Claim build belong to v3116.
- Original strict denominator: 11 jobs, 21 controls, five required lanes.
  Supplemental denominator: six mandatory jobs, separately selected.
  Twelve framework capability groups are not 12 executable jobs; their
  crosswalk is `gesso.assurance.operational-acceptance-jobs/describe!`.
- Direct job diagnostics are not a collected assurance run. No Shard/Ygg
  supervisor, correlated worker exits and control-marker collection,
  exact independent remote-revision checkout pair, or protected-store admission
  is established by this checkpoint. Do not create substitute receipts.
  No direct diagnostic fills an original strict control in the absence of its
  qualifying run and comparison. No synthetic browser report counts.

## Direct execution inventory

| Job | Direct disposition | Tests / assertions | Boundary or limitation |
|---|---|---:|---|
| `claim-job/requirements` | Passed, exit 0 | 3 / 50 | Zero failures/errors |
| `claim-job/subject-admission` | Passed, exit 0 | 2 / 57 | Zero failures/errors |
| `claim-job/physical` | Passed, exit 0 | 3 / 1224 | Zero failures/errors |
| `claim-job/commands` | Passed, exit 0 | 7 / 1169 | Zero failures/errors |
| `claim-job/conflicting-replay` | Failed, exit 1 | 5 / 942 | 12 failures, zero errors; envelope composition |
| `claim-job/static` | Not run | — | Typed Clojure checker dependencies absent |
| `claim-job/bounded` | Not run | — | Recife/TLC dependencies absent |
| `claim-job/aleph` | Not run | — | Aleph integration dependencies absent |
| `claim-job/browser-matrix` | Blocked, exit 1 | 1 / 118 | Navigation blocked: ERR_BLOCKED_BY_ADMINISTRATOR |
| `claim-job/browser-framework` | Not run | — | Normal framework task requires unavailable Clojure CLI |
| `claim-job/startup` | Passed, exit 0 | 1 / 136 | Zero failures/errors |
| `operational-job/claim-orders` | Passed, exit 0 | 2 / 522 | Zero failures/errors |
| `operational-job/claim-acquisition` | Passed, exit 0 | 1 / 420 | Zero failures/errors |
| `operational-job/reservation-installed` | Passed, exit 0 | 1 / 142 | Zero failures/errors |
| `operational-job/claim-recovery` | Passed, exit 0 | 2 / 984 | Zero failures/errors |
| `operational-job/portable-rules` | Passed, exit 0 | 28 / 1338 JVM; 26 / 1081 Node | Zero failures/errors |
| `operational-job/claim-browser` | Blocked, exit 1 | 1 / 118 | Navigation blocked: ERR_BLOCKED_BY_ADMINISTRATOR |

Direct diagnostics: **10 passed, 1 failed, 2 blocked, 4 not run**, of 17 original IDs. These are process-level observations, not correlated supervisor job dispositions. The original control denominator is unchanged.

The two original artifact-consuming jobs used the v3116 fresh Claim artifact and adjacent reverified receipt (SHA-256 `f98f7b78d2bfc4b62724c53e9d0cf97948d434ce02655495b1cf308768a9b947`). The supplemental browser entry point performed its own fresh build and input checks before the matrix; subsequent histories are not credited when that matrix fails. The portable job independently compiled and executed the 1,012-case corpus. All direct commands used the same reconstructed checkout; clean status and exact tree were checked before and after. Up to two simultaneous direct Java invocations were used, not Shard workers.

For replay, run the selected namespace through `clojure.main -m cognitect.test-runner -n NAMESPACE`, or its original main entry with the arguments from `claim-profile-jobs/jobs` and `operational-acceptance-jobs/describe!` (absolute recorded artifact path for the original artifact-consuming mains). Use the supplied Java 25 with `-Xmx1500m -Xss2m --add-opens=java.base/java.nio=ALL-UNNAMED --enable-native-access=ALL-UNNAMED -Dio.netty.tryReflectionSetAccessible=true -Dio.netty.noUnsafe=false` and the relocated ordinary 270-entry classpath. This is intentionally not the official alias or managed command. Raw outputs remain in the local diagnostic work directory; the SHA-256 values below identify those exact logs, not authenticated evidence.

### Direct log identities

- `claim-job/requirements`: `8bea9ded48b61c02f8cc43f3638f79e10c1aaab2de97cb2916bb646a6a353c3d`
- `claim-job/subject-admission`: `26b8bc193dad35ff8c1a0a8983bca0f5c571244842c4d9bbb393543f50f4ba2e`
- `claim-job/physical`: `c7800041656768f70295ca8c94005426bd563a235a7b425afc1fdbfdac4c9800`
- `claim-job/commands`: `4ef112a4b0ffd0b1d532eb90fccb91572f3517efa913f059781e3f771737f062`
- `claim-job/conflicting-replay`: `258b8ee307ffb14f7ac7d50a239f5bac106a3fa414adbfab87505abf924c3c75`
- `claim-job/browser-matrix`: `ea842767a397ab2bf375628d98ab83552f5daf636683660468a6c91533c7a1f2`
- `claim-job/startup`: `b5382f4744760732a455d470f7591c1b37654d94791e0ec074380193bd727f0a`
- `operational-job/claim-orders`: `89b1cea1a3870f14441b1ff2c65b66f7577c0bd9949b5cfde53aaa63518e8d3c`
- `operational-job/claim-acquisition`: `ec85c60a207ca91c99a4eea92b05ff838930c1cb8e1f15c71fcdf10ca7e92d99`
- `operational-job/reservation-installed`: `a6b4de73bb1f028e7ca7f213aaed6a40694f499330a6423c4d782119994e324c`
- `operational-job/claim-recovery`: `4c93b3066ddc7d1d63910b60ac70cd0f0f667e602a253d26ea36e7899385953c`
- `operational-job/portable-rules`: `456e521dcdc7e8e404e9b6666eae2234e790d6e5df11f398fa2bb3e5387e79ba`
- `operational-job/claim-browser`: `2653a956623fc51ce153a5eba86ca92ea6a711e9db3b06e97316fed8f54f0d35`

## Review of all 12 original capability groups

Rows below use the source-owned inventory in
`gesso.assurance.operational-inventory/describe!`, including its limits and
selected job crosswalk. None is closed by matching a job description or
passing a direct process. The remaining owner is the source boundary, not a
claim that a single namespace can discharge every associated obligation.

| Capability | Concrete progress in this tranche | First remaining requirement / owner |
|---|---|---|
| Rules | Actual portable JVM/Node corpus; selected typed source controls remain separately required | Complete supported rule/wire vocabulary and selected static/model qualification; `gesso.assurance.rule` and portable/checker lanes |
| Construction | Original Claim admission, competing orders, installed Reservation transfer | Independent supported operation/route/role/knowledge dependency inventory; `gesso.live.application-preflight` |
| Authority | Selected authorized command, authenticated reader refusal, conflicting binding and revoked disclosure controls | Enforce exclusion of raw provider and extra protected writes or qualify the precise trusted deployment premise; `gesso.live.outbox.writer-policy` and host capability boundary |
| Commit/recovery | Response loss, retained original/copy restart, conflict/revocation and store/run observation contracts | Resolve failed physical-envelope composition, then qualify browser recovery and complete provider failure histories; `gesso.assurance.reference-physical-envelope-argument` and `gesso.live.outbox.http-recovery` |
| Browser | Matrix, held/settled reload, unresolved recovery, repeated Refresh, obsolete target and Reservation observers implemented | Permitted real Chromium execution with matching fresh assets; `gesso.live.browser.choreo`, adapter/HTMX bridge and browser job |
| Live | Matched receipts, interest retirement, authorized headerless reacquisition | Complete mutation-to-intent/interest inventory and actual DOM adoption; `gesso.live.outbox.acquisition` |
| Host | Installed fixture writer and lifecycle observations, historical fenced startup probes | Failed activation, traffic fence, cleanup and stop-retry on supported owner; `gesso.live.outbox.host` |
| Acceptance | Selected Claim and Reservation installed HTTP/XTDB paths and physical-browser acceptance requirements | Actual canonical representative browser behavior and adverse cases; `gesso.assurance.example.reservation-assembly` and Claim/Reservation installed observers |
| Release | Earlier five selected release gate observers; no new release authority | Enforcing current release decision, compatible generations, rollback and retirement; `gesso.assurance.release.decision` |
| Execution | Frozen strict/supplemental inventory, existing standalone collection contracts | Real managed Ygg/Shard selected workflow and correlated disposition of every job; `gesso.assurance.example.claim-profile-run` plus actual Ygg/Shard supported interface |
| Envelope | Earlier bounded/fault observations and selected cleanup | Predeclared supported load, fault/security and resource bounds, including denial and recovery; `gesso.live.outbox.delivery` and deployment owner |
| Build | Actual input/toolchain receipt and stale-build negative control in v3116 | Exact aliases/dependencies, full native launcher/runtime identity and reproducible release inputs; `gesso.live.browser.build` and `gesso.assurance.operational-build-inputs` |

The v3056 disposable installed-host witnesses remain material: raw XTDB,
alternate JDBC and pinned Biff execute/submit paths changed protected rows
without mediated writer observation. Detection is not prevention. A selected
positive host test does not establish that those capabilities are absent from
the supported deployment. This is an independent enforcement blocker even if
the browser and execution lanes subsequently pass.

## Decision and schedule

**Profile O: blocked.** The first newly observed failed strict job in this
checkpoint is `:claim-job/conflicting-replay`. Its
`assembled-stale-claim-invocation-boundary` test returns `:not-established`
with reason `:unqualified-physical-envelope-composition`, rather than
`:conditional-physical-source-envelope-recovery`. Twelve assertions fail,
including dependent effects comparisons; this is one failed composition
boundary, not twelve independent missing features. Owner:
`gesso.assurance.reference-physical-envelope-argument/compare-recovery!`
and the installed fixture in `reference_mapped_host_recovery_test.clj`.
The conjunction in `compare-recovery*` covers issued and retained recovery,
replay status, transaction IDs/commitments, and provider snapshot time.
The specific failing conjunct has not yet been isolated. Prioritize
reproduction and correction (without weakening the guard), then rerun the
original command-transport namespace. Do not infer a bad business mutation
from an unqualified evidence composition.

The first workflow dependency remains `operational/execution`: the Ygg/Shard
owner must expose and exercise a supported managed interface for the frozen
Gesso inventory, with source/preflight/worker identity and supervisor
dispositions. Browser access, protected-store enforcement and exact opt-in
toolchains remain independent blockers. The first failing physical browser
observation is initial navigation (`:page-ready "helper-1"`); no later DOM
effect was observed there.

The v3117 provisional completion forecast is not achieved. Preserve the
v3118–v3130 managed execution, enforcement, release and whole-project work,
then make the v3131–v3135 Operational completion decision. Those slots are
planning allocations, not a qualification ETA. Reassess after real managed
execution and an enforcing protected-store/release boundary; if they or the
browser stay blocked, defer C rather than redefine O. No portfolio or genuine
HumanHelp requirement is added to O. All 32 O+Q historical packets and 39
CLM-R2 general conditions remain open. No closure credit.
