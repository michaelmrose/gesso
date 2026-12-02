# Operational source and construction crosswalk — v3173

Reviewed and executed against v3172 `267908224a381472bb32f9b285a1d40902fb0fb9`,
tree `81e9e195ab1d0e0de852d8f7d967136c475e2ebb`. This revision changes
only documentation. It extends the v3171 source-ownership review and
v3172 selected 52-entry source inventory; it does not add a new release
gate or enlarge Profile O. The original packet definitions and selected
qualification denominators remain unchanged.

## Public source contexts and enforcement crosswalk

Names below are relative to `gesso.assurance`, `gesso.live`, or
`gesso.model` as indicated. The listed tests are existing positive and
adverse cases reviewed at their actual entry points, not newly required
jobs. A checked source-relative construction cannot discover an omitted
business policy or unregistered writer by itself.

| Required context | Public boundary | Existing positive/adverse witnesses and limit |
|---|---|---|
| Structural source identities | assurance `subject/describe-subject`, `dependency/check-graph!`, `require-current-graph!` | subject-test checks canonical integer/map/set equivalence and vector order; rejects malformed keys, collisions and executable values. dependency-test checks a rooted DAG and rejects missing/misbound edges, cycles, stale snapshots and forged handles. Descriptive identities are not credentials. |
| Typed predicate | assurance `rule/check-rule!`, `rule-type/check-rule-type!`, `rule-normalize/normalize-rule!`, `rule-eval/evaluate-rule!` | rule-test covers all 14 operators, arity and exact readers. rule-type-test and rule-eval-test cover named domains, presence, nil, false, ordered guards and invalid bindings. rule-use-sites-test retains operand paths. This is a bounded closed language, not arbitrary Clojure. |
| Initial condition, named invariant, operation guard, replacement and frame | assurance `transition/build-guarded-replacement!`, `proof.operation-set/check-operation-set!`, `rule-use-sites/describe-operation-set!` | transition-test and proof.operation-set-test require declared fields, nominal types, exact operation IDs and original obligations; missing/extra operations, incompatible replacements and malformed frames refuse. The selected Claim/Reservation floor independently requires their original rules and state domains. |
| Portable rule and wire contexts | assurance `proof.jvm-cljs-semantics/typed-probe!` and the legacy pretyped probe, `operational-portable-rules/compare!` | proof.jvm-cljs-semantics-test and the original operational-portable-rule-job. Keep the typed entry separate from the legacy pretyped cases; the 1012-case combined corpus includes both. See the fresh two-host observation below. |
| Opaque input/output | assurance `opaque/describe-contract`, `validate-input!`, `validate-result!` | opaque-test checks closed original contracts, explicit effects/termination policies and binding observations; false predicates and substituted reports refuse. Callback correctness and isolation remain explicit open duties. |
| Source-to-command and projected roles | live `application-authoring/prepare-backbone!`, `browser.entrypoint/compile-browser-assembly!`, `optimistic.preflight/require-operation-assembly!` | optimistic.preflight-test checks projection, trusted authority plan, role and route transport; rejects a missing server operation or foreign plan. The browser entrypoint and shared-authoring tests also exist (not rerun here). Generic authoring requires the supplied original operation IDs, plans, routes and options to agree. The selected example floors supply the independently required IDs. |
| Command-to-executor | live `optimistic.route-preflight/require-route-assembly!`, `optimistic.execution-preflight/require-execution-assembly!` | route-preflight-test covers missing/incompatible routes and duplicate endpoints; execution-preflight-test covers actual server capability, explicit nil settlement, missing versus empty publications and rejects substituted operation identity. No claim of business authorization or installed handler adoption. |
| Live reader and invalidation join | live `model/compile-live-app`, `acquisition-preflight/require-acquisition-realization!`, `require-acquisition-assembly!`, `operation-acquisition-preflight/require-operation-acquisition-assembly!` | acquisition-preflight-test checks both reader routes, graph-derived fragments and rejects missing realizations, wrong role/method and cross-app reuse. operation-acquisition-preflight-test checks topic impact and explicit empty publication; missing declaration or tampered upstream product refuses. No completeness of real mutation sources follows. |
| Application and rendered requests | live `application-authoring/require-authored-application!`, `application-preflight/require-application-assembly!`, `require-rendered-surface!`, `checked-rendered-response!`, `wrap-application-handler` | application-preflight.semantic-route-test and rendered-surface-test preserve physical request method/path/operation and reject anonymous requests to semantic routes, wrong plans and missing/mismatched managed targets. Supplied samples do not establish full rendered-surface enumeration or installed listener identity. |
| Protected source-to-effect | model `certified-plan/check-candidate!`, `inductive-plan/build-inductive-mapped-admission!`, `check-mapped-prestate!`, `check-mapped-poststate!`; live `application-preflight/start-biff-application!` | Existing certified-plan, mapped-projection, transition-conformance and installed-host tests; not rerun here. Applicable protected writes, actual trusted principal acquisition and installed adoption are packet 10/14/15/31 duties, not new proof families for O. |

## Portable case crosswalk (packets 03 and 05)

The explicit typed-admission cases in `proof.jvm-cljs-semantics-test`
are also independently named by `operational-portable-rules/required-typed-ids`.
The guarded, presence, or and implies groups retain missing, nil, false,
true and integer boundary distinctions as applicable. The enum cases retain
nominal identity and reject incompatible order/domain/equality. The
unguarded, guard-order, nullable-order and hidden-branch cases reject
invalid static source even when runtime short-circuiting could hide it.
Mixed equality/membership, unused/undeclared reader, unsupported operator,
wrong binding, unsafe integer and nonportable collection/value cases retain
explicit negative expectations. The legacy corpus additionally spans Boolean
truth tables, exact safe-integer comparisons, optional reads, enum/string/
keyword equality, membership and malformed/bounded inputs. JVM mathematical
integers outside the JavaScript safe range are not promised portable.

Fresh direct execution of the original portable job completed normally;
its compiler-input checks observed unchanged inputs, matched generated
artifacts, and compared the byte-identical corpus outputs. No supervisor
context was supplied, so there is no correlated managed-job receipt. The
observed classpath is not an exact tools.deps alias resolution, and this
finite corpus is not proof of all possible bindings or implementation soundness.

## Fresh execution record

OpenJDK 25.0.2+-void-r1, Node v22.16.0, Pacific TZ. Relocated ordinary
dev/test classpath plus integration source, direct JVM invocation. All 3264
indexed parent paths were checked before and after the runs; only the local
historical ledger differs, with its exact remote blob identity retained in
the index. No executable source or test file changed. All three commands
exited 0.

| Run | Tests | Assertions | Failures/errors |
|---|---:|---:|---:|
| Source semantics | 255 | 7116 | 0/0 |
| Construction preflight | 143 | 838 | 0/0 |
| Portable job JVM | 28 | 1338 | 0/0 |
| Portable job Node | 26 | 1081 | 0/0 |

Source run: assurance subject-test, dependency-test, rule-test,
rule-type-test, rule-eval-test, rule-normalize-test, transition-test,
opaque-test, proof.operation-set-test and rule-use-sites-test.
Construction run: live optimistic.preflight-test, optimistic.route-preflight-test,
optimistic.execution-preflight-test, acquisition-preflight-test,
operation-acquisition-preflight-test, application-preflight.semantic-route-test
and application-preflight.rendered-surface-test.
Both used `clojure.main -m cognitect.test-runner` with explicit `-n`
namespace selectors. Portable: `clojure.main -m gesso.assurance.operational-portable-rule-job`.

Exact local log SHA-256 identities (not authenticated receipts):

- Source: `9bb7ae0752e128687b90347ad44090ceea26ec4a6527b112bd3a2dfd96b9943f`
- Construction: `692ef0feac7d2837c008e7cec7ad949500f0c247c09e5df95c847be936792a27`
- Portable: `456e521dcdc7e8e404e9b6666eae2234e790d6e5df11f398fa2bb3e5387e79ba`

## Closure disposition and next priority

The source and construction floor has fresh passing diagnostics across the
listed generic entry points, and the portable job has a fresh completed
positive result on this executable subject. The 52-entry selected inventory
and its original-source omissions remain covered by the v3172 regression.
Packet 01's public-boundary crosswalk is now explicit; a complete supported
product inventory and current applicable enforcing-boundary evidence are
not established by this review. Packets 03/05 have a stronger direct execution
record, not a managed qualification. Packet 11 remains dependent on original
required public operations and actual adoption; 19/30 remain dependent on
knowledge/role and independently required capability coverage.

Do not spend successive revisions creating further descriptive identity
checkers merely to restate these existing obligations. Next exercise the
existing original construction and installed acceptance jobs, and reconcile
remaining source/preflight applicability against their actual observations.
Prioritize managed execution, writer exclusion, real browser execution and
enforcing release as independent Operational blockers. No additional C
portfolio or universal S0–S4 proof requirements are added. All 32 historical
O+Q packets and 39 general CLM-R2 conditions remain open; no new premise,
certificate, full-suite result or release permission is issued.
