# Release-suite checkpoint v3251 — STOPPED

Subject: v3250 `ab335df793a13876acb695efdf921141bc0cdd65`, tree
`283b9e369307d2b2ba412a482374075da32678c9`. The reconstructed index
matches that tree and the tracked working files match the index. Local
HEAD is still v3248, so do not treat this as a clean native checkout.

The complete project inventory (`bb script/gesso_test.clj
inventory:prepared all`) enumerates 602 JVM jobs and six standalone
gates, total 608; formal inventory 16 namespaces. Both inventory commands
exit 0. The separate reviewed floor is 11 strict plus seven supplemental
jobs, 21 controls, 12 capabilities and five selected release gates.
No managed 18-job execution or receipt collection occurred on this
subject. Do not add direct results to old 14/17 or 15/18 observations.

## Exact-subject independent CI

GitHub Actions push run [47038393037](https://github.com/michaelmrose/gesso/actions/runs/47038393037),
job 144020278345, exact v3250, Java 21, full Ansatz regression: 16 pilots
and seven adjacent namespaces, 281 tests / 12074 assertions, four failures
and 34 errors, exit 1. This is a completed failure, not missing evidence.
The first reported error is `source-order-and-symmetric-equality-stay-source-bound`
in `gesso.assurance.ansatz-finite-enum-partition-pilot`, at the source
attestation in `ansatz_observation_gate_pilot.clj:61`.

- Four errors: `:unreviewed-rule-evaluator-source`, original
  `gesso/assurance/rule_eval.clj`, expected digest
  `09b99cc8d3866c928ca48f841e12666fb4772a0bcb51e6f8b9360e858feb87a9`,
  observed `253615e44b5d97542582f27cbcdb2c85c6e8fe37bc3b22bed6bf99279b81a83e`,
  17 parsed forms versus the reviewed 14. Four failed enum mutation
  assertions also encountered that refusal before their intended boundary.
- Thirty errors: `:unreviewed-interpreter-source`, changed `valid-bindings!`
  and `observe-transition!`, accepted-form vector empty. The current
  `observation-envelope` helper owns the conjunction instead of the
  formerly inline `:matches?` expression.

History identifies v3144 (`96a44093`, bind abstract observations to
witnesses) and v3162 (`0e6c3699`, validate original production rule results)
as relevant changes to `proof/transition.clj` and `rule_eval.clj`.
The pilot's last source-attestation edit was v1739. Its acceptance
mutation still targets the obsolete inline expression. The next repair
must audit the actual helper and evaluator dependency path, version the
reviewed policy, check every consumer and ensure mutations actually change
the target. Do not turn a stale attestation into a success by just copying
new digests. No evidence here establishes a false mathematical theorem.

Typed Clojure push run [47038393072](https://github.com/michaelmrose/gesso/actions/runs/47038393072),
job 144020350084, exact v3250, Java 21: the full opt-in Typed Clojure gate
(step 6) and adjacent machine/identity/integrity JVM step (7) completed
successfully. The workflow remains in progress at the observation cut;
no overall success or subsequent physical/Node results are claimed.

## Local diagnostic execution

Java 25.0.2, Pacific TZ. The ordinary relocated :dev:test classpath is
from the supplied archive; the combined 425-entry classpath uses real
artifacts from both supplied bundles, preferring ordinary dependencies
except analyzer/cache/memoize/ASM and adding the new-only artifacts.
The latter is not exact per-alias tools.deps resolution (the expanded
bundle included :build). No mock providers or proof engines.

Local selection fixed before launching its processes: original project
integrity and prepared inventories; direct fixed nine-namespace quick
selection, actual Chromium preflight, all 16 formal inventory namespaces
and the real Aleph qualification main. Two concurrent JVMs maximum,
1200 MiB heap each; 120-second quick/browser and 150-second formal/Aleph
process ceilings, 10 seconds for each inventory/integrity command.
No complete local project execution was attempted.

| Local observation | Result | Process exit |
|---|---|---:|
| Original integrity entry | Fish missing, no official gate pass | 1 |
| Fixed quick selection (ordinary) | 222 tests / 1658 assertions, no failures/errors; 26.81 s | 0 |
| Chromium preflight (ordinary) | `:managed-navigation-block`, `ERR_BLOCKED_BY_ADMINISTRATOR` | 1 |
| Real Aleph main (merged) | 10/179 and 2/41, no failures/errors; 101.99 s | 0 |
| All formal inventory namespaces (merged) | 150.36 s, reached operation-family correspondence; incomplete summary | 124 |

The two completed passing local test executions comprise 234 tests and
1878 assertions. A timeout is not a proved model failure or a pass.
The actual browser observer refused loopback navigation; no browser
convergence, session or DOM adoption result. Fresh advanced/Node/theme
builds, full project, native managed execution and exact local opt-in
bases remain unqualified. Do not silently weaken any requirement.

Reproduction: run `bb script/gesso_test.clj integrity` and
`inventory:prepared all` / `inventory:prepared formal`. For the direct
JVM diagnostics use the existing `quick-test-namespace-names` and the
formal inventory's `:unit :name` values as `-n` arguments to
`clojure.main -m cognitect.test-runner`; invoke
`gesso.live.outbox.browser-gate --preflight` and
`gesso.live.outbox.http-aleph-qualification-main` as main namespaces.
Use Java 25, `-Xmx1200m -Xss2m`, the current :test JVM options and the
respective relocated bases. Use GNU timeout and record actual exits.
Local log and declaration SHA-256 (identities, not authentication):

| Item | Digest |
|---|---|
| Predeclared local selection | a59a7d4f4303dc43770b8bbc9b240b857064ced3cd7ef02f88fa67fbc445769a |
| Prepared inventory | eebdd6cb2b1807d2dcc9fe10bff0b83636123aa1e2ca18bc19aaeb6807155fff |
| Formal inventory | 785fd619ca5955d62e808c76f88f9744dcf109e246b8984b37041278b51eb1bb |
| Quick log | 79600290c4e0d73abee87a9a58de9b1d9e1d4ed8fa533c85bd8c143e18a5c23e |
| Browser preflight log | 5d2f02bdae49cf694b2dd42dedab8b23bd7a26c24577ae5cbe3eaeb8debf00b0 |
| Integrity log | 026ac4ff3385131ecdf4c0385bbf76055eeb42ad92ef9963739078013591b3ad |
| Aleph log | a14348f4a750ac84d93f3116b7f72110fcaa47c5b12295c3c810f8067514eb1b |
| Formal timeout log | 9315a2b532541718898f9d6b52b6620a4e8437b5045d982573217c23d555ae3d |

## Decision

STOPPED: no release, installation, activation or completion authority.
32 O+Q packets, five writer-isolation premises and 39 general CLM-R2
conditions remain open. This revision is a qualification record, not a
repair or a discharge. v3252 must retain and repair the actual first
Ansatz source-attestation counterexample at its owning boundary.
