# Single-node qualification handoff — v3061

Original v2901–v3000 roadmap, final objective v3000. Evidence reviewed
through v3060 (`337cd6552e0ad2ad4d52f069df6f8b0e28f5dff2`), indexed
parent tree `b3866ad0afc8daad1c5e71dbe6eb044120de7450`. This revision
publishes a runnable handoff, not a release or a new completion estimate.
The 100 planned objectives have been addressed; outstanding qualification
work is not completed. See the v3060 reconciliation in the
[obligation ledger](claim-proof-obligation-ledger.org) for the original
39 CLM-R2 conditions and all 32 historical Operational packets.

## Reproduce the two installed examples

Use a clean `typed-clojure` checkout, JDK 25.0.2, and the pinned dependencies
in `deps.edn`. From the root, with Clojure CLI:

```sh
clojure -M:dev:test -n gesso.assurance.example.claim-release-qualification-test
clojure -M:dev:test -n gesso.assurance.example.reservation-installed-test
```

The first exercises the real paired Claim startup and guarded HTTP/XTDB
operation with a recorded fixture artifact, and classifies the selected
four release decisions. The second changes a named integer business
invariant to an invalid string comparison, refuses preparation before
executor entry, restores the rule and exercises installed Reserve/Release,
wrong-state refusal and reader-only refusal. Both use trusted fixture
access callbacks, not production authentication. Neither invocation is a
fresh browser compilation or observes a Chromium DOM.

Fresh v3061 direct JVM executions of those exact namespaces using the
ordinary offline dev/test basis and supplied JDK 25.0.2, Pacific TZ:
Claim release 1 test / 23 outer assertions; Reservation 1 / 61. Both
exit 0, zero failures/errors. Claim nested fixture counters are checked
separately by the test and not added to the reported outer total.

For actual compiler and served-byte qualification, build a fresh artifact
and retain the adjacent receipt:

```sh
clojure -M:dev:outbox-browser -e '(require (quote [gesso.assurance.example.claim-boot :as boot])) (boot/build-browser! "/tmp/claim.js")'
clojure -M:outbox-browser -m gesso.assurance.example.claim-qualification /tmp/claim.js
```

See [Claim startup](claim-example-startup.md) and
[Reservation authoring](reservation-authoring.md) for the public
construction inputs. v3057 qualified a fresh advanced Claim artifact and
paired HTTP startup (1/136); these compiler commands were not rerun in
v3061. Use a new path if an older artifact or receipt exists.

## Passing and stopped cases

These are the five-gate historical diagnostic dispositions of the actual
paired fixture, re-exercised by the v3061 Claim release test:

| Case | Candidate | Installation | Activation | Completion |
|---|---|---|---|---|
| Valid | checks-passed-only | checks-passed-only | checks-passed-only | checks-passed-only |
| Wrong initializer/source | checks-passed-only | blocked | not-examined | not-examined |
| Changed artifact bytes | blocked (stale gate) | not-examined | not-examined | not-examined |

Valid and miswired hosts are observed closed before activation (Ring and
HTTP 503). Miswired startup refuses and cleans up; the valid case serves
its bound bytes and executes the selected Claim. Dropping either actual
positive or negative completion observation blocks completion; a crossed
run ID is rejected. These are not live release credentials. Authority is
none, certificate not issued, application qualification incomplete.
Reservation's invalid `:slot/at-most-one-claim` comparison yields
`:expected-nonnullable-integers` at the original invariant source path;
fix the business literal, not the checker. Its installed test observes
actual operation outcomes, not a general invariant-preservation theorem.

## Formal and profile boundaries

`formal/PropositionalV1.lean` defines named premises, truth under a Boolean
valuation, ordered sources and the seven indexed local inference rules.
S0 candidate: `step_sound (Γ : PremiseEnv) (step : Step Γ sources goal) :
Entails Γ sources goal` for arbitrary admitted sources, goal and step.
S1 candidate: `accepted_derivation_sound (Γ : PremiseEnv) (lines : List
TrackedLine) (goal : Formula) (accepted : AcceptedDerivation Γ lines goal)
: Entails Γ [] goal` for arbitrary finite accepted tracked derivations.
Entailment means every valuation satisfying the named premises and source
formulas evaluates the goal to true; it does not prove premise consistency.
The independent S0/S1 statements remain candidates until the actual
pinned official Lean kernel checks them and reports their axiom closure.
The proposed checker version is 4.19.0; the allowed axiom policy is not an
observed axiom inventory. With a trusted Lean executable on PATH or LEAN:

```sh
clojure -X:dev:test gesso.assurance.proof.s0-qualification/qualify!
clojure -X:dev:test gesso.assurance.proof.s1-qualification/qualify!
```

v3019 bounded S2 comparison is not universal executable correspondence.
v3057/v3059 selected actual Ansatz, Recife and Typed Clojure successes
remain scoped to their original propositions, inputs and mixed dependency
basis. S2–S4 transfer and physical correspondence remain open.

[Claim profile procedure](claim-profile-selection.md) retains all 21
mandatory controls, including unmapped and unobserved requirements. Only
two nominal subject-admission controls currently have observation contracts.
A constructed receipt test supports narrow diagnostic success; actual
Ygg/Shard execution is not qualified. Strict success cannot be inferred
from process success, a reduced selection, or observer availability.
Profile O completion not established, denominator unverified. Profile C
also requires genuine HumanHelp Claim and source-complete certification;
F additionally requires full HumanHelp, independent formal/production
transfer and real multi-node qualification. No general CLM-R2 condition
or historical Operational packet is retired by this handoff.

## First blockers and next revision

Earliest unqualified original browser join: v2924 actual HTMX submission
from the declared control, with v2927 authorized helper/reader observation
and v2928 correlated command execution and adoption. On a browser-capable
checkout, first run the readiness probe and then the following against
one freshly built artifact:

```sh
clojure -M:outbox-browser -m gesso.live.outbox.browser-gate --preflight
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js submit
```

v3059 readiness exited 1 with ERR_BLOCKED_BY_ADMINISTRATOR. Do not repeat
that known blocked lane as a substitute for progress or bypass the policy.
Strict actual browser recovery, the three-session matrix and wrong-target
observation remain open. Official Lean is absent locally; full Ygg and
exact-alias qualification remain open. Whole-project v2998 is incomplete.
Raw owner/provider capabilities remain explicit isolation premises.

**v3062 local next action while the earlier browser gate is unavailable:**
original v2975 explicit selected control evaluation. Connect the original
`:claim-job/startup` positive `:claim-control/current-installation` and
negative `:claim-control/wrong-initializer` to the actual paired startup
observations, not inferred process exits. Require a current correlated
receipt, the original expected and actual source/artifact identities,
pre-traffic refusal and cleanup; test missing, crossed, stale and changed
observations and a valid matched pair. Preserve all 21 controls, exact
scope, and no authority. This is independent of the earlier browser gap;
return to its actual observation when available. No new runner or VPS
infrastructure is selected by this handoff.

## Offline developer substrate

Retain `gesso-deps.tar(10).gz` (ordinary dev/test) and
`gesso-deps.tar(20261130-192720).gz` (comprehensive eight-alias export,
including Ansatz/Recife/Typed Clojure/Aleph), and `java.tar(1).gz` (JDK
25.0.2). Prefer Library retrieval before asking for another upload. The
comprehensive export includes :build, which replaces base dependencies;
it is not a standalone exact application classpath. Keep ordinary CLJS
and JVM lanes separate from mixed offline formal/Aleph qualification.
Compare archived deps.edn with the actual candidate and preserve the
exact classpath and JDK when interpreting results. No Ygg locally;
use direct focused runs and verify the current GitHub parent before work.
