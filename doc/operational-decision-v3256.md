# Operational completion decision — v3256

**STOPPED. Profile O is not qualified.** Reviewed exact v3255
`aec576db45357621354f64b38051ec75b2abcaa9`, indexed tree
`a3750139efcf323c9f32a98cc53eb90557d174d0`; tracked working files match
that tree, but local HEAD is v3248. This is the review disposition, not
an issued release decision or an admitted running deployment.

## First missing prerequisite

On this subject, `bb script/gesso_test.clj integrity` exited 1 with
`Repository integrity checking requires fish on PATH.` (Java 25.0.2,
Babashka 1.12.215). The environment has no fish, shard, ygg, bwrap or
zfs executable on PATH and the checkout is on OverlayFS. It is not the
supported native managed execution substrate. No bound current managed
run exists here, so no genuine stopped basket can be submitted to
`claim-release-evidence/assess-completion!`. Do not synthesize a receipt,
claim a completed managed attempt, or bypass the preflight. The earlier
Chromium navigation refusal remains a separate unqualified observer.

## Reproduce on the supported host

Use a clean checkout of the candidate being evaluated, Java 25, the
compatible native Ygg/Shard, Fish, ZFS/Bubblewrap and eligible Chromium.
Use the exact selected-lane dependencies and the existing procedures in
`claim-profile-selection.md` and `claim-example-startup.md`. Reproduce the
first prerequisite before preparing a fresh run:

```sh
bb script/gesso_test.clj integrity
bb script/extract_deps.clj --selected-lanes --output /absolute/path/to/lanes.tar.gz
mkdir -p target
clojure -M:dev -e '(require (quote [gesso.assurance.example.claim-boot :as claim])) (claim/build-browser! "target/claim.js")'
```

Use a request outside the checkout, retaining every strict job and all
seven original supplements. Record actual observer availability; omitted
observers are unobserved. The following is the required selection, not
an attestation that its observers are available:

```clojure
{:profile-id :claim-profile/selected-qualification-v1
 :artifact-path "target/claim.js"
 :selected-operational-job-ids
 #{:operational-job/claim-orders :operational-job/claim-acquisition
   :operational-job/reservation-installed :operational-job/portable-rules
   :operational-job/claim-browser :operational-job/claim-recovery
   :operational-job/writer-isolation-lifecycle}}
```

After recording the real observer statuses, freeze and bind the request;
substitute the supported native worker count for N. Use the default
managed deadlines, not a smaller local diagnostic timeout.

```sh
bb assurance:plan /absolute/path/to/request.edn > /absolute/path/to/plan.edn
bb assurance:bind-run /absolute/path/to/plan.edn > /absolute/path/to/run.edn
shard run --workers N --assurance-run /absolute/path/to/run.edn
```

Collect the original stopped basket using `bb assurance:collect` with its
actual run and basket paths. Do not merge independent historical attempts.
Preserve original exit/observer failures and their run bindings. Run the
complete project and required opt-ins independently. On the actual
collected subject use `claim-release-evidence/assess!` before any explicit
owned probes, and retain the original release, applicability and writer
requirements. Even an all-matched selected basket is not sufficient:
`claim-candidate-evidence/profile-blocker` retains
`:operational-release-qualification-required` and the selected release
evaluator deliberately never issues a production credential.

## Decision consequences

All 32 original O/Q packets, five writer-isolation premises and 39 general
CLM-R2 conditions retain their v3255 dispositions. No change to any
acceptance denominator, no release, activation or completion authority,
no move to Profile C. The remaining 50 revision numbers are conditional
repair capacity, not a reason to generate repeated blocked records. Do
not invent a worker-only failure before a genuine worker run. While native
qualification is waiting, advance an independent original source duty:
Reservation deployment-owned callback and writer coverage, then the
associated enforcing boundary. This pulls forward the v3277–3286 work
within the existing roadmap; do not spend slots on absent failures.

## Executed diagnostics and independent CI

On the exact indexed subject, ordinary relocated :dev:test, Java 25.0.2,
Pacific TZ, separate JVMs with -Xmx1800m and 180-second ceilings:

| Namespace | Observed result | Exit |
|---|---|---:|
| `gesso.assurance.release.decision-test` | 20 tests / 674 assertions, zero failures/errors; 2.89 s | 0 |
| `gesso.assurance.example.claim-candidate-evidence-test` | Reached test namespace; no complete summary; 180.03 s | 124 |

A sampled JVM stack during the second invocation included
`gesso.choreo.artifact/executable-digest` and
`server-operation-authority-digest`. This is a sample, not an established
cause of excessive duration or a correctness counterexample. Preserve
its incomplete disposition; do not count individual fixture assertions
as a successful suite. Exact v3255 independent Ansatz CI run 47042777470
completed successfully; Typed Clojure run 47042777525 remained in progress
at observation. Neither substitutes for the native qualification run.
No fresh browser, build, managed basket or full project execution here.

Local evidence identities (SHA-256, not authentication):

| Log | Digest |
|---|---|
| Integrity | `026ac4ff3385131ecdf4c0385bbf76055eeb42ad92ef9963739078013591b3ad` |
| Decision tests | `d1545ae11736821dbadc582b9269cb5b2268782549d11b2fcdaaa4477b9cec01` |
| Candidate evidence timeout | `9b82e7fbee003a22fb379304b25d0daebec6bed9c3d9dfca89c76f070c3f403a` |
| Thread sample | `037ac8695a5c7933c3ca0be492a083e9e7e5d3c5fdf6ca47d21c22086e6307d0` |
