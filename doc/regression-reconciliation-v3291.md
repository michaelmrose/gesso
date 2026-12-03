# Regression reconciliation - v3291

Baseline: `fe93b841a1c823394b56ff0149bb4c6f349f0129` (v3290,
`typed-clojure`). This is a diagnostic handoff, not an Operational
release decision or a replacement for the obligation ledger.

## Fresh observations

OpenJDK 25.0.2, complete offline ordinary JVM dependency lane, exact
v3290 executable tree. These three namespaces completed together with
5 tests, 85 assertions, zero failures or errors, and exit status 0:

- `gesso.assurance.reference-installed-writer-history-test`
- `gesso.assurance.reference-writer-temporal-coverage-test`
- `gesso.assurance.reference-reviewed-source-inventory-test`

The selected `assembled-stale-claim-invocation-boundary` physical
regression did not complete within the local execution window; no
assertion failure was observed and no final summary or exit status
was captured. No physical qualification credit is taken from it.

## Native retest queue

Run each of the following namespaces from a clean native checkout
using `bb script/gesso_test.clj jvm:namespace NAMESPACE`, or run the
complete native Ygg suite. Preserve per-job completion status, assertion
counts, elapsed time, and logs. The exact namespace names are:

| Namespace | Evidence before native retest |
| --- | --- |
| `gesso.assurance.reference-mapped-host-command-transport-test` | Original failing case passed at v3278 (95 assertions); full namespace still open. |
| `gesso.assurance.reference-mapped-host-worker-recovery-test` | Original observed recovery case passed at v3278 (1810 assertions); full namespace still open. |
| `gesso.assurance.reference-mapped-host-worker-lineage-test` | Interleaved physical recovery incomplete locally; installed-history and source boundary checks pass. |
| `gesso.assurance.reference-mapped-host-worker-successor-test` | Independent job since v3290; physical scenario incomplete locally. |
| `gesso.assurance.example.claim-candidate-evidence-test` | Completion verification passed at v3289; long current-candidate scenario incomplete. |
| `gesso.assurance.example.claim-combined-release-test` | Independent job since v3289; long combined-release scenario incomplete. |

Also run `bb test:browser:integration` in the native Chromium
environment. The local loopback readiness check reported managed
navigation blocking before any application request. This does not
explain or discharge the original native timeout.

Treat a clean full run as evidence only for its actual tested commit,
configuration and observed job inventory. Investigate a new failure
at its actual enforcing boundary before changing code. A local timeout
without a test summary is neither a pass nor a demonstrated semantic
counterexample. Do not weaken writer observation or release checks,
or further split jobs solely to avoid local execution limits.

No production or test code changes in this revision. The outstanding
32 Operational and qualification packets, five writer-isolation
premises and 39 general CLM-R2 conditions remain open. Resume the
Operational roadmap when regression reconciliation permits; do not
infer Operational completion from these narrow diagnostics.
