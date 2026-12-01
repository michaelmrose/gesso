# Qualification checkpoint v3130 — incomplete Operational package

Subject: v3129 `30c59bef7c9bc5234c08462d66ff74bf07e0414c`, tree
`96ef7ae0bc043b4e48171be800965543d6a6c24b`. The reconstructed index matched
that exact tree before and after execution. This checkpoint changes only
documentation; it is not a release, certificate, or full-gate pass.

## Local Java 25 observations

OpenJDK 25.0.2, Pacific TZ, ordinary supplied offline dev/test classpath for
ordinary JVM and CLJS lanes; direct Cognitect and runner functions without
native preflight. The prepared inventory is 594 jobs (588 JVM namespaces,
six standalone gates), including 16 formal JVM jobs. No reduction.

| Lane | Tests | Assertions | Exit |
|---|---:|---:|---:|
| Fixed nine-namespace quick selection | 222 | 1658 | 0 |
| Fresh Node Choreo compilation/run | 582 | 13370 | 0 |
| Fresh Node browser semantics | 404 | 4170 | 0 |
| Independent kernel/propositional finite regressions | 45 | 1287 | 0 |
| Claim compatible-generation restart, recorded artifact | 1 | 192 | 0 |
| Host activation failure/retry | 1 | 33 | 0 |
| Recife: Claim bounded, finite correspondence, model integration | 12 | 120 | 0 |
| Real Aleph qualification main, both integration namespaces | 12 | 220 | 0 |
| Ansatz: finite enum partition and literal preservation pilots | 11 | 72 | 0 |
| Total completed passing test executions | 1290 | 21122 | 0 |

Two separate real Typed Clojure checker mains (admission boundary and
dependency graph) exited 0; not counted as Cognitect tests. Node browser
comparators passed 1012 rule, 18 exploration and 14 refinement cases.
Advanced runtime and theme build functions passed, exit 0. Fresh runtime
SHA-256 `311348b345b47169037dd0770eb3f627d56a2aa6cd95d3a4b530a941b519e0ba`;
tracked runtime SHA-256 `4e9edb9e1bee4d7c029876d47387ed4c684a09e77d4a7dbff64a0e3abaaa1f88`.
Retain original tracked bytes, not an unqualified artifact substitution.

## Real opt-in dependencies and limits of the local classpaths

The newly supplied November 30 archive resolves
`:dev:test:formal:typed:ansatz:aleph-integration:outbox-browser:build`,
237 dependency entries and four project paths, zero missing listed entries.
It contains pinned Typed Clojure 1.4.0, Recife 0.22.0, Ansatz 0.2.617,
Aleph 0.9.11, but the build alias replaces root dependencies: Biff and XTDB
are absent. The archive's deps.edn differs from the current file only by
the new portable-rule alias. Direct typed mains passed on the new archive.
Initial Recife and Aleph attempts failed loading Biff and
PersistentUnrolledVector respectively (exit 1), not test counterexamples.
Reconstructed diagnostic JVM classpath from both supplied real archives:
425 entries, ordinary runtime/root artifacts preferred; added new-only
artifacts and newer analyzer/cache/ASM family. Recife, Aleph and selected
Ansatz results above use this classpath. Full Ansatz script reached later
pilots but timed out after 180 seconds (exit 124, no complete summary).
The merged classpath is not the exact tools.deps per-alias resolution;
no dummy dependencies or mock proof engines were used. Keep formal/typed
artifacts off the ordinary CLJS compiler classpath. For exact subsequent
qualification, export separate classpaths using script/extract_deps.clj
with :test:formal, :typed, :typed:ansatz and :aleph-integration, excluding
:build from each. The supplied :dev:test archive remains useful.

## Exact-subject remote evidence

GitHub Actions at the same v3129 SHA, Java 21, both complete and successful:
Ansatz proof regression run 46743029643 (16 pilots, seven adjacent
namespaces, 271 tests/12727 assertions, zero failures/errors) and Typed
Clojure assurance run 46743029576 (full checker and associated JVM, physical
XTDB/Biff and Node steps). These are independent CI results, not a local
Java 25 full-gate pass or an independent Lean kernel replay.

## Unresolved qualification

- Repository integrity preflight exit 1: Fish absent. Direct lane calls
  are not the official full gate; actual managed ZFS/Bubblewrap supervision
  and worker attribution remain unqualified.
- Chromium preflight exit 1: ERR_BLOCKED_BY_ADMINISTRATOR on loopback.
  No real Chromium convergence, cross-generation browser or session claim.
- Full reference-mapped-host-command-transport-test (including conflicting
  replay) timed out at 150 seconds, exit 124, no complete summary.
- Remaining formal and JVM inventory, full local typed and Ansatz lanes,
  exact opt-in classpaths and full browser/whole-project execution unclosed.
- Writer isolation, deployment premises, production release issuer and
  required current execution evidence remain open. All 32 O+Q packets
  and all 39 general CLM-R2 conditions remain open.

Inventory SHA-256 `75c80510368967709671ab1f4bfeb55e13c0241e93d720cb5540924cc4880261`.
Local log digests identify the individual observations, not authentication:

| Log | SHA-256 |
|---|---|
| quick | 93c3224c86303572d64ccc4680584014cb3f2c1ea185c99d1b63e618a9060089 |
| kernel | a69f7cc7220f6a6f283d7b669645a9433b829933bea25182b9b83189828b4844 |
| node-choreo | 7c4d4d694f59587f1a71e5cad2578028efe3ae5ce8ec042b92f029a64a3a73eb |
| node-browser | e21d3b9e6a493c88270a847ca45beffd5dfe4dc003cc1c2ceea089258101f105 |
| generation | 32ac62fea7ffc7dff960148183fb8508820f013358d32553e16457ae4ef79e6a |
| activation-failure | a6a195fae204af38fce9258c30e506dd3ed9c1f3055273c97855963525a2da75 |
| typed-admission | 4ba95e6114f6f7995553bd16d1cc9d45c82d864752e2197e7bb69c37da60e4af |
| typed-dependency | 67ae0ba502be9191df8805e2587e9dc233c541744d45bafe5cb0450c919ba577 |
| recife-merged | 8cbceb2b9cfc1143d420c56c0d01d414ee3ee172f6c26178ab32c7ff1caec982 |
| aleph-merged | ae9d5a25434bcb0461635c03d7a042c22467b219e53d9890042e284115a4c7c4 |
| ansatz-merged timeout | 8e18cda39c32a656431f73064e913bb0cd5de4ffd61f84547b854b3bad402834 |
| ansatz-selected | dd3e4d27f19bda772eb27512caef9c4b4d50997c34d1b13fc67e33023866bf39 |
| chromium preflight | d7e7f923688c6913699b89718be67b5b427e2463c27747da93c74ef2d77f7338 |
| transport timeout | a00488a205add4e3bdcb0feba45b405f1867c124d95abd0247ae265f59e95129 |
| repository preflight | 617dce4ed5127cfc4abf8981144d56ca7e71c30fdd81758cd5e0452d610c473d |

Proceed to the independent requirement/entrypoint/job inventory review,
not an Operational release decision or a reduced requirement set.
