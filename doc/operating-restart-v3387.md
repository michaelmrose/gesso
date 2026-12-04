# Selected single-node restart under physical pressure (v3387)

## Predeclared workload and limits

Extend the existing three-JVM concrete host restart (v3378) with the
nine-intent workload and physical transport ceilings of v3386. Atomically
write nine distinct domain rows and nine matching publication intents,
plus a foreign-source control. Use the same local persistent log/storage
across all three JVMs, 12 s lease, 25 ms poll and one item per cycle. The
first JVM halts after accepting the first owned intent at the source but
before acknowledgment, with eight other owned intents still pending.

Use four JDK listener threads, two authorization and route slots, two
source consumers, at most two puts per consumer, one dispatch thread and
queue capacity two. Keepalive: 2 MiB comment every 100 ms, 1500 ms frame
handoff timeout. Raw socket requests 4096-byte receive buffer and reads
only HTTP headers. Healthy authorized HTTP peer consumes exact complete
keepalive and invalidation frames. Before halt require one write timeout,
one route/consumer and two physical listener owners; keep the stalled
socket open. The hard halt is the physical abort, not an assertion of
self-cleaning TCP writes. Check sampled occupancy every 25 ms during
transport waits, 10 s per condition. Retain original 20 s worker recovery
observation and 100 s per-child outer deadlines.

Successor observes exact pre-halt domain and outbox rows before releasing
its discovery gate; reject predecessor acknowledgment against successor
lease, preserve immutable intent fields and foreign row, drain all nine
intents with distinct receipts, and witness authorized reader progress on
the original subject. Require no unauthorized route admission. Terminal
third JVM observes identical retained rows, zero eligible work and zero
resends. Require explicit successful route, listener and source cleanup
in the orderly recovery and verification phases. No browser or per-reader
receipt for all nine intents is implied by source acknowledgment.

Java 25.0.2, dev-test classpath, Pacific parent timezone, child timezones
unchanged from v3378. Four CPU equivalents and 4 GiB cgroup memory;
180 s process-tree wall deadline and 3 GiB per-process peak RSS ceiling
reported by GNU time (not aggregate concurrent RSS). Run both host
restart test vars and the existing v3386 physical reader var. Each must
execute with nonzero assertions and no failures/errors. No limit changes
based on results. This is a finite reference JDK/XTDB fault experiment,
not sustained production load, OS-level writer confinement, Aleph or
browser qualification, or general physical write timeout.

## Observed results

Parent: `77502dde05c03950e7c7d3bbe7de52bc00e7d8cd`, executable baseline
`274c70431bc25216a21b27f43ad10a52b5308987` (the remote exploratory
multi-node document is not materialized locally). Predeclared document
SHA-256: `56c88f42fca6865aac1e4a3b8f8b0bb8d29435a9d3fa0598bbb64ce0ca7735a4`.

| Phase | Samples | Healthy complete comments | Handoff timeouts | Route/source/listener maxima |
|---|---:|---:|---:|---|
| Crash | 92 | 19 | 1 | 2/2/2 |
| Recover | 210 | 30 | 0 | 1/1/1 |
| Verify | 14 | 1 | 0 | 1/1/1 |

All three phases sampled zero pending authorizations, pending source
puts and dispatch queue entries. The crash cut was one route, one source
consumer and two physical listener owners, with the unread socket still
open. The original authorized invalidation and valid wire progression
were received before the hard halt. Nine domain rows were committed;
one owned intent was leased without acknowledgment, eight owned intents
and one foreign-source intent were pending. The successor saw the exact
crash cut before discovery, refused the old acknowledgment as stale,
drained all nine owned intents, and observed the original invalidation
and further healthy frames. The immutable publication and domain rows
and foreign intent matched; nine leases and receipts were distinct.
The third process retained the same terminal cut with zero resends.
The orderly phases drained the HTTP listener and authorized route,
closed Live, and had zero sampled occupancy at cleanup. This is an
observed bounded test, not a continuous high-water or delivery proof.

| Selected test | Assertions | Elapsed ms |
|---|---:|---:|
| Child timeout inspection and termination | 3 | 18 |
| Concrete host crash/reclaim/terminal reopen | 66 | 73230 |
| Physical stalled reader and explicit abort | 24 | 9772 |

Total: 3 tests, 93 assertions, zero failures/errors, exit 0. Whole
process tree wall time 100.51 s; reported peak RSS 1058168 KiB, both
below the predeclared ceilings. The separate physical reader test
observed 105 samples, 15 healthy frames and one timeout, and passed
explicit socket abort and replacement admission. No changes to the
predeclared limits. Local run log SHA-256:
`a56404f31f9dfdaaa7c1c0a43f9f511659d1d0547cbbcc25c27f9874fc396e27`.

Reproduce with the dev-test Java 25 invocation and process limits in
`operating-envelope-v3386.md`, selecting both vars in
`gesso.live.outbox.host-restart-test` and the sole var in
`gesso.live.outbox.physical-slow-reader-test`. The first namespace runs
three independent host JVMs for its crash/reclaim test. The report
retains counts for the explicitly selected vars, not the full suite.
No native continuous custody, autonomous socket cleanup, realistic
sustained load, Aleph, browser or production release qualification.
