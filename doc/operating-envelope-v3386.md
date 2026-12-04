# Selected single-node operating envelope (v3386)

## Limits fixed before execution

Retain the eight existing finite workloads in `operating-envelope-v3250.md`;
add a real TCP slow-reader experiment against the selected JDK HTTP listener,
not the earlier unread in-process Ring stream. This is an explicit reference
transport profile, not the default Aleph deployment or a production SLA.

* Java 25.0.2, ordinary development/test classpath, Pacific timezone, 4 CPU
  equivalents and 4 GiB cgroup memory; 180 s process deadline, 3 GiB peak RSS.
* Four listener threads, two route and authorization slots, two source
  consumers, at most two pending puts each, one dispatch thread and queue
  capacity two. One continuously reading HTTP client and one raw TCP client
  requesting a 4096-byte receive buffer, reading only response headers.
* 2 MiB keepalive payload, 100 ms keepalive interval and 1500 ms frame handoff
  deadline. Observe in 25 ms polling steps with a 10 s deadline per condition.
  Expect one write timeout, retirement of the stalled source interest, healthy
  reader progress, explicit stalled socket abort, physical listener cleanup
  and replacement admission. Final route/listener/consumer/pending/queue
  cleanup must succeed. Sampled high water must respect configured limits.
* The original eight tests must still pass, including durable backlog and
  dispatch queue saturation; each selected var must execute with nonzero
  assertions and no failures or errors. Keep per-test elapsed time and process
  peak RSS; never infer continuous high water from samples.

This artificial large-frame workload tests backpressure at the physical
transport boundary, not realistic payload or throughput. A Manifold handoff
 timeout does not itself guarantee a blocked physical writer has finished;
explicit socket abort is part of this selected fault envelope. The JDK
executor's general incoming request queue, TLS, proxy, Aleph, native custody,
real-browser adoption and production resource envelope are not qualified.

## Measured results

Baseline parent `b25e2143e20286de8dbbe51bb23ee9c76f54eed3`, executable
baseline tree `fd2e830c5edf287c44db9b85b1a9ed8c0ef750be` (the additional
remote multi-node exploration document is not materialized locally).
Predeclared document SHA-256 before adding results:
`c8680ad4a919b27625db935057b1c519a391f1822004f6d321a9415f56a4067c`.
The initial focused attempt was refused before startup by missing Live
rules in the new fixture. After adding the required rules, the first
nine-var run passed 242 assertions in 40.20 s, peak RSS 1098628 KiB.
Strengthen the physical-owner cut and exact healthy frame comparison
before the second run; no workload or deadline changes. Final selection:

| Test (v3250 order, then new physical test) | Assertions | Elapsed ms |
|---|---:|---:|
| Durable backlog | 46 | 9164 |
| Async saturation | 39 | 2499 |
| Interrupted durable worker | 25 | 1945 |
| Physical disconnect | 12 | 1419 |
| Physical active capacity | 15 | 1198 |
| Physical pending authorization | 13 | 1420 |
| Unread Ring body | 18 | 1783 |
| Scheduled release pressure | 51 | 1774 |
| Physical stalled socket and healthy peer | 24 | 3433 |

Nine vars, 243 assertions, zero failures/errors, exit 0. Whole process
41.80 s, peak RSS 1231156 KiB, below both process ceilings. Per-var times
include setup and cleanup. The physical case recorded 106 samples, maxima
of two occupied route slots, two source consumers, zero pending source
puts, zero dispatch queue entries and two physical listener owners. The
separate saturation test reached the configured queue capacity two and
preserved the overflowed committed write. The physical case observed 15
exact healthy comment lines (2097156 bytes per complete SSE frame) and one
frame handoff timeout. Before aborting the unread socket, the cut was
one route, one source consumer, **two listener owners**. After socket
abort the physical owner retired; replacement admission and final cleanup
passed. The stalled socket was not a browser and the frame handoff result
was not a TCP or browser receipt. No claim of autonomous physical cleanup
without socket abort, production memory per connection or sustainable load.

## Reproduction

Use the same classpath and command in `operating-envelope-v3250.md`, with
`-Xmx1800m` added, and the updated nine-var runner. Compare the measured
process RSS against 3145728 KiB separately from exit status. Local SHA-256:

* Runner: `35c3c174556dc0d9a4fbb3f4e5eccda8f8c4d691e38091dc3ce9d79f88110dd2`
* Physical test: `364e90964ff7518ee118488ef525b4ace051558fb60234df4cd13c3472d84b81`
* Final log: `835adef6b8472f1fc988da33dc98a21a9cc2069ba28bcb53f6310155a0dec65a`

Packet 60 remains open: this is a selected finite reference transport
experiment, not a prequalified production deployment envelope. Restart
under the supported load remains a separate experiment.
