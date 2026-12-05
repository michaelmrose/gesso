# Bounded reference HTTP executor (v3424)

Retain nine v3386 workloads and limits; add one thread, two queued
requests, four rejected TCP requests, successful drain and readmission,
then stop under renewed saturation. Require no additional Ring calls
while saturated, empty queue on stop, retained active ownership until
handler release and executor termination. Socket reads 5 s, polls 3 s,
held handler 10 s. Java 25, 180 s wall, 3 GiB RSS, dev-test lane,
Pacific timezone, four CPU equivalents, 4 GiB cgroup. Run full JDK
adapter namespace separately. This is not a total connection bound or
HTTP 503 guarantee. The selected JDK closes rejected exchanges.

## Change and supported scope

The JDK reference listener previously used newFixedThreadPool, which
has an unbounded queue. Use a fixed ThreadPoolExecutor with an
ArrayBlockingQueue, default capacity 64 and explicit integer range
1..1024. Configure it through :http-jdk :queue-capacity on the host.
Reject overflow before Ring dispatch, without caller-runs or silent
abandonment. The selected Java 25 HttpServer dispatcher closes a
connection when its executor throws. Existing authorization and SSE
route admission still apply to requests that enter Ring. After physical
server stop, clear queued exchanges; do not interrupt already admitted
handlers. Expose sampled :executor-stats for queue occupancy, capacity,
configured threads, executor rejections and termination.

## Observations

Parent 967ec81c563003e01f69b995015f54f2a969f9d2; parent tree
d72c07136b2158039ef8f14899a7c1cf92bb8903 (verified against local index
before editing). Predeclared document SHA-256:
6089d44c23156aae8ad01e6004beab99b4fda2b13bbf17bdc47ad7bacb335fad.
The first runner reported all ten vars passing, but the tool invocation
ended without retaining its exit/timing record. Repeat without changing
code, workloads or limits. Final results:

| Workload (v3386 order, then executor saturation) | Assertions | Elapsed ms |
|---|---:|---:|
| Durable backlog | 46 | 8342 |
| Async saturation | 39 | 2358 |
| Interrupted durable worker | 25 | 1977 |
| Physical disconnect | 12 | 1385 |
| Physical active capacity | 15 | 1027 |
| Physical pending authorization | 13 | 984 |
| Unread Ring body | 18 | 1721 |
| Scheduled release pressure | 51 | 1673 |
| Physical stalled socket and healthy peer | 24 | 3453 |
| Physical executor saturation and stop | 42 | 9 |

10 vars / 285 assertions, zero failures/errors, exit 0; whole process
39.91 s, 1153780 KiB peak RSS. The stalled-reader workload recorded
104 samples, at most two route/source/listener owners each, zero
pending puts and zero dispatcher queue entries, 16 complete healthy
comment frames (2097156 bytes each) and one frame handoff timeout.
The new workload observed two queued tasks with one active handler,
four rejected sockets and no extra Ring entries. After release all
three admitted requests and a fresh request completed. Renewed
saturation followed by listener stop cleared both queued tasks while
retaining the held handler's ownership. Its release permitted drain
and executor termination. Full adjacent http-jdk-test namespace:
15 tests / 181 assertions, exit 0, 25.21 s, 856040 KiB peak RSS.
The new test is included in both runs. Both processes meet the fixed
ceilings. All observations are finite; queue capacity is structural,
not a measurement of total TCP connections or request bytes.

Reproduce with the v3386 command (including -Xmx1800m), updated
script/measure_operating_envelope.clj, then run the adjacent namespace
with cognitect.test-runner -n gesso.live.outbox.http-jdk-test.
Packet 60 remains open; no production SLA, general physical write
deadline, Aleph, TLS/proxy, browser or native managed qualification.
