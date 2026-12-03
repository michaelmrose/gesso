# Selected single-node operating-envelope experiment (v3250)

Subject: v3249 `935507ccc63484c1c97a71ffdd7b034e9a1e6b78`, indexed tree
`f994c98a2c714b32441f647d548e8c850b895285`. No executable changes.

## Limits fixed before execution

Run eight existing test vars in one fresh Java 25 JVM with the ordinary
`:dev:test` bundle, Pacific TZ, four cgroup CPU equivalents and 4 GiB
cgroup memory. Diagnostic process ceiling: 180 seconds wall time and
3 GiB peak RSS; this is a test-process budget, not a production SLA.
All eight must execute, have nonzero assertions, and report zero failures
and errors. Do not extend the deadlines after a failed run.

| Existing boundary | Workload and required observations |
|---|---|
| `bounded-backlog-drains-across-slow-consumer-retirement-and-rejoin` | 9 durable intents; 2 readers, 2 unresolved puts per reader, 3 items maximum per cycle; pending counts 9,8,7,6,3,0, slow tap retired once on third notice, healthy reads within 1500 ms, 9 distinct receipts, final zero consumers and pending puts. |
| `bounded-async-pressure-preserves-commit-and-authorization` | 1 dispatch thread, queue cap 2, 1 source reader/put, 2 SSE slots and 2 authorization slots; held dispatch, two queued writes and one overflowing committed write; 403 before capacity disclosure, 503 for authorized saturation, interruption then drain, successful authorized reacquisition; zero final queue, consumers and live dispatcher workers. |
| `interrupted-durable-worker-requires-explicit-lease-recovery` | 1 durable intent, 1500 ms original lease, 20 ms poll, explicit redelivery after interrupted delivery; exact lease identity changes, one authoritative request, acknowledged intent and final zero pending puts/consumers. |
| `real-http-client-disconnect-releases-sse-capacity-test` | One physical HTTP/1.1 session, 30 ms keepalive; read ping, disconnect, release slot and source interest, readmit. |
| `real-http-sse-active-capacity-returns-503-without-eviction-test` | One physical HTTP/1.1 session; authorized second request 503, unauthorized request 403, original session retained, cleanup. |
| `real-http-sse-pending-authorization-capacity-returns-503-test` | One pending authorization; refuse a second physical HTTP request without entering callback/source, resume after release. |
| `stalled-sse-keepalive-retires-route-slot-and-source-interest-test` | One unread Ring response body, 15 ms keepalive, 750 ms frame write timeout, close notification within 3000 ms; unknown write outcome, new reader receives ping within 1000 ms, zero slots/interests at cleanup. |
| `sustained-scheduled-source-release-pressure-remains-bounded-test` | 6 route/source slots, 5 injected release failures plus healthy peer, batches of at most 2, retry interval 50–200 ms; 12 samples 25 ms apart retain exactly 6 slots/interests, seventh refused, recovery leaves 1 healthy peer then zero slots/interests. |

These are finite selected bounds taken from existing tests. The unread
body is not a stalled TCP socket. The scheduled-release experiment injects
release faults and suppresses the independent collector hook; it does not
qualify arbitrary provider failures. No claim about sustained production
throughput, heap per connection, Chromium adoption, native confinement or
release eligibility follows from passing these tests.

## Observations on the fixed selection

All eight vars passed; 219 assertions, zero failures/errors, exit 0.
Per-var elapsed times include fixture setup and cleanup, not just request
latency. The entire process took 40.38 seconds with peak RSS 907100 KiB
(885.84 MiB), below both predeclared process ceilings.

| Test (in the order above) | Assertions | Elapsed ms |
|---|---:|---:|
| Durable backlog | 46 | 9973 |
| Async saturation | 39 | 3059 |
| Interrupted durable worker | 25 | 1969 |
| Physical disconnect | 12 | 1537 |
| Physical active capacity | 15 | 1312 |
| Physical pending authorization | 13 | 1166 |
| Unread Ring body | 18 | 1919 |
| Scheduled release pressure | 51 | 1758 |

The durable backlog fell from nine to zero, unresolved slow-consumer
puts followed 1,2,0, and the saturated async queue remained at two when
an additional committed write failed to enqueue. The six-slot release
experiment retained its full capacity across all twelve samples, refused
the seventh session, then reclaimed failed releases without evicting the
healthy peer. The final cleanup assertions passed. These observations are
assertion-backed at the sampled cuts, not continuous high-water telemetry.

## Reproduce

From the exact checkout, resolve the ordinary `:dev:test` classpath (or
use its verified relocated equivalent) and use OpenJDK 25.0.2:

```sh
CP=$(clojure -Spath -M:dev:test)
TZ=America/Los_Angeles /usr/bin/time -f 'elapsed=%e peak-rss-kib=%M exit=%x' \
  timeout 180s java -Xss2m --add-opens=java.base/java.nio=ALL-UNNAMED \
  --enable-native-access=ALL-UNNAMED -Dio.netty.tryReflectionSetAccessible=true \
  -Dio.netty.noUnsafe=false -cp "$CP" clojure.main script/measure_operating_envelope.clj
```

The runner is the actual executed selection, copied without changes from
its temporary path. Compare peak RSS to 3145728 KiB separately from the
runner exit. Preserve the selected test totals and process exit separately
from official project and opt-in gates. Local digests (not authentication):

- Predeclared section: `4c1fc4ffb7ed44313c9dec270dff5eaec6890491766095abd9c76aeba20a4b29`
- Runner: `02c8c080d603d7f608151a0ddc98daecb832a4ab0775d1dfc0b3fdf45b4e4ea2`
- Run log: `236d66233a933f5b152d6128a92abe0db607e524a5ac9491f6da084becc07fbd`

Packet 60 remains open: the production deployment, realistic sustained
load and resource thresholds, physical stalled socket, external/security
faults and exact release applicability are not qualified here.
