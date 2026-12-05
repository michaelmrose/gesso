# Selected Claim application startup

`gesso.assurance.example.claim-boot` owns the example's one canonical Biff
startup path. It derives the browser manifest, operation registry, POST route,
Live reader and publication profile from the public Claim model and surface.
It uses the managed single-node outbox host with a loopback JDK HTTP listener.
This is not a completed assurance-profile admission or a deployment guide for
an authenticated public service.

## Build and start

Build the browser asset with the existing Gesso-owned CLJS compiler path:

```clojure
(require '[gesso.assurance.example.claim-boot :as claim])
(claim/build-browser! "/tmp/claim.js")
```

The compiler must be present (the `:dev` alias). The adjacent artifact receipt
is required at startup. The host snapshots and checks the bytes to serve; the
page loads the generated bootstrap at `/claim-assets/runtime.js`, not a separate
unrelated framework runtime. HTMX and its SSE extension use pinned WebJars.

Pass the trusted deployment inputs to `(claim/start! options)`:

| Input | Responsibility |
| --- | --- |
| `:artifact-path` | Built JavaScript path, with the adjacent receipt |
| `:executor` | Registered mapped publication executor for Claim |
| `:mapped-source`, `:admission` | Original checked mapped source and its exact issued admission |
| `:initializer` | Seed vector checked against the catalog's Init |
| `:principal-fn`, `:authorize-request?` | Trusted principal acquisition and command request gate |
| `:may-read?`, `:may-claim?`, `:csrf-for` | Trusted read/control decisions and token acquisition |
| `:source-id`, `:xtdb-config`, `:worker-options` | Selected source, storage and worker configuration |
| `:observe!` | Trusted mapped writer observer |

Use a persistent XTDB configuration for durable restart. Read the selected
listener base URL at `[:system :gesso.live.outbox.host/listener :base-url]` and
open `/claim-observer` with the deployment's authorized credentials. Stop the
exact returned owner with `(claim/stop! running)`; do not start a second Biff
module chain or independently close the node. The installation report is a
snapshot, not a lease or a certificate.

The host keeps its actual Ring and HTTP request admission closed while
checking the selected current writer generation and durable initializer
marker. The listener may already be bound, but requests receive HTTP 503.
Only a successful pre-traffic check permits activation; a failed check
retires the managed host through its owned cleanup path. This does not
prevent trusted startup writes or establish full profile admission.

## Reproducible compiled-artifact qualification

From the repository root, with Java 21+ and the dev and outbox-browser dependencies:

```bash
clojure -M:dev:outbox-browser -e '
(require (quote [clojure.test :as t])
         (quote [gesso.assurance.example.claim-boot :as boot])
         (quote [gesso.live.application-preflight.fixture :as fixture])
         (quote [gesso.assurance.reference-mapped-host-recovery-test :as tests]))
(let [counts (ref t/*initial-report-counters*)]
  (fixture/with-temp-dir
    (fn [dir]
      (let [path (fixture/child-path dir "claim.js")]
        (boot/build-browser! path)
        (binding [t/*report-counters* counts
                  tests/*source-owned-claim-artifact* path]
          (t/test-vars [(var tests/source-owned-claim-startup-with-recorded-artifact)])))))
  (t/do-report (assoc @counts :type :summary))
  (shutdown-agents)
  (System/exit (if (zero? (+ (:fail @counts) (:error @counts))) 0 1)))'
```

The ordinary JVM regression deliberately records opaque test bytes when no
compiled artifact is supplied. Only the explicit compiler lane qualifies the
actual generated JavaScript build and served byte correspondence. Both lanes
use the existing trusted physical Claim fixture for the executor and access
callbacks, a fresh persistent local XTDB store, and the same source-owned
startup. The HTTP client reproduces command form construction from the served
annotation; Chromium execution and real browser adoption are separate gates.

## Explicit Chromium authorization observation

Build a real artifact and keep its adjacent receipt using the above
`claim/build-browser!` entry point. Run the opt-in Playwright lane from the
repository root with a system Chromium available (or set `GESSO_CHROMIUM`
to its executable):

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js
```

This invokes the same persistent source-owned host and startup fence.
Separate Chromium contexts use the fixture's trusted principal headers to
observe the authorized helper and reader. The observer checks the actual
browser response bytes, attached HTMX bridge, visible and enabled Claim
control, exact action annotation, and absence of any optimistic command
control or Claim CSRF token for the reader. The observation itself must not
submit a command or change retained history. The surrounding startup
regression still exercises its separate HTTP-only command test.

An unavailable browser, navigation error, missing bridge or failed assertion
fails the lane; the HTTP-only regression is not a substitute. This test does
not qualify production authentication or actual browser command submission.

## Explicit Chromium command submission

Use the same compiled artifact, with the additional mode argument:

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js submit
```

This separate lane clicks the actual helper's button, captures the POST and
decodes its command and execution identities, then checks the returned
settlement and final browser projection. It replaces the successful emulated
HTTP submission rather than performing both. The installed mapped constructor
observes the actual invocation. Exact journal, Request and Assignment records
and their retained transaction are compared to the captured command; the
ordinary JVM gate exercises that same server-side comparison with its
HTTP-only client. Successful navigation, bridge attachment and browser
adoption are mandatory for the Chromium lane. A navigation restriction is
a failed browser gate, not successful HTTP-only qualification.

## Explicit competing Chromium sessions

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js compete
```

Two isolated helper contexts must load the same declared open action before
either clicks. The trusted fixture constructor holds helper 2's prepared
attempt until helper 1 has committed and projected its result; both attempts
therefore use the original open state. Each click uses the actual browser
bridge and the test captures its own command, execution and settlement.
Both pages must converge to helper 1's assignment, remove the Claim button
and retire their optimistic executions. The shared server-side comparison
checks the two distinct bindings and journal records, one durable primary,
and the retained committed/aborted/committed transaction sequence.

The separate JVM competing-session test submits two actual concurrent HTTP
requests built from independently served annotations. It uses the same
fixture barrier and physical comparison but does not qualify browser
execution or convergence. The fixed winner is a test scheduling choice,
not a business priority rule. The Chromium lane requires successful
navigation and does not substitute the HTTP test.

## Paired clean-build startup qualification

From a clean checkout, build a new artifact with `claim/build-browser!`
rather than reusing a previous build. Then run:

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-qualification /tmp/claim.js
```

This emits an EDN diagnostic with the original application fingerprint,
artifact receipt and plan manifest, test counters, and four observations
from the same paired test: the miswired host's closed admission probe and
refusal, and the valid host's closed admission probe and served assets.
The miswired case changes the initialized source ID at the host boundary
while retaining the original expected source and compiled artifact. Both
cases must refuse Ring GET/POST and HTTP page/runtime GET before activation.
The valid case must subsequently serve the exact runtime and pinned HTMX
and SSE extension bytes and execute the physical Claim.

Exit zero means only that the selected HTTP startup test and complete
observation comparison passed. Missing observations or test failures fail
that lane. The diagnostic always leaves browser authorization, submission
and competition unobserved; use the three explicit Chromium lanes for
those requirements. It is neither an issued certificate nor profile
admission, and a recorded opaque test artifact is not evidence of a
compiler run.

## Explicit pending Claim observation

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js pending
```

The same source-owned host holds the prepared command at a bounded fixture
barrier before physical submission. The browser must execute the generated
Claim plan from a real click, display pending with no assigned helper, and
report one active optimistic execution without a command response. The
independent server observation checks that the constructor has run once,
the Request remains open, Assignment and journal tables remain empty, and
retained history is unchanged. While the barrier is still held, the browser
must remain pending with no command response. Release the barrier and
require a correlated confirmed settlement, authoritative claimed projection
and retirement of the optimistic execution. The shared physical comparison
checks the exact committed rows and retained transaction.

The separate JVM held-submission regression exercises the same server
barrier with actual HTTP and checks that the client has not received a
response before release. It does not establish browser provisional rendering.
The barrier and its timeouts are test scheduling, not application policy.
Neither lane replaces a failed browser observation with HTTP evidence.

## Winning Claim response-loss regression

`source-owned-claim-recovers-cancelled-http-response` in
`gesso.assurance.reference-mapped-host-claim-command-test` uses the installed
HTTP route and persistent XTDB store. A bounded fixture barrier holds the
authoritative projector after commitment and before response handoff.
The client cancels its unresolved HTTP request, releases the barrier,
reloads the authorized HTML and recovers the original command with a
fresh execution ID under the server-selected read-only reconciliation
mode. It checks the gate refusal, exact journal binding, claimed owner,
absence of the Claim control, unchanged retained history and protected
rows, and one construction of the mutation. The cancellation is checked
by its actual exception type, including the Java client's wrapped form.

This is HTTP and persistence evidence, not a browser reload test. The
fixture retains the command identity and selects recovery mode; the
browser must still demonstrate its own command identity continuity,
response loss and settled initiating DOM. The ordinary JVM lane uses
opaque recorded artifact bytes rather than a compiled browser runtime.

## Losing Claim response-loss regression

`source-owned-claim-recovers-cancelled-loser-response` uses the same
installed host and the two-helper competition fixture. Hold only the
loser's incorporated refusal at the projector, observe the original
refusal journal and sole winning assignment, and cancel the unresolved
HTTP request. Reload the losing helper's authorized page and recover
with the original command ID and a fresh execution ID. Require a closed
request gate to refuse recovery and the authorized reconciliation to
return `:rejected` / `:request/not-claimable` with the winning owner.
Protected rows and retained history remain unchanged, and the race
correlation still requires one committed assignment, one aborted
competing attempt and one committed journal-only refusal.

This exercises HTTP cancellation and durable recovery. The fixture
retains the command and selects reconciliation; it does not demonstrate
browser identity persistence, provisional owner removal or DOM adoption.

## Read-only advisory adoption

The original Claim surface now declares two acquisition policies. Claim-capable
sessions retain automatic acquisition; authorized read-only sessions receive
an explicit-Refresh panel over the same fragment and stream routes. The stable
Refresh control comes from the managed panel, not an independent HTMX trigger.

`source-owned-claim-reader-receives-advisory` opens the installed reader SSE
route before the helper's real Claim POST, checks unauthorized stream refusal,
and receives the worker-dispatched progression. The actual decoded requirement
is recorded by the portable adapter without issuing an acquisition effect.
The previously returned open/unassigned HTML is retained by the HTTP fixture;
this is not evidence that a live browser preserved its DOM. Explicit user
Refresh and browser adoption remain separate observations.

## Explicit reader Refresh regression

`source-owned-claim-reader-explicit-refresh` continues the installed reader
advisory scenario. Derive the GET URL, target and swap mode from the original
rendered panel. Consume one normalized Refresh intent and carry its exact
retained progression through the canonical HTTP header. The unauthorized
GET is refused before projection. Observe the actual authorized projection
basis and rows, compare the complete returned target with the initial one,
and exercise correlated portable swap and request completion. Completion
without adoption preserves the retained requirement; a busy Refresh cannot
schedule a successor.

The test observes actual HTTP, XTDB and complete rendered target content,
not physical browser activation or DOM replacement. It supplies normalized
Refresh and HTMX lifecycle events to the portable adapter itself.

## Reader registration after a missed write

`source-owned-claim-recovers-before-interest-registration` observes the
original reader projection, then commits Claim and waits for the installed
worker's acknowledged dispatch before registering the reader's stream.
There are no active consumers or recipient puts during that dispatch. The
successful stream open is modeled as headerless advisory debt, not as a
replayed event or a grant of automatic acquisition. The subsequent explicit
Refresh has no client progression header. Its observed selected-node
projection covers the independently recorded missed progression and returns
the complete claimed target. The portable adapter retains debt on completion
without adoption and clears it on correlated modeled adoption.

This is selected HTTP, worker, XTDB and portable lifecycle evidence. No
actual browser stream-open normalization, trusted click or DOM was observed.

## Mapped-host regression scheduling

The shared fixture and strict compiled-artifact startup test remain in
`gesso.assurance.reference-mapped-host-recovery-test`. Independent JVM
scenarios are scheduled in five additional namespaces:

- `gesso.assurance.reference-mapped-host-claim-command-test`
- `gesso.assurance.reference-mapped-host-claim-reader-test`
- `gesso.assurance.reference-mapped-host-command-transport-test`
- `gesso.assurance.reference-mapped-host-worker-recovery-test`
- `gesso.assurance.reference-mapped-host-worker-lineage-test`

Run all six namespaces for the complete former mapped-host regression
selection. The strict compiler and Chromium entry points are unchanged.

## Three-session Chromium acceptance matrix

Build a fresh artifact and run the explicit physical matrix:

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js matrix
```

The helper, competing helper and read-only reader occupy separate browser
contexts on one installed host. The fixture waits for all three subscriptions
before either helper clicks. It retains the existing deterministic contention
barrier and physical journal comparison, observes worker acknowledgment and
requires the reader's actual SSE notice without an implicit fragment GET.
The reader's trusted Refresh must carry the observed progression requirement,
replace the inner target with the claimed assignment and retain the outer
owner and Refresh button. The EDN diagnostic lists ordered completed
observations and the first missing observation; an incomplete, failed or
empty run exits nonzero. It issues no certificate or admission. The matrix
is opt-in, and does not by itself qualify response-loss/reload, revocation
after server handoff, selection restoration or every browser history.

## Compatible owner recovery over HTTP

The ordinary `gesso.assurance.claim-generation-test` exercises a committed
Claim whose response was cancelled, then a separately activated owner on
the same retained store. It preserves the original command binding, changes
only its execution attempt, and submits the recovery-only wire to the new
owner. The test compares all three served asset byte sequences, the original
initialization root, protected temporal rows and the single committed
journal transaction. Unsupported wire versions and denied recovery cannot
perform another construction. The retired handler remains fenced.

To repeat this test with a freshly built runtime, build the artifact as
above and select it explicitly:

```bash
GESSO_CLAIM_GENERATION_ARTIFACT=/tmp/claim.js \
  clojure -M:dev:test -n gesso.assurance.claim-generation-test
```

The ordinary lane uses opaque recorded fixture bytes when this environment
variable is absent. The compiled lane checks the actual generated asset and
its receipt, not the execution of JavaScript in a browser. Both owners use
the same compatible source and decoder; the unsupported-version requests
are deliberate wire mutations, not an independently built incompatible
historical generation. The successor now reuses the predecessor's actual
loopback HTTP port, and the selected same-origin recovery test cancels the
held response and compares the original and recovered durable command cuts.
The explicit Chromium lane exercises the browser checkpoint without writing
session storage from the fixture:

```bash
clojure -M:outbox-browser -m gesso.assurance.example.claim-browser-observation /tmp/claim.js compatible-generation
```

The original tab leaves its document while the response is held. The
predecessor retires; the successor serves the same origin and assets. The
tab navigates back, recovers the original stored command with a new attempt,
and must clear the recovery notice only on the correlated settlement. A
blocked browser lane is not credited by an HTTP pass. This is same-build
compatibility; independently changed builds and retained historical
decoder selection remain separate qualification obligations.

## Refuse an obsolete request-admission contract

The selected incompatible-generation HTTP experiment captures the original
rendered Claim action before submission, retires its owner, and reopens the
same store and origin with a changed deployment request gate and rendered
CSRF header. The original action is refused in both ordinary submission and
recovery-only mode. Supplying current authorization to its unknown
recovery-only command still cannot create a new mutation. The refusal
checks compare the complete processed retained transaction cut, original
request row, empty assignment and journal, and absence of executor
invocation. A fresh current action then produces exactly one correlated
Claim and its durable journal and assignment.

```bash
GESSO_CLAIM_GENERATION_ARTIFACT=/tmp/claim.js \
  clojure -M:dev:test -n gesso.assurance.claim-incompatible-generation-test
```

The request-gate experiment is not itself a protocol migration. The old
command envelope is not intrinsically invalid under new authorization for
ordinary submission. Separately, browser artifact stamp version 2 binds
`:optimistic-wire-version` to the actual protocol version for optimistic
assemblies (nil otherwise). Version 1 receipts cannot be reused; rebuild
the browser artifact through the supported compiler path, rather than
restamping old bytes.

The ordinary JVM regression records an incompatible stamp on fixture bytes
and checks that Claim candidate preparation refuses it before host startup.
For the compiled variant, build the current Claim artifact in a fresh JVM,
then use a separate copy of the same source tree and change only the
`version` declaration in `src/gesso/live/optimistic/protocol.cljc` from
`"3"` to `"unsupported-predecessor"`. Build the incompatible artifact in
another JVM using `claim-boot/build-browser!`, retaining its own receipt.
Return to the unmodified current tree and run:

```bash
GESSO_CLAIM_GENERATION_ARTIFACT=/tmp/current-claim.js \
GESSO_CLAIM_INCOMPATIBLE_ARTIFACT=/tmp/incompatible-claim.js \
  clojure -M:dev:test -n gesso.assurance.claim-incompatible-generation-test
```

Both receipts must match their respective protocol versions, all other
stamp fields must agree, and the independently built artifact descriptors
must differ. Candidate preparation must reject the incompatible artifact
with the specific wire-version mismatch before host acquisition. The
current asset is then served and the existing HTTP gate/recovery controls
execute against persistent XTDB. This is a controlled source-version
mutation, not an actual historical release or browser execution. A trusted
build is still required: a stamp does not authenticate a compiler or prove
same-version decoder semantics. Retained historical browser execution and
directional decoder selection remain outstanding.

## Recover the original command after rollback

The retained-command rollback regression captures the exact wire map used
for the original HTTP request before its committed response is cancelled.
It retires that owner, refuses a corrupt candidate and a privately installed
candidate, then reopens the original store and HTTP origin with the original
artifact. After the restored worker drains the pending intents, it retries
the delayed original submission and repeats the same and fresh recovery
attempts. Each response must resolve to the same incorporated outcome with
its own attempt identity; the protected temporal rows, terminal outbox,
complete processed replay cut and business invocation count stay unchanged.
Unsupported versions, incompatible command arguments and unknown recovery
commands are refused without changing that cut.

Run the focused regression with ordinary fixture bytes:

```bash
clojure -M:test -v gesso.assurance.reference-mapped-host-claim-command-test/source-owned-claim-rolls-back-failed-candidate-with-retained-command
```

To also refuse an independently compiled incompatible artifact after the
original command has committed, use the current and incompatible artifacts
built as described above:

```bash
GESSO_CLAIM_GENERATION_ARTIFACT=/tmp/current-claim.js \
GESSO_CLAIM_INCOMPATIBLE_ARTIFACT=/tmp/incompatible-claim.js \
  clojure -M:dev:test -v gesso.assurance.reference-mapped-host-claim-command-test/source-owned-claim-rolls-back-failed-candidate-with-retained-command
```

The incompatible candidate must not acquire a host. The same supported
server decoder is used before and after rollback; this does not execute a
historical decoder or a retained browser's JavaScript and does not qualify
rollback from a successfully activated incompatible release.

## Check authored Claim Hiccup at preparation

The optional `:render-surfaces` callback is shared with the Reservation
public authoring path (see `reservation-authoring.md`). Supply it to
`claim/prepare!` or to `claim/start!`; it receives the actual derived browser
capabilities and returns a nonempty map of named Hiccup samples. In the
startup path the canonical application-assembly check runs before host
acquisition. For example, using the original Claim view helper:

```clojure
(require '[gesso.assurance.example.claim-model :as model]
         '[gesso.assurance.example.claim-view :as view]
         '[gesso.live.ui :as ui]
         '[gesso.live.application-preflight :as preflight])

(defn samples [capabilities]
  {:board [:section {:id "request-list-l1"}
           (view/claim-control (model/model-source)
             (ui/with-optimistic-operation-capabilities {} capabilities)
             {:may-claim? true :open? true :csrf "sample-only"
              :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}})]})

(preflight/explain (:assembly (claim/prepare! (assoc options :render-surfaces samples))))
```

`options` is the normal trusted configuration; these synthetic view values
are not proof or authorization. A bare `hx-post` to the Claim semantic route
without its Choreo declaration now refuses the supplied snapshot in this
public startup path, with `:candidate-requirement :candidate/application-assembly`
and the canonical preflight error. The sample check does not enumerate all
possible view states or certify opaque executor/policy callbacks. Existing
canonical dynamic HTML checks and installation requirements still apply.

## Repair a rejected Claim business declaration

The `claim-model/revision` rule supplies the named invariant
`:claim/nonnegative-revision`. A source edit replacing the integer `0`
with the string `"0"` makes the comparison ill-typed:

```clojure
[:>= [:read :request/revision] [:literal "0"]]
```

The shared authoring regression submits this altered catalog through
`claim/start!`, not just an isolated type checker. Startup stops at
`:candidate/original-source` with `:expected-nonnullable-integers`, the
rule path `[:invariants :claim/nonnegative-revision]`, the source path
`[:invariants :claim/nonnegative-revision :expression]`, operand types
`:integer` and `:string`, and a repair hint. Artifact qualification is
not examined and the host acquisition count stays zero. Restore the
integer `0`; no change to the framework or proof vocabulary is needed.

From the repository root with the ordinary development/test dependencies
and Java 25, reproduce the paired authoring and installed examples:

```sh
clojure -M:dev:test -n gesso.assurance.example.shared-authoring-test
clojure -M:dev:test -n gesso.assurance.example.reservation-installed-test
clojure -M:dev:test -n gesso.assurance.reference-mapped-host-recovery-test \
  -v gesso.assurance.reference-mapped-host-recovery-test/source-owned-claim-startup-with-recorded-artifact
```

The first command checks both original Hiccup surfaces, rejects the
altered Claim rule and broken controls, and prepares the restored inputs.
The installed tests exercise real HTTP and XTDB with trusted fixture
callbacks and recorded browser bytes. The Claim test uses a persistent
store; Reservation uses its selected local node. See
`reservation-authoring.md` for the analogous invariant repair. These
are selected authoring and server execution checks, not fresh browser
builds, complete application proof or release admission.
