# Operational completion decision and handoff — v3306

**STOPPED. Profile O is not qualified.** This closes the allocated
v3207–v3306 revision tranche, not the Operational profile. The reviewed
code is v3305 (`1531d627345dea8dbe783610ae346ebcfc544a79`, branch
`typed-clojure`, tree `f6eba6591726d028c40432bfcd1dbd70abfcfa18`).
The extracted checkout's index and tracked files match that tree; its
Git HEAD is still v3284. This revision changes documentation only.

## Current reproducible result

On that exact code tree, with Java 25.0.2 and the supplied Babashka,
`bb script/gesso_test.clj integrity` exits 1 with `Repository integrity
checking requires fish on PATH.` Fish, Shard, Ygg, Bubblewrap and ZFS
are absent from PATH. This is a local prerequisite refusal, not a
failure of the current candidate on an eligible native host.

A direct ordinary JVM invocation of the following namespaces completed
with 3 tests, 176 assertions, zero failures/errors and exit 0:

- `gesso.assurance.wire-edn-test`
- `gesso.assurance.proof.operation-interface-ordering-test`
- `gesso.assurance.reference-reviewed-source-inventory-test`

Local log SHA-256 (diagnostic identities, not authentication):

- `v3306-integrity.log`: `c9fce992499dfccb7f94fc45f69dff6ba9f3e0d58c424e320ae828eac64e47ce`
- `v3306-focused.log`: `a34329215ca84b130e1c238777b9ed0e6527beca9fdb95c3c94b55133027a671`

No current eligible managed basket or actual release authority is
established here. Do not synthesize a stopped basket, waive integrity,
nor turn a successful direct test into a release decision.

## Regression reconciliation since v3284

Keep v3255 and v3273 as the packet crosswalks, v3284 as the last
original-source ledger entry, and v3291 as the native retest handoff.
The following results belong to their respective commits, not a single
combined v3305 suite. The tests overlap and must not be summed as unique
coverage.

| Revision | Corrected boundary or diagnostic | Observed passing tests/assertions |
|---|---|---:|
| v3285–3287 | Artifact/subject serialization and writer observation performance; no relaxation of source checks | See individual commits |
| v3288–3291 | Browser readiness prerequisite, split long native jobs, retest reconciliation | See v3291 handoff; physical cases still open |
| v3292 | Preserve primary browser failure through cleanup | 17/107 |
| v3293 | Terminate cyclic exception traversal | 18/113 |
| v3294 | Writer-code fingerprint print isolation | 7/221 |
| v3295 | Executable artifact digest print isolation | 43/418 |
| v3296 | Declared write-footprint HMAC binding | 22/138 |
| v3297 | Writer capability HMAC binding | 1/17 (focused) |
| v3298 | Directed operation interaction ordering | 2/112 (focused) |
| v3299 | Compiler-input identity | 4/36 |
| v3300 | Claim inventory digest | 1/22 (focused) |
| v3301 | Claim execution wire data | 1/30 (focused) |
| v3302 | Claim and Operational observation markers | 1/32 (focused) |
| v3303 | Shared print contract and three migrated consumers | 4/126 |
| v3304 | Five additional consumers and reviewed helper pin | 36/547 |
| v3305 | Fixed quick-gate selection and integrity regression | 26/311 |

The nine v3294–3302 corrections reproduce real identity, ordering or
wire defects. Their ordinary encodings remain unchanged. The shared
`gesso.assurance.wire-edn` contract is not a universal canonicalizer or
an EDN admissibility check. Choreo retains its own isolated printing
without depending on Assurance. The v3305 gate selects two lightweight
regression namespaces; it is not exhaustive serialization coverage.
The full capability and profile-run suites, typed/formal lanes and
native quick-gate wall time were not established by these focused runs.

## Next eligible work, in dependency order

1. On a clean supported host at the current published revision, run
   `bb script/gesso_test.clj integrity`, then `bb test:quick` (or the
   parallel quick gate) and `bb test -n 6`. Keep exact revision, job
   inventory, exit statuses, elapsed times and logs. Use the native
   configured deadlines, not the shorter local diagnostic windows.
2. Preserve the v3291 retest queue: command transport, worker recovery,
   worker lineage, worker successor, Claim candidate evidence and Claim
   combined release. Run `bb test:browser:integration` with eligible
   Chromium. The historical local browser navigation refusal and
   incomplete physical runs do not establish a native failure cause.
3. Follow `operational-decision-v3256.md`, `claim-profile-selection.md`
   and `claim-example-startup.md` for the fresh selected managed run.
   Retain all eleven strict and seven original supplemental jobs and
   the actual required observers; rebuild the browser from exact lane
   inputs. Submit the genuine collected basket to the existing release
   assessment before further independent probes. Do not merge runs.
4. Fix the first reproducible failure at its enforcing owner. If the
   run succeeds but the enforcing entry still refuses qualification,
   address the original issuer/authority requirements, not the refusal
   by itself. Reconcile each original packet on the same current subject.

If native evidence is not yet available, the last independent original
source duty (v3284) is actual recovery transport and installed reader
correspondence, owned by the Claim reader/command acquisition and
installation boundaries. Establish a concrete missing requirement and
an adverse control there before editing. The remaining supported
construction/use-site/role/rendered-surface and writer census duties
are not replaced by the selected floor. If no independently testable
original gap remains, keep the native dependency visibly waiting; do
not manufacture revisions or weaken coverage.

## Decision and accounting

All 32 original O/qualification packets (22 O and 10 qualification),
five writer-isolation premises and 39 general CLM-R2 conditions remain
open. Selected diagnostic, performance and regression evidence has
improved; no packet closure, production credential, activation,
completion authority or newly certified C family is established here.
Preserve the original denominators and the P01–P13 transfer queue.
Do not start the C/HumanHelp tranche unless O qualifies or the user
explicitly changes priority. The next available number is v3307; the
100 consumed slots are not a remaining-effort estimate.
