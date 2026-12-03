# Selected local deployment contract — v3199

This is a proposed bounded Operational deployment contract and evidence
crosswalk, not a release decision. It consolidates the five existing
writer-isolation premises in `claim-writer-ingress-audit.org` and
`gesso.assurance.reference-writer-isolation`; it neither adds new premises
nor accepts the existing ones. The selected subject is the mapped-host
Claim fixture, not every Gesso application or every Linux installation.
This directly addresses packet 15 in `operational-closure-v3134.md`,
with dependent applicability duties in packets 14, 31, 35 and 60.

## Supported boundary to qualify

- One owned mapped host, one local XTDB log and storage pair, and one
  explicitly provisioned retained store. Bind the actual database and
  initializer/manifest lineage to the selected release and generation.
  Never adopt a replacement directory merely because it has the same name.
- Dedicated non-root service identity, empty supplementary groups and no
  capabilities, with no-new-privs, private loopback-only network namespace
  and private owner-controlled local directories. Only a fixed HTTP ingress
  relay is supported by this experiment; no general forwarding or external
  SQL access. The relay and launcher are trusted components, not adversaries.
- Trusted provisioning of absolute canonical Java, fixed reviewed JVM
  arguments, ordered explicit classpath contents, null input and output
  log identity. Pre-exec guard refuses extra live descriptors. The provider
  independently requires selected local custody before starting XTDB.
- The selected kernel, procfs, filesystem, namespace utilities, interpreter,
  JDK/native dependencies and installed application code are trusted and
  held stable. The declared log output is a disposable diagnostic channel,
  not an arbitrary writable path. No untrusted code, agent, same-UID peer,
  privileged administrator, restore tool or external storage writer is
  admitted to the protected execution/custody domain.
- No arbitrary in-process Clojure sandbox claim: reviewed application and
  dependencies must exclude unmediated raw provider/JDBC/Biff/diagnostic
  mutation. A successful process or descriptor check is not evidence of that
  exclusion. Ordinary hosts without selected local custody are unaffected.

The scope must cover acquisition, manifest/seed effects, activation,
operation, drain, close, failed cleanup and retained restart. No evidence
may be carried across a changed executable, deployment, mapping or retained
root without an explicit applicability check. A startup refusal is not a
proof of subsequent continuous isolation. This is a proposed restriction,
not an assertion that the real release currently enforces it.

## Existing five-premise crosswalk

| Existing premise (local name) | Present enforcement / observation | Independent evidence still required |
|---|---|---|
| `database-owner-binding` | `local-custody/require-custody!` checks resolved local log/storage paths and externally provisioned directory identities before acquisition; the integration probe compares actual retained initialization and manifest history. | Bind trusted provisioning, actual protected database/retained history and selected release to the exact issued scope; independently establish custody of the parent filesystem and authorized owner. |
| `in-process-writer-exclusion` | Mapped policy, issued request handle, reviewed writer classification and explicit Java/classpath digest; the v3124 raw-owner/JDBC/Biff bypass witnesses remain valid. | Review actual installed application, dependency and native code authority, not only entry points or hashes. Establish no unmediated protected writes by tasks, diagnostic functions, callbacks or alternate connections, including startup/cleanup. |
| `external-writer-exclusion` | Least-privilege service checks, namespace and loopback topology, no inherited socket, selected pre-exec descriptor and environment checks, fixed HTTP relay; outside same-port positive control and actual provider-port refusal. | Qualify trusted launcher and relay, actual network/credential isolation and service exclusivity for the entire generation, including other processes in the namespace and later handle acquisition. |
| `storage-and-log-writer-exclusion` | Canonical private directories and identities; selected I/O and extra-descriptor refusal; distinct-UID file access denials and unchanged retained data observations. | Qualify exclusive ownership and stable mounts, parent paths, storage/log access, privileged operations and backup/restore controls throughout the retained-store lifecycle. Exclude same-UID access outside the trusted owner domain. |
| `lifecycle-isolation` | Owned host ordering, pre-exec and pre-acquisition refusals, fixed relay retirement, compatible retained restart and incompatible initializer refusal controls. | Correlate the preceding four premises with the same source, deployment and generation across startup, admitted work, outstanding calls, failure, drain, close and reopening. Include independently observed cleanup and failed/retried generations. |

Use the actual `gesso.assurance.reference-writer-isolation` namespace
for these local premise names. The five identities and dependencies remain unchanged:
owner binding precedes the three exclusions, and lifecycle isolation
requires all four. Keep the five related general writer-mediation condition
IDs linked but not entailed. Provider atomicity, each physical step's
schema correspondence and complete temporal history are independent duties.

## Retained-store recovery boundary

The selected local deployment supports reopening the original provisioned
log and storage pair after a drained, closed generation. Do not adopt a
replacement at the original path, even if its files, owners and modes
match. Retain the original root/log/storage identities from trusted
provisioning outside the provider data. The native harness tests log and
storage replacement separately under that original declaration, requires
refusal before acquisition or initialization, checks the closed file
inventories for changes, returns the original directories to their paths,
and then reopens and compares the retained initialization and history.

This is an original-store recovery experiment, not a backup-copy restore
facility. Restoration of a backup into newly provisioned directories
requires a distinct storage incarnation, explicit controller authorization
and qualified preservation of the required historical prefix. Never
rewrite the expected directory identities merely to pass the old gate.
No arbitrary copied-store promotion, rollback recovery, continuous mount
custody or authenticated historical-lineage claim follows from the native
experiment. Trusted controller custody and exclusion of out-of-band writers
remain explicit premises.

## Qualification procedure

1. Freeze the actual release subject, exact alias resolution and installed
   artifacts, trusted provisioning/launcher, kernel and supported deployment
   configuration. Confirm the classpath inventory does not omit implicit
   JAR manifest dependencies, JVM libraries or runtime-loaded code. The
   current digest is not artifact provenance or immutable custody evidence.
2. Run the complete `script/check_mapped_host_network_isolation.py` with
   direct canonical Java 25, explicit classpath and the selected main.
   Retain all thirteen pre-acquisition/pre-exec adverse modes, fresh and
   retained positives, incompatible retained initializer refusal, and both
   copied-directory refusal controls followed by original-store reopening.
   Provider-negative modes intentionally bypass the trusted pre-exec guard
   and use an acquisition tripwire; distinguish those from actual acquired
   positive hosts. Preserve the full log, exit status and source identity.
3. Independently qualify the installed writer ingress and owner lifecycle
   against the same subject, including real protected operation effects
   and the complete relevant provider history. The isolation experiment's
   HTTP/read/history observations are not a Claim mutation acceptance suite.
4. At the actual enforcing release boundary, require the original complete
   O inventory and current managed evidence, correlate the exact five
   premises to the issued runtime scope, and refuse absent or inapplicable
   evidence. `reference-writer-isolation/declare!` records explicit trust
   only; do not reinterpret that diagnostic as authentication or a release
   capability. Keep any accepted environmental premise explicitly conditional.

A complete passing experiment strengthens selected direct observations,
not by itself close a premise. Independent source, execution, browser,
release and supported-envelope duties remain as in the stopped v3135
Operational decision. Do not indefinitely add descriptor checks in place
of establishing these bounded deployment and release applicability duties.
