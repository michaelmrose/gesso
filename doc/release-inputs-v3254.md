# Selected release-input requalification (v3254)

Subject: v3253 `977db41a717030f31cf1408dbafda5bb836d1044`, tree
`a7a17abc799d2afe6b39e5952e763a544afc3098`. Export that tree into a
separate disposable source directory. No previously generated untracked
application artifact is copied. Keep the generated Claim JS and adjacent
receipt outside the classpath roots. This is not a native clean-clone
release receipt.

## Observations

Java 25.0.2, Pacific TZ, Clojure 1.12.5, CLJS 1.12.145. The recovered
ordinary archive `gesso-deps.tar(10).gz` records `:dev:test`, 267 external
entries and three project roots. All 270 running classpath entries match
its ordered relocated manifest; the project base and selected alias
maps equal the current declarations. The only deps.edn addition is the
separate `:portable-rule-job` alias. This is correspondence to supplied
archive metadata, not fresh tools.deps resolution or authenticated
provenance. The browser input observer declares `:dev :outbox-browser`;
the actual basis is `:dev:test`, so exact browser-alias qualification
remains unestablished. Chromium launcher identity/version is observed,
not browser execution.

Use the actual `claim-boot/build-browser!` advanced compiler and
`claim-qualification/qualify!` paired HTTP startup observer. The emitted
artifact, independently verified receipt and HTTP-served runtime match:

- Size: 611660 bytes.
- SHA-256: `d95a23c70df3f56ac315b11958e401b8962948878c80fd0396a319fb9cf54c96`.
- Original input fingerprint:
  `7d760941d650ab9f4cdd098983b011c01f53eb9d7eef35962e68e63726d685e1`.
- Ordered classpath fingerprint:
  `39f03b6e9bc51c105f4e15499e855a77efc40a1bd990804e3f464814395c2384`.

Selected HTTP startup passes all 139 assertions, including the original
wrong-initializer refusal and successful startup/Claim with actual XTDB.
All three served asset descriptors match the generated runtime and pinned
HTMX/SSE companions. Browser authorization, submission and competition
remain unobserved.

## Controlled dependency change

After startup observation, change just the recovery-slot literal in
`src/gesso/assurance/example/claim_browser.cljs` from
`gesso.example.claim.unresolved.v1` to `gesso.example.claim.unresolved.v2`.
Do not deploy the changed source or rebuild it. The input fingerprint
becomes `9d635c1339cf2b70ae99d30d9f9e7999b13d23a0951f98391bd4e291dec9d317`;
only the checkout `src` classpath entry changes. The existing build-input
report rejects the old snapshot with `:stale-build-inputs`. The original
assembly stamp, emitted bytes, original business declaration, toolchain,
configuration and companion assets still match their narrower original
identities. Those byte and declaration facts remain valid at their
original scope; they do not authorize the changed application. Restore
the exact source bytes and observe the original input fingerprint and
matched input/artifact report again. No general minimal dependency
analysis follows from the coarse classpath-root hashing.

The outer diagnostic passes 1 test / 23 assertions, plus the separately
counted 1 / 139 installed startup test, zero failures/errors, exit 0.
One process, 59.42 seconds, 1526152 KiB peak RSS, 270-second ceiling.
No production source changes. Independent exact v3252 and v3253 Ansatz
CI push runs 47040731944 and 47041351715 completed successfully; v3253
Typed workflow 47041351632 was still in progress at observation.

## Reproduction

Use the exact historical subject and the supplied ordinary archive
extracted at an absolute `ARCHIVE` directory. Copy the runner
`script/requalify_release_inputs_v3254.clj` from v3254 outside the source
export as `RUNNER`. **Only execute in a disposable source export:** the
runner edits a CLJS file temporarily and restores it in a finally block;
an abrupt kill can prevent restoration. Use an absolute `REPORT` directory
outside the classpath roots, existing `/usr/bin/chromium` and the supplied
Java 25. Preserve ordered classpath entries from the archive, with project
paths resolved against the export and `deps/` paths against `ARCHIVE`.

```sh
# From the disposable export, using absolute ARCHIVE, REPORT and RUNNER:
CP=$(python3 -c 'import pathlib,sys; a=pathlib.Path(sys.argv[1]); print(":".join(str(((a if p.startswith("deps/") else pathlib.Path.cwd()) / p).resolve()) for p in (a / "metadata/relocated-classpath.txt").read_text().strip().split(":")))' "$ARCHIVE")
TZ=America/Los_Angeles /usr/bin/time -f 'elapsed=%e peak-rss-kib=%M exit=%x' \
  timeout 270s java -Xmx2400m -Xss2m --add-opens=java.base/java.nio=ALL-UNNAMED \
  --enable-native-access=ALL-UNNAMED -Dio.netty.tryReflectionSetAccessible=true \
  -Dio.netty.noUnsafe=false -cp "$CP" clojure.main "$RUNNER" \
  "$REPORT/claim.js" "$ARCHIVE" "$REPORT"
```

Observed local SHA-256 identifiers (not authentication):

| Item | Digest |
|---|---|
| Runner | `baf0dc3ac0c44221abcd777459fe281b214d1c9386aefaca7220b0f359420813` |
| Before snapshot | `1cf2e71a343ddd93f90f5fba22cce6a13375aede7b8fd3bb2479404c4c83e582` |
| Changed snapshot | `0d117cd57a7c58bb97614438c5cc2fdaf2df2c14c24a4f2b021a6524706eae66` |
| Startup observation | `ee70242f363b54f6f67a0a7d43feff6360d32e4763301bff6e9dd520dbd6c754` |
| Execution log | `f8618b9cd6e46554860e2470209970331e228b8837000e1b37ac8aa53458cca5` |

This selected Claim input/byte correspondence does not qualify exact
browser/Node alias bases, Reservation or framework rebuilds, independent
repeat compilation, Chromium adoption, native confinement or full managed
release execution. No release authority or general P13 discharge.
