# Separate-lane downstream qualification checkpoint (v3388)

Subject: v3387 `f297d47723d733439cfa9bbdc67bb1bb668a6290`, tree
`d8c5547de22aa0b27d9eef035457445eaca8b0b2`. The local checkout was
clean and the remote branch matched. Execute in a disposable `git archive`
export, with artifacts outside the classpath roots. All 3338 tracked paths
still match the original checkout after the runs. No production changes.

## Toolchain and actual classpath

Use the supplied complete dependency archive, not the earlier merged
classpath. All twelve lane manifests have no missing packaged entries and
all archived deps.edn files match the subject byte-for-byte. The three
executed lanes preserve the ordered relocated classpath: JVM `:test`
(266 entries), browser-build `:dev:outbox-browser` (266), and browser
`:outbox-browser` (262). All their project roots and external entries
exist. This resolves the earlier selected build's alias-basis mismatch
against supplied metadata; it does not authenticate the artifacts or
constitute fresh native tools.deps resolution. Java 25.0.2+-void-r1,
Babashka 1.12.215, Chromium 144.0.7559.96, Node v22.16.0, Pacific TZ.

## Observations

| Selected execution | Result |
| --- | --- |
| Official integrity entry | Refused, Fish missing, exit 1 |
| Prepared all inventory | 623 JVM jobs plus six standalone gates, exit 0 |
| Prepared formal inventory | 16 jobs, exit 0 |
| Fixed 11 quick namespaces plus shared-authoring-test | 234 tests, 1987 assertions, zero failures/errors, 61.90 s, exit 0 |
| Actual Claim advanced compilation | 42.06 s, exit 0 |
| Paired HTTP/XTDB Claim startup | 1 test, 139 assertions, zero failures/errors, 39.83 s, exit 0 |
| Real Chromium loopback probe | :managed-navigation-block, exit 1 |

The shared authoring selection includes the invalid typed Claim invariant,
original source coordinates and refusal of broken Hiccup controls. The
compiled Claim test exercises actual persistent XTDB and HTTP using the
existing trusted fixture callbacks. Both startup cases return 503 for
Ring GET/POST and HTTP page/runtime GET before activation. The miswired
initializer is refused with :initializer-not-observed, listener drained,
Live closed, worker stopped. The valid host serves all three assets with
HTTP 200 and performs the physical Claim. The independently checked
startup report has :observation-complete? true, :authority :none,
:certificate :not-issued and :application-qualification :incomplete.
The actual runtime is 611660 bytes, SHA-256
`ce95cfc20ce596ae6195b862ae3f82d9c98a7fe3e0daf3a393d4f09833ae3ed6`,
identical to the compiler receipt and HTTP-served descriptor. The pinned
HTMX and SSE companions also match the selected served-asset checks.
The real Chromium probe is refused by ERR_BLOCKED_BY_ADMINISTRATOR;
no browser authorization, submission or competition observation follows.

## Reproduction and limits

From the exact source export, resolve each lane's ordered paths from
`metadata/lanes/<lane>/relocated-classpath.txt` in the supplied complete
archive: deps/ entries against the archive root, others against the source
export. Invoke the supplied Java 25 with `-Xmx1800m -Xss2m`,
`--add-opens=java.base/java.nio=ALL-UNNAMED --enable-native-access=ALL-UNNAMED`,
`-Dio.netty.tryReflectionSetAccessible=true -Dio.netty.noUnsafe=false`,
`-cp "$CP" clojure.main` and a 180-second timeout per process. Use the JVM
lane with cognitect.test-runner, the exact quick namespace list in
script/gesso_test.clj and gesso.assurance.example.shared-authoring-test.
Use the browser-build lane with `(require 'gesso.assurance.example.claim-boot)`
and its `build-browser!` entry, then the browser lane with
`-m gesso.assurance.example.claim-qualification` and the same artifact path.
The readiness probe directly invokes gesso.live.browser.readiness/preflight!
with the existing gate's error type and launch options. Do not bypass policy.

The quick selection is direct, not an official integrity-qualified gate.
No full suite, managed basket, native custody, formal/Typed/Ansatz or Aleph
execution is credited here. No independent downstream deployment or actual
browser click is qualified. Preserve all original completion requirements;
next exercise the downstream assurance CLI without mistaking diagnostic
eligibility for release authority.
