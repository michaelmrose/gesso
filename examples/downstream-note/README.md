# Downstream Note: build, check, exercise, repair

A small independent application using Gesso as a local dependency, rather than
importing Claim, Reservation or any Gesso test fixture. Its single business
operation closes one open note. The model, request gate and presentation are
ordinary application Clojure/CLJS; Gesso derives the role-local command plan,
capabilities, route and acquisition assembly, and checks the authored Hiccup.

From this directory with Java 25 and Clojure CLI:

```sh
work=$(mktemp -d)
clojure -M -m downstream.note build "$work/note.js"
clojure -M -m downstream.note check "$work/note.js"
clojure -M -m downstream.note exercise "$work/note.js"
clojure -M -m downstream.note broken "$work/note.js"
```

Keep the generated artifact and its adjacent receipt together.

## Install in an independent project

Use an exact reviewed Gesso Git commit, not a moving branch or an old
published JAR. From a new empty directory, with `GESSO_REV` set to the full
commit SHA you intend to use:

```sh
git clone https://github.com/michaelmrose/gesso.git gesso
git -C gesso checkout --detach "$GESSO_REV"
test "$(git -C gesso rev-parse HEAD)" = "$GESSO_REV"
test -z "$(git -C gesso status --porcelain)"
cp -R gesso/examples/downstream-note note
cd note
```

In the copied application's `deps.edn`, change only the Gesso
`:local/root` from `"../.."` to `"../gesso"`. Keep the explicit
Clojure 1.12.5 and Central repository settings; an older CLI's default
Clojure dependency must not choose the application's runtime version.
If copying from a revision before those entries were added, include:

```clojure
{:paths ["src"]
 :mvn/repos {"central" {:url "https://repo.maven.apache.org/maven2/"}}
 :deps {org.clojure/clojure {:mvn/version "1.12.5"}
        local/gesso {:local/root "../gesso"}
        org.clojure/clojurescript {:mvn/version "1.12.145"}
        info.sunng/ring-jetty9-adapter {:mvn/version "0.39.2"}}}
```

Run `clojure -Spath` to inspect the resolved dependencies before running
the four commands above. The local adapter comes from
`gesso/vendor/biff-xtdb/src` relative to the pinned Gesso checkout, not
from the application's working directory or a developer-specific path.
Do not add the old Biff XTDB JAR alongside it. Keep the dependency
resolution and revision with the installation evidence. Fresh Maven
resolution needs repository access or a complete compatible local cache.
An offline run with a previously resolved classpath does not itself
verify fresh resolution, Maven packaging, or a remote Git dependency.

The `check` mode uses public `preflight/explain`; it
prints the current application explanation, including the remaining open
obligations. It is not the Claim-specific `bb assurance:plan` command.

`exercise` starts an ephemeral loopback Jetty listener only after preparation
succeeds. Its client fetches the authored control and the compiled JavaScript,
decodes the actual rendered action, and sends the protocol-v3 command through
Gesso's canonical HTMX command handler. It requires an invalid credential to
return 403 without changing the note, followed by a confirmed, identity-matched
settlement and a new checked HTML response showing the closed note. The client
and listener stop within this invocation; no public service is started.

`broken` deliberately replaces the semantic control with an ordinary `hx-post`
button in the `:open` surface. It must exit nonzero **before** acquiring the
listener, identifying `:rendered-semantic-route-without-choreo-operation`,
`:surface :open`, `:render-path [3]` and `:note/close`. The repair is to use the
original `ui/post-button` with `:choreo/op`, not to remove the declared route or
relax the preflight. Run `exercise` again to use the repaired surface.

## Scope

The HTTP client is a protocol exercise, not a physical browser click. The
example builds but does not execute the browser asset. The reader declaration
is assembled but the loopback demonstration does not install the managed
SSE/fragment listener, XTDB, durable journal or the Biff host lifecycle. An
atom and a randomly generated loopback-only credential stand in for trusted
application model and request callbacks; neither is a production security or
persistence design. This demonstrates a supported authoring path and its
refusal, not proof of the callback or a general application/release certificate.
