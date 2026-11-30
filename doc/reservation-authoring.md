# Reservation authoring workflow

The source-owned example uses the same `gesso.live.application-authoring`
construction as Claim. Start from a clean checkout with the pinned Gesso
JVM dependencies and Java 25. The selected installed regression is an
executable reference for these authoring steps:

1. Declare the typed state, initial condition, invariants and Reserve/Release
   transitions in `gesso.assurance.example.single-node-proving/reservation-catalog`.
2. Supply the application-specific read, render, executor and principal
   callbacks to `gesso.assurance.example.reservation-assembly/prepare-backbone!`.
   The Hiccup view uses `reservation-view/operation-control` and the derived
   browser capabilities, not a duplicate guard or hand-authored choreography.
3. Bind the artifact through `reservation-assembly/prepare!`, then start the
   managed host with `gesso.live.outbox.host/start!`, as shown in
   `test/gesso/assurance/example/reservation_installed_test.clj`. The host
   configuration selects the provider, worker, publication and request gates.
   Stop the returned owner with `host/stop!`.

The regression can be selected with:

```sh
clojure -M:test -n gesso.assurance.example.reservation-installed-test
```
It uses recorded fixture browser bytes, a local session authority, an owned
XTDB node and real HTTP requests. It is not a fresh compiler or browser
qualification, a standalone public-service deployment, or certification.

## Repair a rejected business declaration

The regression temporarily replaces the integer `1` in the named
`:slot/at-most-one-claim` invariant with the string `"1"`:

```clojure
[:<= [:read :slot/active-claims] [:literal "1"]]
```

The ordinary preparation path refuses this declaration before returning an
assembly. The underlying `:expected-nonnullable-integers` error is retained,
with `:rule-path [:invariants :slot/at-most-one-claim]`,
`:source-path [:invariants :slot/at-most-one-claim :expression]`, and a repair
hint. The source coordinate identifies the comparison, not a guessed edit.
Restore `[:literal 1]` and prepare again. The positive regression then starts
the host and exercises rejected Release, Reserve, reader-only refusal and
successful Release through the installed HTTP/XTDB boundaries. Syntax and
type acceptance is not a proof that a business invariant is preserved.
