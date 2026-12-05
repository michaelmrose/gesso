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
3. Build the browser asset with `reservation-assembly/build-browser!` (see
   below). Bind the artifact through `reservation-assembly/prepare!`, then start the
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

## Build and install an actual browser artifact

From the project root, with the pinned compiler and Java 25, build outside
tracked source using the public Reservation entry point. No application
caller needs the generated bootstrap's realization Var or a fixture receipt.

```sh
artifact=/tmp/reservation.js
clojure -M:dev:outbox-browser -e '(require (quote [gesso.assurance.example.reservation-assembly :as reservation])) (reservation/build-browser! "/tmp/reservation.js")'
clojure -M:outbox-browser -m gesso.assurance.example.reservation-authoring-installation "$artifact"
```

Keep the adjacent `.gesso-artifact.edn` receipt beside the JavaScript and
pass the artifact path in `:artifact-path` when calling `prepare!`. Do not
record a receipt for arbitrary retained JavaScript to repair a mismatch.
The opt-in installation command runs the original HTTP/XTDB installation
exercise using the compiled asset instead of recorded fixture bytes. It
checks the original Reserve and Release plan keys, the actual served asset,
rule repair, command and reader admission, durable execution and retirement,
and verifies the receipt again after the host stops. It exits unsuccessfully
on assertion failures or missing test execution. It does not run JavaScript
in a browser or issue the full four-variant Operational acceptance marker.
The complete ordinary JVM and opt-in physical browser gates remain separate.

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

## Check authored Hiccup before installation

Both public preparation entry points also accept `:render-surfaces`, an
optional function of the already-derived browser operation capabilities.
For example, with the usual Reservation inputs and recorded or built artifact:

```clojure
(require '[gesso.assurance.example.reservation-assembly :as reservation]
         '[gesso.assurance.example.reservation-view :as view]
         '[gesso.live.application-preflight :as preflight]
         '[gesso.live.ui :as ui])

(defn samples [capabilities]
  (let [ctx (ui/with-optimistic-operation-capabilities {} capabilities)
        observed {:slot-id "s1"
                  :permitted-operations #{:slot/reserve :slot/release}
                  :basis {:tx-id 43 :system-time "2026-09-08T00:00:01Z"}
                  :csrf "sample-only"}]
    (into {} (for [[surface operation status]
                   [[:available :slot/reserve :available]
                    [:reserved :slot/release :reserved]]]
               [surface [:section {:id "reservation-slot-s1"}
                         (view/operation-control ctx operation
                           (assoc observed :state {:slot/status status}))]]))))

;; `inputs` is the same trusted configuration used by prepare! above.
(def prepared (reservation/prepare! (assoc inputs :render-surfaces samples)))
(preflight/explain (:assembly prepared))
```

The two sample renders contain ordinary Hiccup and the original business
control helper, not an authored proof or duplicated browser plan. Preflight
checks the supplied affordances against the actual prepared operations,
routes and browser artifact; the explanation derives the operation cards,
checked affordances and remaining obligations. Replacing Release with an
ordinary `[:form {:method "post" :action "/__gesso_proving/slot/release"} ...]`
without a canonical Choreo operation is refused before an assembly is
returned. The corresponding `:preflight :errors` entry identifies the
surface and candidate operation. Repair the Hiccup, not the requirement set.

Samples are synthetic view states, not live queries or authority to execute.
They do not replace the normal renderer, canonical per-render checks,
trusted executor or principal policy, actual startup qualification or
proof of invariant preservation. Enumeration completeness remains an open
obligation even with successful samples; arbitrary model policy is still
opaque to the runtime-backbone semantic audit. An omitted option retains
the previous dynamic-only preparation path; supplying a non-function or
an empty sample map is refused. Use non-secret sample inputs, not actual
session tokens or sensitive production rows.
