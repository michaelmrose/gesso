# Operational source ownership checkpoint — v3171

This is an inventory reconciliation, not an admission or release decision.
The reviewed parent is v3170 `cd75ae2e62c02b9a596fb86a7569352b65b745f2`.
Scope is the unchanged Profile O under the v3068 amendment. Keep the
original 12 capability groups, 17 jobs, 21 strict controls and five selected
release gates; this inventory is not an additional gate denominator. The
32 historical O+Q packets remain open.

## Source-owned semantic families and required use sites

The following is a reviewed floor for the existing semantic interfaces,
not a list of all arbitrary Clojure functions or an inference from the two
selected applications. A source anchor or a structural test does not by
itself qualify an installed implementation.

| Family | Original identity/use-site floor | Existing boundary and remaining qualification |
|---|---|---|
| Structural subjects | Qualified ID, kind, complete bounded interface; canonical version, ordered vectors, mathematical integer identity | `gesso.assurance.subject/describe-subject`; structural fingerprint is not implementation provenance. Bind current deployed identity at acquisition/release. |
| Rule syntax | `:literal`, `:read`, `:present`, `:not`, `:and`, `:or`, `:=`, `:not=`, `:<`, `:<=`, `:>`, `:>=`, `:in`, `:implies`; original operand paths and exact declared readers | `rule/check-rule!`, `rule-use-sites/describe-rule!`; all 14 operators independently witnessed in `rule-use-sites-test`; qualify current supported use-site and rejection matrix under packets 03/05. |
| Nominal reader domains | Integer, Boolean, string, keyword, named finite keyword enum; optional and nullable independent; missing differs from nil and false | `rule-type/check-rule-type!`, `rule-normalize/normalize-rule!`, `rule-eval/evaluate-rule!`; preserve types and source at consumers, qualify ordered refinements and portable restrictions under 03/05. |
| Guarded replacement | Original operation subject, complete state/input domains, guard, exact reads/writes, literal/read replacements, frame including presence; no implicit deletes or extra effects | `transition/build-guarded-replacement!`, `proof.transition/describe-transition!`; selected original domains and assignments retained by v3136–v3169; physical coverage remains 14/15/17. |
| Operation catalog | Catalog identity, exact operation IDs, shared initial condition, named invariants, per-operation guard and RHS, exact frames | `proof.operation-set/check-operation-set!`, `rule-use-sites/describe-operation-set!`; closed relative to supplied declaration; independent selected example floor at `example.original-rule-requirements/require-original-rules!`. |
| Opaque boundary | Declared computation ID, implementation boundary, input and output rules/types, explicit effects and termination policies | `opaque/describe-contract`, `validate-input!`, `validate-result!`; explicit open duties, not proof of arbitrary Clojure or external effects. No unrestricted authoritative opaque execution follows. |
| Application construction and dependencies | Original operation/alternative, role, route, knowledge, mapping, authoritative outcome, publication and acquisition identities; dependencies retain expected subject | `dependency/check-graph!`, application preflight, Claim/Reservation source descriptions; remaining generic construction and installed correspondence under 11/19/30/31. |

This floor distinguishes syntax admission from qualification of its use. A
valid rule over a supplied state is not proof that the actual protected state
was projected. A valid declared catalog is not proof of all real operations.
A valid subject, dependency graph or opaque contract is not release authority.
Do not expand O to the C portfolio of new operation families or independent
universal S0–S4 correspondence merely to populate this inventory.

## Selected application requirements

The independent selected predicate/assignment floor covers two initial
predicates, five named invariants, ten alternative/operation guards, fourteen
literal assignments, and the exact state domains of the two catalogs. The
catalog checker requires the read/write/frame partition of each operation.
Eight Claim alternatives and two Reservation operations remain required;
no outcome or publication requirement may be inferred from the prepared
browser or executor registry. The selected source inventory also retains the
three Claim and four Reservation command/fragment/stream routes; page/static/
recovery routes and actual listener installation are outside that comparison.

v3170 made the selected Claim rule floor common to server, browser and
inventory descriptions. v3171 independently checks the seven Claim mapped
field coordinates, four durable outcome declarations and eight alternative
publication entries (two accepting alternatives, each with two contributions;
other entries explicitly nil). The original model still supplies the actual
values used by downstream construction. This fixed example's floor compares
the exact selected declarations, including contribution vector order; it is
not a new restriction on generic application-authored publication order.

The new regression exercises seven omitted or substituted model declarations
at three source consumers (description, browser declaration, server
preparation); all 21 former acceptances now refuse. Original construction is
unchanged, and no application executor is called by the test.

## Remaining joins — do not count them as newly discovered packets

1. Reconcile the reviewed floor against the actual supported public
   authoring/preflight entry points (including non-fixture use of source
   identities and typed rule contexts). A declaration-relative inventory
   must not stand in for the independently required supported interface.
2. Link the inventory to the existing 03/05 required positive/negative
   rule/wire corpus and 11/19/30 construction requirement crosswalk. Do not
   require the new C portfolio; distinguish unsupported forms from supported
   forms still awaiting qualification.
3. Bind the resulting current source inventory and applicable evidence to
   the actual installed/managed/release boundary. Physical writer exclusion,
   browser execution, build identity and managed attribution are separate
   blockers identified at v3134/v3135, not deficiencies to repair by adding
   more semantic fingerprints.

The first two steps concern the finite reviewed requirement inventory; the
third is a cross-packet applicability dependency. None can be declared
qualified by this document. Revisit the packet as a closure decision once
the source floor and its current applicability are established. No new
premise, certificate, physical-frame proof or release permission is issued.
