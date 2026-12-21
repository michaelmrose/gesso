# Formal methods theater in Gesso

What bug could survive every check we are about to add?

Use that question when reviewing a proof, a model, a new checker or a
proposal such as `gesso.types`. This note identifies risks and suggests
experiments. It records no completed audit, new release gate or proof result.

The [full critique](#formal-methods-theater) by Hillel Wayne appears below.
The Gesso examples and recommendations are our own.

## A counterexample that passes the obvious checks

A counter starts at 50. Three machines may add positive integers while
the value stays between 3 and 100. Consider a faulty implementation in
which two machines read 50, compute new values locally and submit replacements.

| Event | Authoritative value | Durable successes |
| --- | ---: | --- |
| A and B read the same value | 50 | None |
| A adds 5 and receives success | 55 | A |
| B adds 7 using its earlier read and receives success | 57 | A, B |
| All three machines refresh | 57 | A, B |

The counter stayed in range, increased on each write and converged.
Every participant agrees on the wrong answer. The two accepted additions
require 62.

For an increment-only counter, check every committed history prefix.
The value must equal the initial value plus the sum of the amounts of
all distinct incorporated logical commands through that prefix. Also
check that every definitive success corresponds to an incorporation
of the same intent and that no intent incorporates twice. Retries keep
the same logical identity. A missing response leaves the caller uncertain.

Deriving the command history from the final counter value would make
the test circular. Drive the two reads behind a barrier, retain the
submitted intents and outcomes independently, then compare them with
the committed records and value at a consistent observation point.
An implementation that rejects a stale write can be safe. Exercise a
successful fresh attempt too, so rejecting everything cannot pass.

## Where the risk enters Gesso

### A correct checker can answer the wrong question

[Operation interface composition](../src/gesso/assurance/proof/operation_interface_composition.clj)
describes alternatives over shared state.
[Sequential composition](../src/gesso/assurance/proof/compose.clj) relates
two steps through an intermediate state. Neither result alone shows that
independent contracts can govern a single atomic change.

For a proposed intersection of transition graphs, test both an allowed
joint change and an impossible one. The [guarded replacement constructor](../src/gesso/assurance/transition.clj)
preserves fields in its declared projection outside its write set.
A component that omits a field from its projection says nothing about
that field. A component that explicitly preserves it constrains every
joint transition. Confusing those cases can forbid all legal writes
or permit a forbidden one. An empty transition relation makes every
step-preservation test pass vacuously.

Before generalizing this into a type library, show which invalid
composition it catches, which valid composition still runs, and which
existing checks it replaces. Calling evidence a type or invoking
Curry–Howard supplies no missing inference rule.

### A proof can lose contact with the installed application

Trace one HumanHelp Claim from the rendered control through the installed
handler to the actual guarded XTDB submission, command record and browser
result. Identify the exact step where each claimed property is enforced.
A proof about a model that assumes atomic exclusion cannot establish
that the installed writer protects the absence of a primary assignment.

Use the [Claim proof ledger](claim-proof-obligation-ledger.org) to identify
the original obligations. Check the stated coverage of the
[writer ingress audit](claim-writer-ingress-audit.org) before reusing its
conclusions. The [profile selection guide](claim-profile-selection.md)
explains how to enumerate jobs. Selection, execution and a passing result
are three separate facts.

### The implementation and its oracle can share a mistake

Generating a model and a runtime plan from one declaration limits drift.
If both translations omit Reassign, a checker might exhaust the smaller
model and faithfully prove the wrong operation family. Maintain an
independent inventory of required user actions. Remove Reassign from the
generated catalog as a negative control and verify that the omission is
caught. Have a reviewer read the actual proposition and a failing trace,
particularly when an AI wrote the implementation, translation and tests.

## Experiments worth running

These are proposed challenges. Pair each with an eligible success through
the same real boundary. Observe the intended failure independently.
A missing handler, broken fixture or timeout cannot count as detection.

| Property | Change one condition | What to observe |
| --- | --- | --- |
| At most one active primary assignment per Request | Race two eligible helpers after both see an open Request | Inspect RequestAssignment history and both command outcomes. A final card showing one name can hide two successes. |
| Membership is valid at incorporation | Revoke Membership after preparation and before the guarded decision | Check transaction ordering and actual writes. A hidden button says nothing about the writer. |
| Command history survives retries | Lose the response after C42 commits, reassign the Request, then retry C42 | Recover the permitted historical result without a second assignment or publication intent. Preserve the newer owner. |
| Retirement revokes installation rights | Replace a card, reuse its DOM ID and deliver the old callback after cancellation fails | Observe the replacement DOM and the separate command resolver. Reject the stale mutation while allowing authorized recovery. |
| One Refresh grant permits one logical read | Deliver a second advisory during Refresh | Count actual logical reads and inspect the remaining uncovered obligation. Never infer another grant from the advisory. |
| Conditional recovery makes progress | Crash after durable work is recorded and before dispatch | Restore the worker and observe discovery and completion under declared retry, retention and availability assumptions. One successful restart is a witness. |

Record which interleavings the model explores, which the harness forces
and which remain unexamined. Separate safety during failure from progress
after recovery. A board that requires explicit Refresh can remain stale
indefinitely if the user never requests it.

## Choosing the least costly useful check

- Use an ordinary test for a concrete decoder error or malformed input.
- Use generated examples for broad input coverage and shrinking.
- Use finite exploration when the risk lies in combinations of retries,
  crashes and schedules. Record bounds, exhaustion and excluded actions.
- Use induction when the claim covers arbitrary reachable histories.
  Identify initialization, every admitted step and the preservation argument.
- Exercise the installed browser, host and database when the claim depends
  on physical behavior. Measure cost under realistic workloads too.

Explain why the chosen method exposes a failure a simpler one would miss.
Compare candidate tools on the same defect. A Lean derivation, an Ansatz
check and a Recife run can answer different questions. A tool name alone
does not specify the property or its scope.

## What to include in a review

Use the existing review or evidence record. Six short answers are enough
to decide whether a stronger claim deserves further investigation.

1. **Intent.** What user-visible failure matters? Give one permitted history
   and one forbidden history that a human can distinguish.
2. **Claim.** State the property in plain language and identify its formal
   subject, quantifiers, bounds and omitted operations.
3. **Assumptions.** Who enforces each dependency? Consider competing writers,
   crash windows, authentication, delivery, retention and user action.
4. **Correspondence.** Which source, translation, installed artifact and
   physical observations connect the claim to the running application?
   Identify shared code between the implementation and its oracle.
5. **Reproduction.** Record revision, versions, command, inputs, actual
   result and counterexample or proof artifact. Run the check from a clean
   checkout. Report skipped, failed, incomplete and unexecuted work separately.
6. **Decision.** What did the adverse case expose? What remains possible?
   Keep a useful narrow result, close a concrete gap or remove machinery
   whose cost exceeds the assurance it provides.

---

## Formal Methods Theater

**Hillel Wayne** · [Original article on Buttondown](https://buttondown.com/hillelwayne/archive/formal-methods-theater/)

The following is the supplied text of Wayne’s critique, with spacing and
heading levels adjusted for this document.

> ### Signs you're just wasting everyone's time
>
> Formal methods is suddenly really hot, what with the AI labs proving [lots of C code](https://www.anthropic.com/research/formal-verification) and [changing mathematics as we know it](https://en.wikipedia.org/wiki/Alp%C3%B6ge%27s_proof_of_the_Riemann_hypothesis). Now that agents can handle the most hard-boring parts of formalization, everybody is trying to jump on the bandwagon and claim that they're now using formal methods to make their code correct.
>
> I'm rapidly seeing the appearance of what I call **formal methods theater**. Much like security theater is performative security without making software any more secure, formal methods theater is performative verification without making software any safer.
>
> In no particular order, some signs you *might* be doing formal methods theater:
>
> #### You use TLA+ and Lean for your formal verification without actually evaluating if they're the right tools for the job.
>
> I love TLA+ and built my career off it, but it's not the right tool for everything. When I see people writing specs in TLA+ that could have been done more easily in P or nuXmv or something else, I immediately worry that they don't know what tools are available and are just going with what an AI/the public said. Same goes with automatically defaulting to Lean, although there are fewer robust options in that space.
>
> #### FM doesn't help with what you're doing.
>
> I see this a lot with people "proving legal loopholes" or "proving that a bug exists". Then the proof is literally a reimplementation of the system in Lean along with the statement that `my_add(2,3) != 5`, therefore `my_add` is wrong. This is just laundering a unit test through formal methods.
>
> #### You can't read your own specification.
>
> AKA "you had an AI write the whole spec without human guidance." It's often okay to have AI do the heavy lifting, but if you can't even *read* the spec, you can't tell if the AI made any mistakes or captured your intent correctly.
>
> #### You can't answer the question "what if the spec doesn't match the code?"
>
> (Or, in the AI era, "what if the AI mistranslated the code into the spec/proof language?")
>
> It's okay for your answer to be "I thought about it and decided to leave it as a risk", because that at least means you thought about it. I'm talking more about people who haven't encountered the question at all, which means no exposure to FM outside of hype media.
>
> #### You don't know what properties you proved correct.
>
> Formal methods can *only* show that code conforms to a specification (or that code has specific properties). If you proved your code correct but can't describe what "correct" means, then you haven't done anything useful.
>
> #### You only have weak unit properties.
>
> By unit property I mean one that is basically trivially refutable by a single step, like "`IncCounter` never changes a counter by 2". I talk a bit more about these [here](https://buttondown.com/hillelwayne/archive/llms-are-bad-at-vibing-specifications/) (though I don't call them "units" and still struggle to find the right name).
>
> Learning to write good properties is a core skill everybody in FM has to learn, and AI is (as of today) still really bad at it. While having a few weak properties is common in beginner specs, having *tons* of weak unit properties is a surefire sign you outsourced everything to AI.
>
> #### You don't know the environmental assumptions your system requires for the proof to work.
>
> The fundamental equation of formal methods is `(Spec && Assumptions) => Properties`. We verify that *if* a system conforms to a specification, *and* environmental assumptions are true, *then* properties hold. As a simple example:
>
> ```
> def do_thing():
>     if thing_not_marked_done():
>         mark_thing_as_done()
>         actually_do_the_thing()
> ```
>
> Does this have properties "does thing at least once" and "does thing at most once"? Yes, *under the assumptions* that 1) only one `do_thing()` block can run at a time (no concurrency), and 2) `do_thing()` never crashes.
>
> I'm not asking people to make sure their code works under no assumptions, because that's impossible. I'm asking people to be clear about what assumptions they have. If they can't, then they don't actually know under what conditions their provably correct code is actually proven correct!
>
> #### You name-drop Curry-Howard for a language without dependent types.
>
> [Liam O'Connor explains this better than I could](https://liamoc.net/forest/loc-000S/).
>
> #### You didn't test the program that you've proven correct.
>
> Everyone who's serious about formal methods knows that proven-correct code can still have bugs in production:
>
> - Sometimes one of our core assumptions isn't true in practice.
> - Sometimes the specification you proved conformance for isn't actually the specification you needed.
> - Sometimes two things can be proven correct independently but interact in a broken way.
> - Sometimes the code is correct but unusable for some external reason, like being too slow.
>
> If you're not doing rigorous testing and review, then you shouldn't be skipping straight to formal methods.
>
> #### You believe you proved the code because you told the AI to prove your code correct and it came back saying it proved the code correct.
>
> This is an amalgamation of all the previous issues. You don't know what the spec is, you don't know the properties it proved, you don't know if it translated the spec correctly, you don't know what assumptions it made, etc. You have traded the problem of formalizing your software for the twin problems of AI correctness and AI alignment.
>
> For all you know, the AI took a single function out from deep in your code, encoded a unit test of that function into Lean, proved that one unit test passes for the code, and told you it "proved the code correct." Then you posted a 2,000-word puff piece online about how you solved message queueing forever.
>
> I've seen this way too many times.
>
> #### You present a proof that does not work or even compile because you haven't actually run the proof.
>
> Yes, this really happens.
>
> ### Don't overfit to this
>
> There are indicators of FM theater that aren't on this list, either because I can't think of them right now, because they're niche-specific, or because I need to keep some stuff out of the training set. And some of these can be done responsibly, *if you know formal methods well*. But odds are, if I see them in your spec, I'll assume you don't know formal methods well and are just performing for the Twitter audience.
