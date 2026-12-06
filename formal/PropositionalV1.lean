import Init

/-!
Independent abstract syntax and Boolean interpretation for Gesso's
propositional kernel v1. Atom identifiers are nominal, not truth claims.
The two mandatory children of each n-ary connective preserve minimum arity;
the ordered tail preserves duplicates and positions. The formal language
admits arbitrary finite tails. The executable source decoder must enforce
Gesso's additional arity, depth, node, typing and resource restrictions.
This file is a candidate formal model, not a production admission path.
-/
namespace Gesso.PropositionalV1

mutual
  inductive Formula where
    | top : Formula
    | bot : Formula
    | atom : Nat → Formula
    | neg : Formula → Formula
    | conj : Formula → Formula → Tail → Formula
    | disj : Formula → Formula → Tail → Formula
    | impl : Formula → Formula → Formula
  inductive Tail where
    | nil : Tail
    | cons : Formula → Tail → Tail
end

abbrev Valuation := Nat → Bool

-- One structural traversal of a tail computes both its conjunction and
-- disjunction. The empty tail has neutral values (true, false); it is not
-- itself a formula or an admitted zero-arity connective.
mutual
  def eval (v : Valuation) : Formula → Bool
    | .top => true
    | .bot => false
    | .atom id => v id
    | .neg p => !(eval v p)
    | .conj p q rest => eval v p && eval v q && (evalTail v rest).1
    | .disj p q rest => eval v p || eval v q || (evalTail v rest).2
    | .impl p q => !(eval v p) || eval v q
  def evalTail (v : Valuation) : Tail → Bool × Bool
    | .nil => (true, false)
    | .cons p rest =>
      let t := eval v p
      let r := evalTail v rest
      (t && r.1, t || r.2)
end

-- Closed reduction controls, deliberately including an opaque false atom,
-- ordered implications and a repeated child. These are not S0 theorems.
example : eval (fun _ => false) (.atom 0) = false := rfl
example : eval (fun _ => false) (.impl .top .bot) = false := rfl
example : eval (fun _ => false) (.impl .bot .top) = true := rfl
example : eval (fun _ => false) (.conj .top .top (.cons .bot .nil)) = false := rfl
example : eval (fun _ => false) (.disj .bot .bot (.cons .top .nil)) = true := rfl

-- Premise names are independent of atom names. A partial environment
-- distinguishes an absent name from a name bound to a false formula.
abbrev PremiseEnv := Nat → Option Formula

def tailList : Tail → List Formula
  | .nil => []
  | .cons p rest => p :: tailList rest

def operands (p q : Formula) (rest : Tail) : List Formula :=
  p :: q :: tailList rest

def SatisfiesPremises (v : Valuation) (Γ : PremiseEnv) : Prop :=
  ∀ id p, Γ id = some p → eval v p = true

def SatisfiesSources (v : Valuation) (sources : List Formula) : Prop :=
  ∀ p, p ∈ sources → eval v p = true

def Entails (Γ : PremiseEnv) (sources : List Formula) (goal : Formula) : Prop :=
  ∀ v : Valuation, SatisfiesPremises v Γ → SatisfiesSources v sources →
    eval v goal = true

-- A single local rule, not a derivation or an executable admission.
-- Premise introduction selects a named open assumption. Other constructors
-- express the ordered earlier-step formulas, not arbitrary extra premises.
-- The future S1 layer must establish exact inherited names, reference order,
-- reachability and the absence of unused declarations.
inductive Step (Γ : PremiseEnv) : List Formula → Formula → Prop where
  | premise (id : Nat) (p : Formula) (found : Γ id = some p) :
      Step Γ [] p
  | truthIntroduction : Step Γ [] .top
  | implicationReflexivity (p : Formula) : Step Γ [] (.impl p p)
  | conjunctionIntroduction (p q : Formula) (rest : Tail) :
      Step Γ (operands p q rest) (.conj p q rest)
  | conjunctionElimination (p q : Formula) (rest : Tail)
      (i : Fin (operands p q rest).length) :
      Step Γ [.conj p q rest] ((operands p q rest).get i)
  | implicationElimination (p q : Formula) :
      Step Γ [.impl p q, p] q
  | disjunctionIntroduction (p q : Formula) (rest : Tail)
      (i : Fin (operands p q rest).length) :
      Step Γ [(operands p q rest).get i] (.disj p q rest)

-- Candidate negative semantic control: every nominal atom has a valuation
-- making it false, even when its opaque application payload is meaningful.
-- The link from Step to Entails is the separate, still-open S0 theorem.
theorem atom_not_unconditional (id : Nat) :
    ¬ Entails (fun _ => none) [] (.atom id) := by
  intro h
  have impossible := h (fun _ => false)
    (by intro name p found; cases found)
    (by intro p member; cases member)
  change false = true at impossible
  cases impossible

-- These are the first two local S0 obligations. The premise proof
-- consumes precisely the named lookup witness; it does not prove p
-- independently of the environment or discharge that assumption.
theorem premise_introduction_sound (Γ : PremiseEnv) (id : Nat)
    (p : Formula) (found : Γ id = some p) : Entails Γ [] p :=
  fun _ satisfied _ => satisfied id p found

-- A missing or differently bound name cannot supply that witness, even
-- if the same formula occurs at some other name in the environment.
theorem absent_premise_lookup (Γ : PremiseEnv) (id : Nat) (p : Formula)
    (absent : Γ id = none) : ¬ (Γ id = some p) := by
  intro found
  rw [absent] at found
  cases found

theorem different_premise_lookup (Γ : PremiseEnv) (id : Nat) (p q : Formula)
    (bound : Γ id = some q) (different : p ≠ q) : ¬ (Γ id = some p) := by
  intro found
  exact different (Option.some.inj (found.symm.trans bound))

-- Truth needs neither a named premise nor a preceding formula. Keep
-- this stronger pointwise lemma explicit rather than using a vacuous
-- entailment from an inconsistent environment.
theorem truth_at (v : Valuation) : eval v .top = true := by
  simp [eval]

theorem truth_introduction_sound (Γ : PremiseEnv) : Entails Γ [] .top :=
  fun v _ _ => truth_at v

-- Concrete witnesses retain the difference between names and formulas.
example : Entails (fun i => if i = 1 then some (.atom 0) else none) [] (.atom 0) :=
  premise_introduction_sound (fun i => if i = 1 then some (.atom 0) else none)
    1 (.atom 0) rfl

example : ¬ ((fun i : Nat => if i = 1 then some (Formula.atom 0) else none) 0 =
    some (Formula.atom 0)) :=
  absent_premise_lookup (fun i => if i = 1 then some (.atom 0) else none)
    0 (.atom 0) rfl

example : ¬ ((fun _ : Nat => some Formula.bot) 0 = some Formula.top) :=
  different_premise_lookup (fun _ => some .bot) 0 .top .bot rfl
    (by intro h; cases h)

example : Entails (fun _ => none) [] .top := truth_introduction_sound (fun _ => none)

-- Reflexivity holds pointwise, independently of premises and sources.
theorem implication_reflexivity_at (v : Valuation) (p : Formula) :
    eval v (.impl p p) = true := by
  cases h : eval v p <;> simp [eval, h]

theorem implication_reflexivity_sound (Γ : PremiseEnv) (p : Formula) :
    Entails Γ [] (.impl p p) :=
  fun v _ _ => implication_reflexivity_at v p

-- Distinct nominal atoms admit a countervaluation to the stronger goal.
theorem distinct_atom_implication_not_unconditional (i j : Nat)
    (different : i ≠ j) :
    ¬ Entails (fun _ => none) [] (.impl (.atom i) (.atom j)) := by
  intro h
  have counter := h (fun k => if k = i then true else false)
    (by intro name p found; cases found)
    (by intro p member; cases member)
  simp [eval, Ne.symm different] at counter

example (v : Valuation) :
    eval v (.impl (.neg (.atom 0)) (.neg (.atom 0))) = true :=
  implication_reflexivity_at v (.neg (.atom 0))

example : Entails (fun _ => none) [] (.impl .bot .bot) :=
  implication_reflexivity_sound (fun _ => none) .bot

example : ¬ Entails (fun _ => none) [] (.impl (.atom 0) (.atom 1)) :=
  distinct_atom_implication_not_unconditional 0 1 (by decide)

-- Every member of the ordered tail must be true. Structural recursion
-- consumes one child at a time; the empty tail supplies the neutral true.
theorem conjunction_tail_at (v : Valuation) : (rest : Tail) →
    SatisfiesSources v (tailList rest) → (evalTail v rest).1 = true
  | .nil, _ => rfl
  | .cons p rest, satisfied => by
    have hp : eval v p = true := satisfied p (by simp [tailList])
    have hr := conjunction_tail_at v rest (fun q member =>
      satisfied q (by simp [tailList, member]))
    simp [evalTail, hp, hr]

theorem conjunction_introduction_sound (Γ : PremiseEnv)
    (p q : Formula) (rest : Tail) :
    Entails Γ (operands p q rest) (.conj p q rest) := by
  intro v _ satisfied
  have hp : eval v p = true := satisfied p (by simp [operands])
  have hq : eval v q = true := satisfied q (by simp [operands])
  have hr := conjunction_tail_at v rest (fun r member =>
    satisfied r (by simp [operands, member]))
  simp [eval, hp, hq, hr]

-- Leaving out even one tail child is not a sound generalization.
theorem missing_conjunct_not_entailed :
    ¬ Entails (fun _ => none) [.top, .top]
      (.conj .top .top (.cons (.atom 0) .nil)) := by
  intro h
  have counter := h (fun _ => false)
    (by intro name p found; cases found)
    (by intro p member; simp at member; subst p; rfl)
  change false = true at counter
  cases counter

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [p, q] (.conj p q .nil) :=
  conjunction_introduction_sound Γ p q .nil

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [p, q, p, q] (.conj p q (.cons p (.cons q .nil))) :=
  conjunction_introduction_sound Γ p q (.cons p (.cons q .nil))

-- Invert Boolean conjunction without assuming anything about atom truth.
theorem and_true_components (a b : Bool) (h : (a && b) = true) :
    a = true ∧ b = true := by
  cases a <;> cases b <;> simp_all

-- Converse of conjunction_tail_at: every tail member is true.
theorem conjunction_tail_members (v : Valuation) : (rest : Tail) →
    (evalTail v rest).1 = true → SatisfiesSources v (tailList rest)
  | .nil, _ => by intro p member; cases member
  | .cons p rest, truth => by
    change (eval v p && (evalTail v rest).1) = true at truth
    have parts := and_true_components _ _ truth
    intro r member
    simp only [tailList, List.mem_cons] at member
    cases member with
    | inl equal => rw [equal]; exact parts.1
    | inr later => exact conjunction_tail_members v rest parts.2 r later

theorem conjunction_members (v : Valuation) (p q : Formula) (rest : Tail)
    (truth : eval v (.conj p q rest) = true) :
    SatisfiesSources v (operands p q rest) := by
  change ((eval v p && eval v q) && (evalTail v rest).1) = true at truth
  have parts := and_true_components _ _ truth
  have heads := and_true_components _ _ parts.1
  intro r member
  simp only [operands, List.mem_cons] at member
  cases member with
  | inl equal => rw [equal]; exact heads.1
  | inr later =>
    cases later with
    | inl equal => rw [equal]; exact heads.2
    | inr tail => exact conjunction_tail_members v rest parts.2 r tail

theorem conjunction_elimination_sound (Γ : PremiseEnv)
    (p q : Formula) (rest : Tail) (i : Fin (operands p q rest).length) :
    Entails Γ [.conj p q rest] ((operands p q rest).get i) := by
  intro v _ satisfied
  have truth := satisfied (.conj p q rest) (by simp)
  exact conjunction_members v p q rest truth _ (List.get_mem _ _)

-- The exclusive upper bound cannot be represented by a valid index.
theorem conjunction_index_at_length_impossible (p q : Formula) (rest : Tail) :
    ¬ ∃ i : Fin (operands p q rest).length,
      i.val = (operands p q rest).length := by
  intro h
  obtain ⟨i, equal⟩ := h
  exact (Nat.ne_of_lt i.isLt) equal

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [.conj p q (.cons p .nil)] p :=
  conjunction_elimination_sound Γ p q (.cons p .nil) ⟨0, by change 0 < 3; decide⟩

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [.conj p q (.cons p .nil)] p :=
  conjunction_elimination_sound Γ p q (.cons p .nil) ⟨2, by change 2 < 3; decide⟩

-- Modus ponens needs both the implication and its exact antecedent.
-- No assumption on the structure of either formula is necessary.
theorem implication_elimination_at (v : Valuation) (p q : Formula)
    (implication : eval v (.impl p q) = true)
    (antecedent : eval v p = true) : eval v q = true := by
  simpa [eval, antecedent] using implication

theorem implication_elimination_sound (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [.impl p q, p] q := by
  intro v _ satisfied
  exact implication_elimination_at v p q
    (satisfied (.impl p q) (by simp)) (satisfied p (by simp))

-- Semantic entailment is insensitive to permutations of sources, but
-- Step encodes the ordered implication and antecedent reference slots.
example (Γ : PremiseEnv) (p q : Formula) : Entails Γ [p, .impl p q] q := by
  intro v _ satisfied
  exact implication_elimination_at v p q
    (satisfied (.impl p q) (by simp)) (satisfied p (by simp))

example : ¬ Step (fun _ => none)
    [.atom 0, .impl (.atom 0) (.atom 1)] (.atom 1) := by
  -- Generalize the dependent indices before eliminating the witness.
  -- The two original sources and the original goal remain fixed by equality.
  have impossible (sources : List Formula) (goal : Formula)
      (step : Step (fun _ => none) sources goal) :
      sources = [.atom 0, .impl (.atom 0) (.atom 1)] → goal = .atom 1 → False := by
    intro sourceEq goalEq
    cases step <;> simp_all [operands]
  intro step
  exact impossible _ _ step rfl rfl

-- The implication alone can hold when its consequent is false.
theorem implication_without_antecedent_not_entailed :
    ¬ Entails (fun _ => none) [.impl .bot .bot] .bot := by
  intro h
  have counter := h (fun _ => false)
    (by intro name p found; cases found)
    (by intro p member; simp at member; subst p; rfl)
  change false = true at counter
  cases counter

example (Γ : PremiseEnv) (p : Formula) :
    Entails Γ [.impl p (.neg p), p] (.neg p) :=
  implication_elimination_sound Γ p (.neg p)

-- One true member suffices, regardless of the other tail evaluations.
theorem disjunction_tail_member (v : Valuation) : (rest : Tail) →
    (r : Formula) → r ∈ tailList rest → eval v r = true →
    (evalTail v rest).2 = true
  | .nil, _, member, _ => by cases member
  | .cons p rest, r, member, truth => by
    simp only [tailList, List.mem_cons] at member
    cases member with
    | inl equal =>
      have hp : eval v p = true := by rw [← equal]; exact truth
      simp [evalTail, hp]
    | inr later =>
      have hr := disjunction_tail_member v rest r later truth
      simp [evalTail, hr]

theorem disjunction_member_at (v : Valuation) (p q : Formula) (rest : Tail)
    (r : Formula) (member : r ∈ operands p q rest)
    (truth : eval v r = true) : eval v (.disj p q rest) = true := by
  simp only [operands, List.mem_cons] at member
  cases member with
  | inl equal =>
    have hp : eval v p = true := by rw [← equal]; exact truth
    simp [eval, hp]
  | inr later =>
    cases later with
    | inl equal =>
      have hq : eval v q = true := by rw [← equal]; exact truth
      simp [eval, hq]
    | inr tail =>
      have hr := disjunction_tail_member v rest r tail truth
      simp [eval, hr]

theorem disjunction_introduction_sound (Γ : PremiseEnv)
    (p q : Formula) (rest : Tail) (i : Fin (operands p q rest).length) :
    Entails Γ [(operands p q rest).get i] (.disj p q rest) := by
  intro v _ satisfied
  exact disjunction_member_at v p q rest ((operands p q rest).get i)
    (List.get_mem _ i) (satisfied _ (by simp))

-- A true source unrelated to the operands is insufficient.
theorem unrelated_source_not_disjunction :
    ¬ Entails (fun _ => none) [.top] (.disj .bot .bot .nil) := by
  intro h
  have counter := h (fun _ => false)
    (by intro name p found; cases found)
    (by intro p member; simp at member; subst p; rfl)
  change false = true at counter
  cases counter

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [p] (.disj p q (.cons p .nil)) :=
  disjunction_introduction_sound Γ p q (.cons p .nil) ⟨0, by change 0 < 3; decide⟩

example (Γ : PremiseEnv) (p q : Formula) :
    Entails Γ [p] (.disj p q (.cons p .nil)) :=
  disjunction_introduction_sound Γ p q (.cons p .nil) ⟨2, by change 2 < 3; decide⟩

-- S1 ordered layer. Step identifiers are nominal, not positions or atom
-- names. Only the already checked prefix is available for source lookup.
structure ProofLine where
  id : Nat
  references : List Nat
  conclusion : Formula

def lookupEarlier : List ProofLine → Nat → Option Formula
  | [], _ => none
  | line :: rest, id =>
    if line.id = id then some line.conclusion else lookupEarlier rest id

-- Preserve source order and multiplicity; a missing reference fails the
-- entire lookup rather than dropping a source or substituting a formula.
def resolveEarlier (priorLines : List ProofLine) : List Nat → Option (List Formula)
  | [] => some []
  | id :: ids =>
    match lookupEarlier priorLines id, resolveEarlier priorLines ids with
    | some p, some ps => some (p :: ps)
    | _, _ => none

-- Append exactly one checked local inference. Freshness rejects duplicate
-- identifiers, while prefix-only resolution excludes self and forward
-- references regardless of the numeric order of the identifiers.
inductive CheckedPrefix (Γ : PremiseEnv) : List ProofLine → Prop where
  | empty : CheckedPrefix Γ []
  | extend (priorLines : List ProofLine) (line : ProofLine) (sources : List Formula)
      (prior : CheckedPrefix Γ priorLines)
      (fresh : lookupEarlier priorLines line.id = none)
      (resolved : resolveEarlier priorLines line.references = some sources)
      (localStep : Step Γ sources line.conclusion) :
      CheckedPrefix Γ (priorLines ++ [line])

-- This is only the ordered/local layer of S1 acceptance. The next layer
-- must retain exact named premise uses and impose reachability and exact
-- premise coverage; an unused earlier line is not yet excluded here.
def SelectedDerivation (Γ : PremiseEnv) (lines : List ProofLine)
    (goal : Formula) : Prop :=
  ∃ priorLines line, lines = priorLines ++ [line] ∧
    CheckedPrefix Γ lines ∧ line.conclusion = goal

-- Nominal identifiers need not increase with the order of execution.
private def orderedFirst : ProofLine := ⟨9, [], .top⟩
private def orderedSecond : ProofLine := ⟨2, [], .impl .top .top⟩
private def orderedFinal : ProofLine := ⟨1, [2, 9], .top⟩

example : resolveEarlier [orderedFirst, orderedSecond] [2, 9, 2] =
    some [.impl .top .top, .top, .impl .top .top] := rfl
example : resolveEarlier [orderedFirst] [2, 9] = none := rfl
example : resolveEarlier [orderedFirst, orderedSecond] [1] = none := rfl
example : lookupEarlier [orderedFirst] 9 = some .top := rfl

example : SelectedDerivation (fun _ => none)
    [orderedFirst, orderedSecond, orderedFinal] .top := by
  refine ⟨[orderedFirst, orderedSecond], orderedFinal, rfl, ?_, rfl⟩
  exact CheckedPrefix.extend [orderedFirst, orderedSecond] orderedFinal
    [.impl .top .top, .top]
    (CheckedPrefix.extend [orderedFirst] orderedSecond []
      (CheckedPrefix.extend [] orderedFirst [] CheckedPrefix.empty rfl rfl
        Step.truthIntroduction) rfl rfl (Step.implicationReflexivity .top))
    rfl rfl (Step.implicationElimination .top .top)

example (Γ : PremiseEnv) (goal : Formula) : ¬ SelectedDerivation Γ [] goal := by
  intro accepted
  obtain ⟨_, _, equal, _, _⟩ := accepted
  have lengths := congrArg List.length equal
  simp at lengths

-- S1 tracked layer: explicitly identify the direct named premise.
-- A non-premise step cannot silently use a named assumption.
def ExactLocalStep (Γ : PremiseEnv) (direct : Option Nat)
    (sources : List Formula) (goal : Formula) : Prop :=
  match direct with
  | none => Step (fun _ => none) sources goal
  | some id => sources = [] ∧ Γ id = some goal

structure TrackedLine where
  line : ProofLine
  direct : Option Nat
  inherited : List Nat
  reached : List Nat

def lookupTracked : List TrackedLine → Nat → Option TrackedLine
  | [], _ => none
  | entry :: rest, id =>
    if entry.line.id = id then some entry else lookupTracked rest id

def resolveTracked (priorLines : List TrackedLine) : List Nat → Option (List TrackedLine)
  | [] => some []
  | id :: ids =>
    match lookupTracked priorLines id, resolveTracked priorLines ids with
    | some entry, some entries => some (entry :: entries)
    | _, _ => none

-- Lists encode union extensionally by membership. Repeated references
-- repeat witnesses but cannot create new names or reached steps.
def inheritedNames (direct : Option Nat) (sources : List TrackedLine) : List Nat :=
  (match direct with | none => [] | some id => [id]) ++
    sources.flatMap (fun entry => entry.inherited)

def reachedNames (id : Nat) (sources : List TrackedLine) : List Nat :=
  id :: sources.flatMap (fun entry => entry.reached)

inductive CheckedTrackedPrefix (Γ : PremiseEnv) : List TrackedLine → Prop where
  | empty : CheckedTrackedPrefix Γ []
  | extend (priorLines : List TrackedLine) (entry : TrackedLine) (sources : List TrackedLine)
      (prior : CheckedTrackedPrefix Γ priorLines)
      (fresh : lookupTracked priorLines entry.line.id = none)
      (resolved : resolveTracked priorLines entry.line.references = some sources)
      (localStep : ExactLocalStep Γ entry.direct
        (sources.map (fun source => source.line.conclusion)) entry.line.conclusion)
      (inherited : entry.inherited = inheritedNames entry.direct sources)
      (reached : entry.reached = reachedNames entry.line.id sources) :
      CheckedTrackedPrefix Γ (priorLines ++ [entry])

def ExactPremiseCoverage (Γ : PremiseEnv) (entry : TrackedLine) : Prop :=
  ∀ id, id ∈ entry.inherited ↔ ∃ p, Γ id = some p

def ExactReachability (lines : List TrackedLine) (entry : TrackedLine) : Prop :=
  ∀ id, id ∈ entry.reached ↔ ∃ prior ∈ lines, prior.line.id = id

-- Stronger than the ordered/local model; no decoder or executable
-- correspondence is asserted here.
def AcceptedDerivation (Γ : PremiseEnv) (lines : List TrackedLine)
    (goal : Formula) : Prop :=
  ∃ priorLines entry, lines = priorLines ++ [entry] ∧
    CheckedTrackedPrefix Γ lines ∧ entry.line.conclusion = goal ∧
    ExactPremiseCoverage Γ entry ∧ ExactReachability lines entry

private def namedFirst : TrackedLine := ⟨⟨9, [], .atom 0⟩, some 4, [4], [9]⟩
private def namedSecond : TrackedLine := ⟨⟨2, [], .atom 0⟩, some 5, [5], [2]⟩
private def namedFinal : TrackedLine :=
  ⟨⟨1, [9, 2, 9], .conj (.atom 0) (.atom 0) (.cons (.atom 0) .nil)⟩,
    none, [4, 5, 4], [1, 9, 2, 9]⟩
private def namedEnv : PremiseEnv :=
  fun id => if id = 4 ∨ id = 5 then some (.atom 0) else none

example : inheritedNames none [namedFirst, namedSecond, namedFirst] = [4, 5, 4] := rfl
example : reachedNames 1 [namedFirst, namedSecond, namedFirst] = [1, 9, 2, 9] := rfl
example : resolveTracked [namedFirst] [9, 2] = none := rfl
example : CheckedTrackedPrefix namedEnv [namedFirst, namedSecond, namedFinal] := by
  exact CheckedTrackedPrefix.extend [namedFirst, namedSecond] namedFinal
    [namedFirst, namedSecond, namedFirst]
    (CheckedTrackedPrefix.extend [namedFirst] namedSecond []
      (CheckedTrackedPrefix.extend [] namedFirst [] CheckedTrackedPrefix.empty
        rfl rfl ⟨rfl, rfl⟩ rfl rfl) rfl rfl ⟨rfl, rfl⟩ rfl rfl)
    rfl rfl (Step.conjunctionIntroduction (.atom 0) (.atom 0) (.cons (.atom 0) .nil)) rfl rfl

example : ¬ ExactPremiseCoverage namedEnv namedFirst := by
  intro coverage
  have used := (coverage 5).2 ⟨.atom 0, rfl⟩
  simp [namedFirst] at used

example : ¬ ExactReachability [namedFirst, namedSecond] namedSecond := by
  intro coverage
  have reached := (coverage 9).2 ⟨namedFirst, by simp, rfl⟩
  simp [namedSecond] at reached

-- S0: every inhabitant of the local Step judgment preserves truth.
-- Deliberately exhaustive: a new constructor or an omitted case must
-- leave an unsolved goal in the independent Lean build.
theorem step_sound (Γ : PremiseEnv) {sources : List Formula} {goal : Formula}
    (step : Step Γ sources goal) : Entails Γ sources goal := by
  cases step with
  | premise id p found => exact premise_introduction_sound Γ id _ found
  | truthIntroduction => exact truth_introduction_sound Γ
  | implicationReflexivity p => exact implication_reflexivity_sound Γ p
  | conjunctionIntroduction p q rest => exact conjunction_introduction_sound Γ p q rest
  | conjunctionElimination p q rest i => exact conjunction_elimination_sound Γ p q rest i
  | implicationElimination p q => exact implication_elimination_sound Γ p _
  | disjunctionIntroduction p q rest i => exact disjunction_introduction_sound Γ p q rest i

-- S1 prefix extension: truth is conditional only on the names inherited
-- by the line, not on satisfaction of unrelated declared assumptions.
def SatisfiesInherited (Γ : PremiseEnv) (v : Valuation) (names : List Nat) : Prop :=
  ∀ id p, id ∈ names → Γ id = some p → eval v p = true

def TrackedLineSound (Γ : PremiseEnv) (entry : TrackedLine) : Prop :=
  ∀ v, SatisfiesInherited Γ v entry.inherited → eval v entry.line.conclusion = true

theorem lookupTracked_member (priorLines : List TrackedLine) (id : Nat)
    (entry : TrackedLine) (found : lookupTracked priorLines id = some entry) :
    entry ∈ priorLines := by
  induction priorLines with
  | nil => simp [lookupTracked] at found
  | cons first rest ih =>
    by_cases same : first.line.id = id
    · simp [lookupTracked, same] at found
      subst entry
      exact List.mem_cons_self
    · have later : lookupTracked rest id = some entry := by
        simpa [lookupTracked, same] using found
      exact List.mem_cons_of_mem first (ih later)

theorem resolveTracked_members (priorLines : List TrackedLine) (ids : List Nat)
    (sources : List TrackedLine) (resolved : resolveTracked priorLines ids = some sources) :
    ∀ entry ∈ sources, entry ∈ priorLines := by
  induction ids generalizing sources with
  | nil =>
    simp [resolveTracked] at resolved
    subst sources
    intro entry member
    cases member
  | cons id rest ih =>
    cases found : lookupTracked priorLines id with
    | none => simp [resolveTracked, found] at resolved
    | some first =>
      cases later : resolveTracked priorLines rest with
      | none => simp [resolveTracked, found, later] at resolved
      | some tail =>
        simp [resolveTracked, found, later] at resolved
        subst sources
        intro entry member
        simp only [List.mem_cons] at member
        rcases member with equal | member
        · subst entry
          exact lookupTracked_member priorLines id first found
        · exact ih tail later entry member

-- The predecessor's assumptions are a subset of the new line's union.
theorem inherited_source_member (direct : Option Nat) (sources : List TrackedLine)
    (source : TrackedLine) (member : source ∈ sources) (id : Nat)
    (used : id ∈ source.inherited) : id ∈ inheritedNames direct sources := by
  unfold inheritedNames
  exact List.mem_append.mpr (Or.inr (List.mem_flatMap.mpr ⟨source, member, used⟩))

theorem inherited_source_satisfied (Γ : PremiseEnv) (v : Valuation)
    (direct : Option Nat) (sources : List TrackedLine) (source : TrackedLine)
    (member : source ∈ sources)
    (satisfied : SatisfiesInherited Γ v (inheritedNames direct sources)) :
    SatisfiesInherited Γ v source.inherited := by
  intro id p used found
  exact satisfied id p (inherited_source_member direct sources source member id used) found

-- Induction over the checked prefix will supply priorSound in S1's next
-- theorem. No truth of a later, unreferenced or unrelated premise is needed.
theorem prefix_extension_sound (Γ : PremiseEnv) (priorLines : List TrackedLine)
    (entry : TrackedLine) (sources : List TrackedLine)
    (priorSound : ∀ source ∈ priorLines, TrackedLineSound Γ source)
    (resolved : resolveTracked priorLines entry.line.references = some sources)
    (localStep : ExactLocalStep Γ entry.direct
      (sources.map (fun source => source.line.conclusion)) entry.line.conclusion)
    (inherited : entry.inherited = inheritedNames entry.direct sources) :
    TrackedLineSound Γ entry := by
  intro v satisfied
  rw [inherited] at satisfied
  have sourceTruth : SatisfiesSources v (sources.map (fun source => source.line.conclusion)) := by
    intro p member
    obtain ⟨source, inSources, equal⟩ := List.mem_map.mp member
    rw [← equal]
    exact priorSound source (resolveTracked_members priorLines entry.line.references sources
      resolved source inSources) v
      (inherited_source_satisfied Γ v entry.direct sources source inSources satisfied)
  cases directEq : entry.direct
  case none =>
    have step : Step (fun _ => none) (sources.map (fun source => source.line.conclusion))
        entry.line.conclusion := by simpa [ExactLocalStep, directEq] using localStep
    exact step_sound (fun _ => none) step v (by intro id p found; cases found) sourceTruth
  case some id =>
    have direct : sources.map (fun source => source.line.conclusion) = [] ∧
        Γ id = some entry.line.conclusion := by
      simpa [ExactLocalStep, directEq] using localStep
    exact satisfied id entry.line.conclusion (by simp [inheritedNames, directEq]) direct.2

-- A false, unrelated binding does not invalidate the inherited premise.
private def splitEnv : PremiseEnv := fun id =>
  if id = 4 then some (.atom 0) else if id = 5 then some (.atom 1) else none

example : SatisfiesInherited splitEnv (fun i => i == 0) [4] := by
  intro id p member found
  simp at member
  subst id
  simp [splitEnv] at found
  subst p
  rfl

example : ¬ SatisfiesPremises (fun i => i == 0) splitEnv := by
  intro satisfied
  have impossible := satisfied 5 (.atom 1) rfl
  change false = true at impossible
  cases impossible

-- S1 induction over the checked-prefix judgment, not a bounded list of
-- derivations. Every old member keeps its own inherited assumptions;
-- only the appended member needs the prefix extension lemma.
theorem checked_tracked_prefix_sound (Γ : PremiseEnv) (lines : List TrackedLine)
    (checked : CheckedTrackedPrefix Γ lines) :
    ∀ entry ∈ lines, TrackedLineSound Γ entry := by
  induction checked with
  | empty =>
    intro entry member
    cases member
  | extend priorLines entry sources prior fresh resolved localStep inherited reached ih =>
    intro candidate member
    rcases List.mem_append.mp member with old | added
    · exact ih candidate old
    · have equal : candidate = entry := by simpa using added
      subst candidate
      exact prefix_extension_sound Γ priorLines entry sources ih resolved localStep inherited

-- Acceptance retains exact coverage, even though truth of a checked
-- line does not need the stronger whole-derivation coverage conditions.
theorem accepted_derivation_lines_sound (Γ : PremiseEnv) (lines : List TrackedLine)
    (goal : Formula) (accepted : AcceptedDerivation Γ lines goal) :
    ∀ entry ∈ lines, TrackedLineSound Γ entry := by
  obtain ⟨_, _, _, checked, _, _, _⟩ := accepted
  exact checked_tracked_prefix_sound Γ lines checked

-- A reached identifier has an actual checked line and its inherited
-- premise theorem; a reached list alone cannot establish this fact.
theorem reached_line_sound (Γ : PremiseEnv) (lines : List TrackedLine)
    (final : TrackedLine) (checked : CheckedTrackedPrefix Γ lines)
    (reached : ExactReachability lines final) (id : Nat)
    (member : id ∈ final.reached) :
    ∃ entry ∈ lines, entry.line.id = id ∧ TrackedLineSound Γ entry := by
  obtain ⟨entry, inLines, equal⟩ := (reached id).1 member
  exact ⟨entry, inLines, equal, checked_tracked_prefix_sound Γ lines checked entry inLines⟩

-- Exact coverage identifies the final inherited assumptions with the
-- declared environment, without erasing names that share a formula.
theorem exact_premise_satisfaction (Γ : PremiseEnv) (entry : TrackedLine)
    (coverage : ExactPremiseCoverage Γ entry) (v : Valuation) :
    SatisfiesInherited Γ v entry.inherited ↔ SatisfiesPremises v Γ := by
  constructor
  · intro inherited id p found
    exact inherited id p ((coverage id).2 ⟨p, found⟩) found
  · intro declared id p _ found
    exact declared id p found

-- S1: an arbitrary accepted finite derivation entails its selected goal
-- under exactly the declared assumptions, with no external source lines.
theorem accepted_derivation_sound (Γ : PremiseEnv) (lines : List TrackedLine)
    (goal : Formula) (accepted : AcceptedDerivation Γ lines goal) :
    Entails Γ [] goal := by
  obtain ⟨_, final, equal, checked, goalEqual, coverage, _⟩ := accepted
  have member : final ∈ lines := by rw [equal]; simp
  have sound := checked_tracked_prefix_sound Γ lines checked final member
  intro v declared _
  rw [← goalEqual]
  exact sound v ((exact_premise_satisfaction Γ final coverage v).2 declared)

-- Entailment does not imply the existence of a satisfying valuation.
-- This separate predicate cannot be obtained from S1 alone.
def HasPremiseWitness (Γ : PremiseEnv) : Prop :=
  ∃ v, SatisfiesPremises v Γ

theorem accepted_derivation_witness (Γ : PremiseEnv) (lines : List TrackedLine)
    (goal : Formula) (accepted : AcceptedDerivation Γ lines goal)
    (witness : HasPremiseWitness Γ) :
    ∃ v, SatisfiesPremises v Γ ∧ eval v goal = true := by
  obtain ⟨v, satisfied⟩ := witness
  exact ⟨v, satisfied, accepted_derivation_sound Γ lines goal accepted v satisfied
    (by intro p member; cases member)⟩

-- Atom 0 abstracts the Claim guard, without interpreting its payload.
private def guardEnv : PremiseEnv := fun id => if id = 4 then some (.atom 0) else none
private def guardLine : TrackedLine := ⟨⟨9, [], .atom 0⟩, some 4, [4], [9]⟩

example : HasPremiseWitness guardEnv := by
  refine ⟨fun _ => true, ?_⟩
  intro id p found
  by_cases same : id = 4
  · simp [guardEnv, same] at found
    subst p
    rfl
  · simp [guardEnv, same] at found

example : AcceptedDerivation guardEnv [guardLine] (.atom 0) := by
  refine ⟨[], guardLine, rfl, ?_, rfl, ?_, ?_⟩
  · exact CheckedTrackedPrefix.extend [] guardLine [] CheckedTrackedPrefix.empty
      rfl rfl ⟨rfl, rfl⟩ rfl rfl
  · intro id
    by_cases same : id = 4 <;> simp [guardLine, guardEnv, same]
  · intro id
    simp [guardLine, eq_comm]

private def contradictoryEnv : PremiseEnv := fun id =>
  if id = 4 then some (.atom 0) else if id = 5 then some (.neg (.atom 0)) else none

theorem contradictory_env_no_witness : ¬ HasPremiseWitness contradictoryEnv := by
  intro witness
  obtain ⟨v, satisfied⟩ := witness
  have positive := satisfied 4 (.atom 0) rfl
  have negative := satisfied 5 (.neg (.atom 0)) rfl
  change v 0 = true at positive
  simp [eval, positive] at negative

-- A contradictory environment entails a goal vacuously; this does not
-- supply an application witness or discharge either premise.
example : Entails contradictoryEnv [] (.atom 0) :=
  fun _ satisfied _ => satisfied 4 (.atom 0) rfl

end Gesso.PropositionalV1
