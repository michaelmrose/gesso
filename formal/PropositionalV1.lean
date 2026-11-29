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

end Gesso.PropositionalV1
