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

end Gesso.PropositionalV1
