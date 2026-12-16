module

public import Mathlib.Algebra.Ring.Defs
public import Mathlib.Order.Lattice
public import Mathlib.Order.BoundedOrder.Basic
public import Mathlib.Data.Fintype.Basic

/-!
# Variances (Hagino, Section 2.1)

The four variances of Hagino's functorial calculus:
`+` (covariance), `−` (contravariance), `⊥` (free variance: the functor does not depend on the
argument) and `⊤` (fixed variance: the functor is defined on objects only).

* `Var.mul` is the monoid operation `•` of Def 2.1.3 (composition of variances).
* `≤` is the partial order `⊑` of Def 2.1.6: `⊥ ⊑ + ⊑ ⊤` and `⊥ ⊑ − ⊑ ⊤`.
* `⊔` is the least upper bound used in Def 2.1.14.

Footnote 1 of Section 2.1 observes that `Var` is a commutative semiring with `⊔` as addition and
`•` as multiplication. We register this as a `CommSemiring` instance, so that varities of composed
functors are computed by Mathlib's vector–matrix product `Matrix.vecMul`. In this semiring
`0 = ⊥`, `1 = +` and `a + b = a ⊔ b`.
-/

@[expose] public section

namespace CPL

/-- Hagino, Def 2.1.1: the set of variances. -/
inductive Var : Type
  /-- `+`: covariance. -/
  | pos
  /-- `−`: contravariance. -/
  | neg
  /-- `⊥`: free variance (the functor does not depend on the argument). -/
  | free
  /-- `⊤`: fixed variance (the functor acts on objects only). -/
  | fixed
  deriving DecidableEq, Repr

namespace Var

instance : Fintype Var where
  elems := {pos, neg, free, fixed}
  complete := fun v => by cases v <;> decide

/-- Hagino, Def 2.1.3: the monoid operation `•` on variances. -/
def mul : Var → Var → Var
  | free, _ => free
  | _, free => free
  | fixed, _ => fixed
  | _, fixed => fixed
  | pos, v => v
  | neg, pos => neg
  | neg, neg => pos

/-- The least upper bound `⊔` for the order `⊑` of Def 2.1.6. -/
def sup : Var → Var → Var
  | free, v => v
  | v, free => v
  | pos, pos => pos
  | neg, neg => neg
  | _, _ => fixed

/-- The greatest lower bound for the order `⊑` of Def 2.1.6. -/
def inf : Var → Var → Var
  | fixed, v => v
  | v, fixed => v
  | pos, pos => pos
  | neg, neg => neg
  | _, _ => free

/-- Hagino, Def 2.1.6: the partial order `⊑`, with `⊥ ⊑ + ⊑ ⊤` and `⊥ ⊑ − ⊑ ⊤`. -/
def le (u v : Var) : Prop := sup u v = v

instance : DecidableRel le := fun u v => inferInstanceAs (Decidable (sup u v = v))

instance : Lattice Var where
  le := le
  le_refl := by decide
  le_trans := by decide
  le_antisymm := by decide
  sup := sup
  le_sup_left := by decide
  le_sup_right := by decide
  sup_le := by decide
  inf := inf
  inf_le_left := by decide
  inf_le_right := by decide
  le_inf := by decide

instance : DecidableLE Var := fun u v => inferInstanceAs (Decidable (le u v))

instance : BoundedOrder Var where
  top := fixed
  le_top := by decide
  bot := free
  bot_le := by decide

/-- Footnote 1 of Hagino, Section 2.1: `Var` is a commutative semiring with `⊔` as addition
and `•` as multiplication. -/
instance : CommSemiring Var where
  add := sup
  add_assoc := by decide
  zero := free
  zero_add := by decide
  add_zero := by decide
  add_comm := by decide
  mul := mul
  left_distrib := by decide
  right_distrib := by decide
  zero_mul := by decide
  mul_zero := by decide
  mul_assoc := by decide
  one := pos
  one_mul := by decide
  mul_one := by decide
  mul_comm := by decide
  nsmul := fun n v => if n = 0 then free else v
  nsmul_zero := by decide
  nsmul_succ := by intro n v; cases n <;> cases v <;> rfl

theorem zero_def : (0 : Var) = free := rfl
theorem one_def : (1 : Var) = pos := rfl
@[simp] theorem bot_def : (⊥ : Var) = free := rfl
@[simp] theorem top_def : (⊤ : Var) = fixed := rfl
theorem add_def (u v : Var) : u + v = u ⊔ v := rfl
theorem mul_def (u v : Var) : u * v = mul u v := rfl

/-- In `Var`, addition is the join `⊔` of the order `⊑`. -/
@[simp] theorem add_eq_sup (u v : Var) : u + v = u ⊔ v := rfl

/-- Hagino, Def 2.1.3: `(Var, •)` is a commutative monoid with unit `+`
(stated through the `CommSemiring` instance). -/
example : CommMonoid Var := inferInstance

/-- `•` is monotone in each argument (used for Lemma 2.1.15 (1): `u ⊑ v → u • w ⊑ v • w`). -/
theorem mul_le_mul_right' {u v : Var} (h : u ≤ v) (w : Var) : u * w ≤ v * w := by
  revert u v w; decide

theorem mul_le_mul_left' {u v : Var} (h : u ≤ v) (w : Var) : w * u ≤ w * v := by
  revert u v w; decide

/-- `− • −  = +`: contravariance twice is covariance. -/
@[simp] theorem neg_mul_neg : neg * neg = pos := rfl

/-- Collapse a variance to `⊤` or `⊥`: `⊤` stays, everything else becomes `⊥`. An argument of
fixed variance only sees the `⊤` positions of the functor it is applied to: `C^{collapse v}` is
the discrete part of `C^v` (Def 2.1.9, `F^⊤`). -/
def collapse : Var → Var
  | fixed => fixed
  | _ => free

theorem collapse_le (v : Var) : collapse v ≤ v := by revert v; decide

theorem collapse_mono {u v : Var} (h : u ≤ v) : collapse u ≤ collapse v := by revert u v; decide

theorem le_of_pos_mul_le {a b : Var} (h : pos * a ≤ b) : a ≤ b := by revert a b; decide

theorem le_neg_mul_of_neg_mul_le {a b : Var} (h : neg * a ≤ b) : a ≤ neg * b := by
  revert a b; decide

theorem le_collapse_of_fixed_mul_le {a b : Var} (h : fixed * a ≤ b) : a ≤ collapse b := by
  revert a b; decide

theorem neg_mul_le_collapse_of_fixed_mul_le {a b : Var} (h : fixed * a ≤ b) :
    neg * a ≤ collapse b := by
  revert a b; decide

theorem collapse_mul_le {a b c : Var} (h : a * b ≤ c) : collapse a * b ≤ collapse c := by
  revert a b c; decide

theorem collapse_neg_mul_le (v : Var) : collapse (neg * v) ≤ neg * collapse v := by
  revert v; decide

theorem le_neg_mul_collapse_of_fixed_mul_le {a b : Var} (h : fixed * a ≤ b) :
    a ≤ neg * collapse b := by
  revert a b; decide

theorem neg_mul_neg_mul_le (v : Var) : neg * (neg * v) ≤ v := by revert v; decide

theorem le_neg_mul_neg_mul (v : Var) : v ≤ neg * (neg * v) := by revert v; decide

end Var

/-! ### Direction of a morphism of variance `v` -/

/-- `e : K →ᵛ L` (Def 2.4.5 (5)) is a morphism `K → L` for `v = +, ⊥, ⊤` and `L → K` for `v = −`:
`v.src K L` is its domain. -/
def Var.src {α : Type*} : Var → α → α → α
  | .neg, _, L => L
  | _, K, _ => K

/-- `e : K →ᵛ L` (Def 2.4.5 (5)) is a morphism `K → L` for `v = +, ⊥, ⊤` and `L → K` for `v = −`:
`v.tgt K L` is its codomain. -/
def Var.tgt {α : Type*} : Var → α → α → α
  | .neg, K, _ => K
  | _, _, L => L

theorem Var.src_map {α β : Type*} (f : α → β) (v : Var) (a b : α) :
    f (v.src a b) = v.src (f a) (f b) := by
  cases v <;> rfl

theorem Var.tgt_map {α β : Type*} (f : α → β) (v : Var) (a b : α) :
    f (v.tgt a b) = v.tgt (f a) (f b) := by
  cases v <;> rfl

@[simp] theorem Var.src_self {α : Type*} (v : Var) (a : α) : v.src a a = a := by
  cases v <;> rfl

@[simp] theorem Var.tgt_self {α : Type*} (v : Var) (a : α) : v.tgt a a = a := by
  cases v <;> rfl

@[simp] theorem Var.src_src_tgt {α : Type*} (v : Var) (a b : α) :
    v.src (v.src a b) (v.tgt a b) = a := by
  cases v <;> rfl

@[simp] theorem Var.tgt_src_tgt {α : Type*} (v : Var) (a b : α) :
    v.tgt (v.src a b) (v.tgt a b) = b := by
  cases v <;> rfl

end CPL
