module

public import CPL.CSL.Variance
public import Mathlib.Data.Matrix.Mul

/-!
# Functorial expressions (Hagino, end of Section 2.1)

Given a set `Γ` of functor symbols, each with a varity (a sequence of variances), the
*functorial expressions* `FE(Γ)` are the terms built from variables and the symbols of `Γ`.
A *closed functorial expression* `λ(X₁, …, Xₙ). E` is represented with de Bruijn-style
variables `Fin n`, so `FExp Γ n` is the type of closed functorial expressions of `n` variables.
With this representation, Hagino's equivalence "up to renaming of variables" (Def 2.4.2) is
plain equality.

Main definitions:

* `FSig`: a set of functor symbols with varities (the component `Γ` of a CSL signature,
  Def 2.2.1).
* `FExp Γ n`: closed functorial expressions of `n` variables.
* `FExp.subst`: simultaneous substitution `K[L₁, …, Lₙ]`.
* `FExp.varity`: the varity of an expression, computed as in Def 2.1.14
  (`wᵢ = u₁ • v₁ᵢ ⊔ ⋯ ⊔ uₙ • vₙᵢ`, i.e. a vector–matrix product over the semiring `Var`).

Main results:

* `FExp.subst_subst`: substitution is associative.
* `FExp.varity_subst`: the varity of `K[L₁, …, Lₙ]` is the product of the varity of `K`
  with the matrix of varities of the `Lᵢ` (the syntactic side of Prop 2.1.16 and 2.1.18).
-/

@[expose] public section

namespace CPL

open Matrix

/-- A set of functor symbols, each with a varity: the component `Γ` of a CSL signature
(Hagino, Def 2.2.1). As in the paper it is a `Var*`-indexed set: `Sym k v` is the set of
symbols with `k` arguments of variances `v`. -/
structure FSig where
  /-- The functor symbols of varity `v₁ … vₖ`. -/
  Sym : (k : ℕ) → (Fin k → Var) → Type

/-- No functor symbol has a free-variant (`⊥`) argument. Hagino assumes this in Section 2.6; it
also makes the expressions `E[e⃗]` of Section 3.4 typable (`docs/deviations.md` D9, D11). -/
def FSig.NoFree (Γ : FSig) : Prop :=
  ∀ ⦃k : ℕ⦄ ⦃v : Fin k → Var⦄ (_ : Γ.Sym k v) (j : Fin k), v j ≠ .free

/-- Closed functorial expressions of `n` variables over `Γ` (Hagino, `CFE(Γ)`, Section 2.1).
The variable `Xᵢ` of `λ(X₁, …, Xₙ). E` is `var i`. -/
inductive FExp (Γ : FSig) (n : ℕ) : Type
  /-- The variable `Xᵢ`. -/
  | var : Fin n → FExp Γ n
  /-- A functor symbol applied to arguments: `F(E₁, …, Eₖ)`. -/
  | app {k : ℕ} {v : Fin k → Var} : Γ.Sym k v → (Fin k → FExp Γ n) → FExp Γ n

namespace FExp

variable {Γ : FSig} {n m l k : ℕ} {v : Fin k → Var}

/-- Simultaneous substitution: `K.subst L` is Hagino's `K[L₁, …, Lₙ]`, replacing the variable
`Xᵢ` of `K` by `Lᵢ`. -/
def subst : FExp Γ n → (Fin n → FExp Γ m) → FExp Γ m
  | var i, L => L i
  | app F E, L => app F (fun k => subst (E k) L)

@[simp] theorem subst_var' (i : Fin n) (L : Fin n → FExp Γ m) : (var i).subst L = L i := rfl

@[simp] theorem subst_app (F : Γ.Sym k v) (E : Fin k → FExp Γ n)
    (L : Fin n → FExp Γ m) : (app F E).subst L = app F (fun k => (E k).subst L) := rfl

/-- Substituting the variables by themselves does nothing. -/
@[simp] theorem subst_var (K : FExp Γ n) : K.subst var = K := by
  induction K with
  | var i => rfl
  | app F E ih => simp [ih]

/-- Substitution is associative: `K[L][M] = K[L[M]]`. -/
theorem subst_subst (K : FExp Γ n) (L : Fin n → FExp Γ m) (M : Fin m → FExp Γ l) :
    (K.subst L).subst M = K.subst (fun i => (L i).subst M) := by
  induction K with
  | var i => rfl
  | app F E ih => simp [ih]

/-- Hagino, Def 2.1.14 applied to expressions: the varity of a closed functorial expression.
A variable `Xᵢ` has varity `⊥ … + … ⊥` (`+` at position `i`), the varity of the projection
functor `Πⁿᵢ`. An application `F(E₁, …, Eₖ)` has varity `u ᵥ* V`, where `u` is the varity of
`F` and the rows of `V` are the varities of the `Eⱼ`. -/
def varity : FExp Γ n → Fin n → Var
  | var i => Pi.single i 1
  | @app _ _ _ v _ E => v ᵥ* Matrix.of (fun k => varity (E k))

@[simp] theorem varity_var (i : Fin n) : (var i : FExp Γ n).varity = Pi.single i 1 := rfl

@[simp] theorem varity_app (F : Γ.Sym k v) (E : Fin k → FExp Γ n) :
    (app F E).varity = v ᵥ* Matrix.of (fun k => (E k).varity) := rfl

/-- The varity of `K[L₁, …, Lₙ]` is the varity of `K` multiplied by the matrix whose rows are
the varities of the `Lᵢ` (Hagino, the varity computation in the proof of Prop 2.1.16). -/
theorem varity_subst (K : FExp Γ n) (L : Fin n → FExp Γ m) :
    (K.subst L).varity = K.varity ᵥ* Matrix.of (fun i => (L i).varity) := by
  induction K with
  | var i =>
    rw [subst_var', varity_var, single_one_vecMul]
    rfl
  | app F E ih =>
    simp only [subst_app, varity_app, ih]
    rw [vecMul_vecMul]
    rfl

end FExp

end CPL
