module

public import CPL.CSL.MixedFunctor
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.CategoryTheory.Types.Basic

/-!
# Examples for the functorial calculus (Hagino, Section 2.1)

* The varity computation of Example 2.1.17.
* The interpretation of a functorial expression in the category of types.
-/

@[expose] public section

namespace CPL.Examples.FunctorialCalculus

open CategoryTheory

/-- The functor symbols of Hagino, Example 2.1.17: `F` of varity `+`, `G` of varity `++`, `H` of
varity `−+`. -/
inductive S : (k : ℕ) → (Fin k → Var) → Type
  | F : S 1 ![.pos]
  | G : S 2 ![.pos, .pos]
  | H : S 2 ![.neg, .pos]

/-- Hagino, Example 2.1.17. -/
def Γ : FSig := ⟨S⟩

/-- `λ(X, Y). H(G(X, Y), F(X))`. -/
def K : FExp Γ 2 :=
  .app (Γ := Γ) S.H ![.app (Γ := Γ) S.G ![.var 0, .var 1], .app (Γ := Γ) S.F ![.var 0]]

/-- Hagino, Example 2.1.17: `λ(X, Y). H(G(X, Y), F(X))` is fixed-variant in `X` and
contravariant in `Y`. -/
example : K.varity = ![.fixed, .neg] := by decide

/-- Product and exponential functor symbols: `prod` of varity `++` and `exp` of varity `−+` (as
in Example 2.2.2). -/
inductive T : (k : ℕ) → (Fin k → Var) → Type
  | prod : T 2 ![.pos, .pos]
  | exp : T 2 ![.neg, .pos]

/-- The functor symbols `prod` and `exp`. -/
def Δ : FSig := ⟨T⟩

/-- The standard interpretation of `prod` and `exp` in the category of types. -/
def ξ : Δ.Assignment (Type)
  | _, _, .prod =>
    { obj := fun X => (X (0 : Fin 2) : Type) × (X (1 : Fin 2) : Type)
      map := fun {X Y} f => TypeCat.ofHom fun p =>
        ⟨(VarCat.homPos (f (0 : Fin 2))).hom'.toFun p.1,
         (VarCat.homPos (f (1 : Fin 2))).hom'.toFun p.2⟩ }
  | _, _, .exp =>
    { obj := fun X => (X (0 : Fin 2) : Type) → (X (1 : Fin 2) : Type)
      map := fun {X Y} f => TypeCat.ofHom fun g =>
        (VarCat.homPos (f (1 : Fin 2))).hom'.toFun ∘ g ∘
          (VarCat.homNeg (f (0 : Fin 2))).hom'.toFun }

/-- `λ(X, Y). exp(prod(X, Y), X)`. -/
def K2 : FExp Δ 2 :=
  .app (Γ := Δ) T.exp ![.app (Γ := Δ) T.prod ![.var 0, .var 1], .var 0]

example : K2.varity = ![.fixed, .neg] := by decide

/-- The interpretation computes the expected object, definitionally. -/
example (A B : Type) :
    ((K2.interp ξ).coerce (fun _ => .fixed) (by decide)).obj
        (fun i : Fin 2 => (![A, B] i : Type)) =
      ((A × B) → A) := rfl

end CPL.Examples.FunctorialCalculus
