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

/-- The functor symbols of Hagino, Example 2.1.17. -/
inductive S | F | G | H deriving DecidableEq

/-- Hagino, Example 2.1.17: `F` of varity `+`, `G` of varity `++`, `H` of varity `−+`. -/
def Γ : FSig where
  Sym := S
  arity | .F => 1 | .G => 2 | .H => 2
  varity
    | .F => ![.pos]
    | .G => ![.pos, .pos]
    | .H => ![.neg, .pos]

/-- `λ(X, Y). H(G(X, Y), F(X))`. -/
def K : FExp Γ 2 :=
  .app (show Γ.Sym from .H)
    ![.app (show Γ.Sym from .G) ![.var 0, .var 1], .app (show Γ.Sym from .F) ![.var 0]]

/-- Hagino, Example 2.1.17: `λ(X, Y). H(G(X, Y), F(X))` is fixed-variant in `X` and
contravariant in `Y`. -/
example : K.varity = ![.fixed, .neg] := by decide

/-- Product and exponential functor symbols. -/
inductive T | prod | exp deriving DecidableEq

/-- `prod` of varity `++` and `exp` of varity `−+` (as in Example 2.2.2). -/
def Δ : FSig where
  Sym := T
  arity | .prod => 2 | .exp => 2
  varity
    | .prod => ![.pos, .pos]
    | .exp => ![.neg, .pos]

/-- The standard interpretation of `prod` and `exp` in the category of types. -/
def ξ : (F : Δ.Sym) → MixedFunctor (Type) (Δ.varity F)
  | .prod =>
    { obj := fun X => (X (0 : Fin 2) : Type) × (X (1 : Fin 2) : Type)
      map := fun {X Y} f => TypeCat.ofHom fun p =>
        ⟨(VarCat.homPos (f (0 : Fin 2))).hom'.toFun p.1,
         (VarCat.homPos (f (1 : Fin 2))).hom'.toFun p.2⟩ }
  | .exp =>
    { obj := fun X => (X (0 : Fin 2) : Type) → (X (1 : Fin 2) : Type)
      map := fun {X Y} f => TypeCat.ofHom fun g =>
        (VarCat.homPos (f (1 : Fin 2))).hom'.toFun ∘ g ∘
          (VarCat.homNeg (f (0 : Fin 2))).hom'.toFun }

/-- `λ(X, Y). exp(prod(X, Y), X)`. -/
def K2 : FExp Δ 2 :=
  .app (show Δ.Sym from .exp)
    ![.app (show Δ.Sym from .prod) ![.var 0, .var 1], .var 0]

example : K2.varity = ![.fixed, .neg] := by decide

/-- The interpretation computes the expected object, definitionally. -/
example (A B : Type) :
    ((K2.interp ξ).coerce (fun _ => .fixed) (by decide)).obj
        (fun i : Fin 2 => (![A, B] i : Type)) =
      ((A × B) → A) := rfl

end CPL.Examples.FunctorialCalculus
