module

public import Mathlib.CategoryTheory.Monoidal.Closed.Cartesian

/-!
# Helpers for cartesian closed categories

A cartesian closed category is, in Mathlib, a `CartesianMonoidalCategory` that is also
`MonoidalClosed`. Mathlib's notation relates to Hagino's as follows: `A ⊗ B` is `prod(A, B)`,
`lift f g` is `pair(f, g)`, `fst`/`snd` are `pi1`/`pi2`, `toUnit A` is `! : A → 1`, `f ⊗ₘ g` is
`prod(f, g)`, `(ihom A).obj Y` is `exp(A, Y)`, and `curry`/`uncurry` take the argument `A` on
the left (`A ⊗ Z ⟶ Y`).
-/

@[expose] public section

namespace CPL.CCC

open CategoryTheory MonoidalCategory CartesianMonoidalCategory MonoidalClosed

universe v u

variable {C : Type u} [Category.{v} C] [CartesianMonoidalCategory C] [MonoidalClosed C]

/-- Evaluation `eval : prod(A, exp(A, Y)) → Y`. -/
abbrev ev (A Y : C) : A ⊗ (ihom A).obj Y ⟶ Y := uncurry (𝟙 _)

theorem lift_ev {X A Y : C} (p : X ⟶ A) (m : X ⟶ (ihom A).obj Y) :
    lift p m ≫ ev A Y = lift p (𝟙 X) ≫ uncurry m := by
  rw [← Category.comp_id m, uncurry_natural_left, ← Category.assoc, lift_whiskerLeft,
    Category.id_comp, Category.comp_id]

/-- The β-rule `eval ∘ pair(p, curry(F) ∘ m) = F ∘ pair(p, m)`. -/
theorem beta {X Z A Y : C} (p : X ⟶ A) (m : X ⟶ Z) (F : A ⊗ Z ⟶ Y) :
    lift p (m ≫ curry F) ≫ ev A Y = lift p m ≫ F := by
  rw [lift_ev, uncurry_natural_left, uncurry_curry, ← Category.assoc, lift_whiskerLeft,
    Category.id_comp]

/-- `eval ∘ prod(I, curry(F)) = F`. -/
@[reassoc]
theorem whiskerLeft_curry_ev {A Z Y : C} (F : A ⊗ Z ⟶ Y) : (A ◁ curry F) ≫ ev A Y = F := by
  rw [ev, ← uncurry_natural_left, Category.comp_id, uncurry_curry]

end CPL.CCC
