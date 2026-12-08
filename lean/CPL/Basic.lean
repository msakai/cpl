module

public import Mathlib.CategoryTheory.Category.Basic

/-!
# CPL: Lean formalization of Hagino's Categorical Programming Language

Placeholder module used to check that the project and its Mathlib dependency build.
It will be replaced as the phases in `PLAN.md` progress.
-/

@[expose] public section

namespace CPL

open CategoryTheory

/-- A trivial definition, to check that exported definitions work. -/
def idComp (C : Type*) [Category C] {X Y : C} (f : X ⟶ Y) : X ⟶ Y := 𝟙 X ≫ f

theorem idComp_eq (C : Type*) [Category C] {X Y : C} (f : X ⟶ Y) : idComp C f = f := by
  simp [idComp]

end CPL
