module

public import Mathlib.CategoryTheory.EqToHom
public import Mathlib.CategoryTheory.Pi.Basic

/-!
# `HEq` lemmas for morphisms

Small lemmas for comparing morphisms whose objects agree only propositionally. They complement
Mathlib's `eqToHom_comp_heq_iff`, `comp_eqToHom_heq_iff`, `heq_comp` and friends.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- `eqToHom ≫ f ≫ eqToHom ≍ f`. Unlike Mathlib's `eqToHom_comp_heq_iff`, the other side of
an `HEq` may live in another category. -/
theorem eqToHom_comp_comp_eqToHom_heq {a b c d : C} (p : a = b) (f : b ⟶ c)
    (q : c = d) : eqToHom p ≫ f ≫ eqToHom q ≍ f := by
  subst p q; simp

/-- Identities of equal objects are `HEq`. -/
theorem id_heq_id {a b : C} (h : a = b) : 𝟙 a ≍ 𝟙 b := by
  subst h; rfl

/-- `eqToHom ≫ eqToHom ≫ f ≫ eqToHom ≫ eqToHom ≍ f`. -/
theorem eqToHom_eqToHom_heq {W X X' Y Y' Z : C} (p : W = X) (q : X = X') (f : X' ⟶ Y)
    (r : Y = Y') (t : Y' = Z) : eqToHom p ≫ eqToHom q ≫ f ≫ eqToHom r ≫ eqToHom t ≍ f := by
  subst p q r t; simp

/-- A functor maps `HEq` morphisms to `HEq` morphisms. -/
theorem Functor.map_heq_of_heq {D E : Type*} [Category D] [Category E] (G : D ⥤ E)
    {X Y X' Y' : D} (hX : X = X') (hY : Y = Y') {f : X ⟶ Y} {f' : X' ⟶ Y'} (hf : f ≍ f') :
    G.map f ≍ G.map f' := by
  subst hX hY
  cases eq_of_heq hf
  rfl

/-- Morphisms of a product category are `HEq` when their components are. -/
theorem pi_hom_heq {ι : Type*} {D : ι → Type*} [∀ i, Category (D i)] {X Y X' Y' : ∀ i, D i}
    (hX : ∀ i, X i = X' i) (hY : ∀ i, Y i = Y' i) {f : X ⟶ Y} {f' : X' ⟶ Y'}
    (hf : ∀ i, f i ≍ f' i) : f ≍ f' := by
  obtain rfl : X = X' := funext hX
  obtain rfl : Y = Y' := funext hY
  exact heq_of_eq (funext fun i => eq_of_heq (hf i))

end CPL
