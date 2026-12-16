module

public import CPL.CDT.Library
public import CPL.CDT.Universal
public import CPL.CDT.SemanticsSeq
public import Mathlib.CategoryTheory.Limits.Shapes.BinaryProducts.BinaryFan
public import Mathlib.Tactic.FinCases

/-!
# The standard declarations in a model (Hagino, Sections 3.3.1 and 3.3.2)

In a structure satisfying the equations of the declarations of Figure 3.1:

* `1` is a terminal object (`CDT.Library.one_isTerminal`) and `0` an initial object
  (`zero_isInitial`);
* `prod(A, B)` with `pi1`, `pi2` is a product (`prod_isLimit`) and `coprod(A, B)` with `in1`,
  `in2` a coproduct (`coprod_isColimit`).

These are stated both for a structure of the single extended signature and, through reducts
(`DeclSeq.models_declEqs`), for every model of the whole library (`one_isTerminal_seq`, …).
-/

@[expose] public section

namespace CPL.CDT.Library

open CategoryTheory Limits CPL DeclSem

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-- The family `f, g` indexed by `Fin 2`. -/
def fam₂ {T A B : C} (f : T ⟶ A) (g : T ⟶ B) : ∀ i : Fin 2, T ⟶ ![A, B] i
  | 0 => f
  | 1 => g

/-- The family `f, g` indexed by `Fin 2` (out of `A`, `B`). -/
def cofam₂ {T A B : C} (f : A ⟶ T) (g : B ⟶ T) : ∀ i : Fin 2, ![A, B] i ⟶ T
  | 0 => f
  | 1 => g

/-! ## `1` and `0` -/

section One

variable (hS : S₀.Γ.NoFree) (ξ : S₁.Assignment C) (hξ : ξ.Models (S₀.declEqs one hS one_valid))

/-- The object `ξ1`. -/
abbrev oneObj : C := Lobj ξ (Fin.elim0 : Fin 0 → C)

include hξ in
/-- Hagino, Section 3.3.1: `1` is a terminal object. -/
noncomputable def one_isTerminal : IsTerminal (oneObj ξ) :=
  have h := fun B => right_proj_universal hS one_valid ξ rfl Fin.elim0 (fun i => i.elim0)
    (fun i => i.elim0) hξ Fin.elim0 B (fun i => i.elim0)
  IsTerminal.ofUniqueHom (fun B => (h B).choose)
    (fun B m => (h B).choose_spec.2 m (fun i => i.elim0))

end One

section Zero

variable (hS : S₁.Γ.NoFree) (ξ : S₂.Assignment C) (hξ : ξ.Models (S₁.declEqs zero hS zero_valid))

/-- The object `ξ0`. -/
abbrev zeroObj : C := Lobj ξ (Fin.elim0 : Fin 0 → C)

include hξ in
/-- Hagino, Section 3.3.1: `0` is an initial object. -/
noncomputable def zero_isInitial : IsInitial (zeroObj ξ) :=
  have h := fun B => left_inj_universal hS zero_valid ξ rfl Fin.elim0 (fun i => i.elim0)
    (fun i => i.elim0) hξ Fin.elim0 B (fun i => i.elim0)
  IsInitial.ofUniqueHom (fun B => (h B).choose)
    (fun B m => (h B).choose_spec.2 m (fun i => i.elim0))

end Zero

/-! ## Products and coproducts -/

section Prod

variable (hS : S₂.Γ.NoFree) (ξ : S₃.Assignment C) (hξ : ξ.Models (S₂.declEqs prod hS prod_valid))

theorem prod_dom (i : Fin 2) : prod.dom i = Decl.self := by fin_cases i <;> rfl

theorem prod_cod (i : Fin 2) : prod.cod i = Decl.param i := by fin_cases i <;> rfl

/-- The product cone `A ← prod(A, B) → B` given by `pi1` and `pi2`. -/
abbrev prodFan (A B : C) : BinaryFan A B :=
  BinaryFan.mk (rightProj ξ id prod_dom prod_cod ![A, B] 0)
    (rightProj ξ id prod_dom prod_cod ![A, B] 1)

include hξ in
/-- Hagino, Section 3.3.2: `prod(A, B)` with `pi1`, `pi2` is a product of `A` and `B`. -/
noncomputable def prod_isLimit (A B : C) : IsLimit (prodFan ξ A B) :=
  have h := fun {T : C} (f : T ⟶ A) (g : T ⟶ B) =>
    right_proj_universal hS prod_valid ξ rfl id prod_dom prod_cod hξ ![A, B] T
      (fam₂ f g)
  BinaryFan.IsLimit.mk _ (fun f g => (h f g).choose)
    (fun f g => (h f g).choose_spec.1 0) (fun f g => (h f g).choose_spec.1 1)
    (fun f g m h₁ h₂ => (h f g).choose_spec.2 m fun i => by
      fin_cases i
      · exact h₁
      · exact h₂)

end Prod

section Coprod

variable (hS : S₃.Γ.NoFree) (ξ : S₄.Assignment C)
  (hξ : ξ.Models (S₃.declEqs coprod hS coprod_valid))

theorem coprod_dom (i : Fin 2) : coprod.dom i = Decl.param i := by fin_cases i <;> rfl

theorem coprod_cod (i : Fin 2) : coprod.cod i = Decl.self := by fin_cases i <;> rfl

/-- The coproduct cocone `A → coprod(A, B) ← B` given by `in1` and `in2`. -/
abbrev coprodCofan (A B : C) : BinaryCofan A B :=
  BinaryCofan.mk (leftInj ξ id coprod_dom coprod_cod ![A, B] 0)
    (leftInj ξ id coprod_dom coprod_cod ![A, B] 1)

include hξ in
/-- Hagino, Section 3.3.2: `coprod(A, B)` with `in1`, `in2` is a coproduct of `A` and `B`. -/
noncomputable def coprod_isColimit (A B : C) : IsColimit (coprodCofan ξ A B) :=
  have h := fun {T : C} (f : A ⟶ T) (g : B ⟶ T) =>
    left_inj_universal hS coprod_valid ξ rfl id coprod_dom coprod_cod hξ ![A, B] T
      (cofam₂ f g)
  BinaryCofan.IsColimit.mk _ (fun f g => (h f g).choose)
    (fun f g => (h f g).choose_spec.1 0) (fun f g => (h f g).choose_spec.1 1)
    (fun f g m h₁ h₂ => (h f g).choose_spec.2 m fun i => by
      fin_cases i
      · exact h₁
      · exact h₂)

end Coprod

/-! ## In a model of the whole library -/

section Seq

variable (ξ : S₁₀.Assignment C) (hξ : ξ.Models theory)

/-- The declarations after `prod` in `seq`. -/
abbrev afterProd : DeclSeq S₃ S₁₀ :=
  .cons coprod coprod_valid <| .cons exp exp_valid <| .cons nat nat_valid <|
  .cons list list_valid <| .cons inflist inflist_valid <| .cons conat conat_valid <|
  .cons dyn0 dyn0_valid <| .nil _

/-- The declarations after `coprod` in `seq`. -/
abbrev afterCoprod : DeclSeq S₄ S₁₀ :=
  .cons exp exp_valid <| .cons nat nat_valid <|
  .cons list list_valid <| .cons inflist inflist_valid <| .cons conat conat_valid <|
  .cons dyn0 dyn0_valid <| .nil _

include hξ in
/-- Hagino, Section 3.3.2: in every model of the standard declarations, `prod(A, B)` is a
product. -/
noncomputable def prod_isLimit_seq (A B : C) :
    IsLimit (prodFan (ξ.reduct afterProd.hom) A B) :=
  prod_isLimit _ _ (DeclSeq.models_declEqs
    (.cons one one_valid <| .cons zero zero_valid <| .nil _) prod prod_valid afterProd ξ hξ) A B

include hξ in
/-- Hagino, Section 3.3.2: in every model of the standard declarations, `coprod(A, B)` is a
coproduct. -/
noncomputable def coprod_isColimit_seq (A B : C) :
    IsColimit (coprodCofan (ξ.reduct afterCoprod.hom) A B) :=
  coprod_isColimit _ _ (DeclSeq.models_declEqs
    (.cons one one_valid <| .cons zero zero_valid <| .cons prod prod_valid <| .nil _)
    coprod coprod_valid afterCoprod ξ hξ) A B

end Seq

end CPL.CDT.Library
