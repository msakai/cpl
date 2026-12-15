module

public import CPL.Examples.SetModelExp
public import CPL.CDT.NNO
public import CPL.CDT.ListAdjoint

/-!
# A model of the standard declarations as a cartesian closed category

Every model `ξ` of the declarations of Figure 3.1 in a category `C` gives (Hagino, Section 3.3)

* a cartesian monoidal structure on `C` with unit `ξ1` and product `ξprod`
  (`CPL.Examples.LibraryCCC.cartesian`);
* a natural numbers object `⟨ξnat, ξzero, ξsucc⟩` in the sense of `CPL.NNO`
  (`CPL.Examples.LibraryCCC.nno`);
* list objects `⟨ξlist, ξnil, ξcons⟩` in the sense of `CPL.ListObj` (`listObj`);
* a monoidal closed structure with internal homs `ξexp` (`closed`).

So the results of Section 3.3 stated in Mathlib's cartesian closed categories (`CPL.NNO`,
`CPL.ListObj`, CPL/CDT/NNO.lean, CPL/CDT/ListAdjoint.lean) apply to every model of the
declarations. The actions of `ξprod` on morphisms and of the functors of the declarations come
from the naturality of the projections (`DeclSem.rightProjP_natural`).
-/

@[expose] public section

namespace CPL.Examples.LibraryCCC

open CategoryTheory Limits Opposite MonoidalCategory CartesianMonoidalCategory CPL DeclSem
  DomainEq CDT.Library CPL.Examples.DomainEq CPL.Examples.SetModel
open scoped CategoryTheory.Prod

universe v u

variable {C : Type u} [Category.{v} C] (ξ : S₁₀.Assignment C) (hξ : ξ.Models theory)

/-! ## The cartesian monoidal structure -/

/-- `ξ1`. -/
abbrev oneC : C := oneObj (ξ.reduct afterOne.hom)

include hξ in
/-- `ξ1` is terminal. -/
noncomputable def oneC_isTerminal : IsTerminal (oneC ξ) :=
  one_isTerminal _ _ (DeclSeq.models_declEqs (.nil _) one one_valid afterOne ξ hξ)

/-- `ξprod(X, Y)`. -/
abbrev prodC (X Y : C) : C := Lobj (ξ.reduct afterProd.hom) ![X, Y]

/-- The cartesian monoidal structure with unit `ξ1` and product `ξprod`. -/
noncomputable abbrev cartesian : CartesianMonoidalCategory C :=
  .ofChosenFiniteProducts ⟨asEmptyCone (oneC ξ), oneC_isTerminal ξ hξ⟩
    fun X Y => ⟨prodFan (ξ.reduct afterProd.hom) X Y, prod_isLimit_seq ξ hξ X Y⟩

example (X Y : C) : (letI := cartesian ξ hξ; X ⊗ Y) = prodC ξ X Y := rfl
example : (letI := cartesian ξ hξ; 𝟙_ C) = oneC ξ := rfl

/-! ## The natural numbers object -/

/-- The functor `X ↦ (1, X)` of the declaration of `nat`. -/
abbrev natFC : C ⥤ (Fin 2 → C) := leftE nat_valid (ξ.reduct afterNat.hom) rfl Fin.elim0

/-- `ξnat`. -/
abbrev natC : C := Lobj (ξ.reduct afterNat.hom) (Fin.elim0 : Fin 0 → C)

/-- `ξzero : 1 → nat` and `ξsucc : nat → nat`. -/
abbrev natAlphaC : ∀ i, (natFC ξ).obj (natC ξ) i ⟶ natC ξ :=
  leftAlpha nat_valid (ξ.reduct afterNat.hom) rfl nat_cod Fin.elim0

theorem natFC_obj_zero (X : C) : (natFC ξ).obj X 0 = oneC ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

include hξ in
/-- The structure maps out of the first summand `1` are all equal. -/
theorem natFC_zero_ext {X : C} (f g : (natFC ξ).obj X 0 ⟶ oneC ξ) : f = g :=
  (oneC_isTerminal ξ hξ).hom_ext f g

/-- The family `(f, g)` on `(1, A)`. -/
def natFam {A : C} (f : oneC ξ ⟶ A) (g : A ⟶ A) : ∀ i, (natFC ξ).obj A i ⟶ A :=
  Fin.cases (eqToHom (natFC_obj_zero ξ A) ≫ f) (Fin.cases g fun i => i.elim0)

include hξ in
theorem natFam_spec {A : C} (f : oneC ξ ⟶ A) (g : A ⟶ A) (h : natC ξ ⟶ A) :
    (∀ i, natAlphaC ξ i ≫ h = (natFC ξ).map h i ≫ natFam ξ f g i) ↔
      eqToHom (natFC_obj_zero ξ _).symm ≫ natAlphaC ξ 0 ≫ h = f ∧
        natAlphaC ξ 1 ≫ h = h ≫ g := by
  have h0 : (natFC ξ).map h 0 ≫ eqToHom (natFC_obj_zero ξ A) = eqToHom (natFC_obj_zero ξ _) :=
    natFC_zero_ext ξ hξ _ _
  constructor
  · intro hh
    refine ⟨?_, hh 1⟩
    rw [hh 0]
    simp only [natFam, Fin.cases_zero]
    rw [← Category.assoc ((natFC ξ).map h 0), h0, eqToHom_trans_assoc, eqToHom_refl,
      Category.id_comp]
  · rintro ⟨hz, hs⟩ i
    refine Fin.cases ?_ (fun j => Fin.cases ?_ (fun k => k.elim0) j) i
    · simp only [natFam, Fin.cases_zero]
      rw [← Category.assoc ((natFC ξ).map h 0), h0, ← hz, eqToHom_trans_assoc, eqToHom_refl,
        Category.id_comp]
    · exact hs

include hξ in
theorem nat_universalC (B : C) (f : ∀ i, (natFC ξ).obj B i ⟶ B) :
    ∃! h : natC ξ ⟶ B, ∀ i, natAlphaC ξ i ≫ h = (natFC ξ).map h i ≫ f i :=
  left_universal _ nat_valid _ rfl nat_cod (nat_models ξ hξ) Fin.elim0 B f

/-- Hagino, Section 3.3.4: `⟨ξnat, ξzero, ξsucc⟩` is a natural numbers object. -/
noncomputable def nno : @NNO C _ (cartesian ξ hξ) :=
  letI := cartesian ξ hξ
  { N := natC ξ
    zero := eqToHom (natFC_obj_zero ξ _).symm ≫ natAlphaC ξ 0
    succ := natAlphaC ξ 1
    pr := fun f g => (nat_universalC ξ hξ _ (natFam ξ f g)).choose
    zero_pr := fun f g => by
      rw [Category.assoc]
      exact ((natFam_spec ξ hξ f g _).1 (nat_universalC ξ hξ _ (natFam ξ f g)).choose_spec.1).1
    succ_pr := fun f g =>
      ((natFam_spec ξ hξ f g _).1 (nat_universalC ξ hξ _ (natFam ξ f g)).choose_spec.1).2
    pr_unique := fun f g h hz hs =>
      (nat_universalC ξ hξ _ (natFam ξ f g)).choose_spec.2 h
        ((natFam_spec ξ hξ f g h).2 ⟨by rw [← Category.assoc]; exact hz, hs⟩) }

/-! ## The action of `ξprod` on morphisms -/

include hξ in
theorem prod_modelsC : (ξ.reduct afterProd.hom).Models
    (S₂.declEqs prod (beforeProd.noFree CSig.empty_noFree) prod_valid) :=
  DeclSeq.models_declEqs beforeProd prod prod_valid afterProd ξ hξ

/-- `ξprod`, as a functor of the parameters. -/
abbrev prodFC : Par prod.extVar C ⥤ C := (ξ.reduct afterProd.hom).fn (S₂.newSym prod)

include hξ in
/-- For parameters `P = (X, Y)` and `Q = (X', Y')`, `ξprod(φ)` is `φ₀ ⊗ φ₁` (by the naturality
of the projections). -/
theorem prodFC_map {P Q : Par prod.extVar C} (φ : P ⟶ Q) {X Y X' Y' : C}
    (eP : P = ofCs ![X, Y]) (eQ : Q = ofCs ![X', Y']) {f : X ⟶ X'} {g : Y ⟶ Y'}
    (hf : φ 0 ≍ f) (hg : φ 1 ≍ g) :
    letI := cartesian ξ hξ
    eqToHom (congrArg (prodFC ξ).obj eP).symm ≫ (prodFC ξ).map φ ≫
      eqToHom (congrArg (prodFC ξ).obj eQ) = f ⊗ₘ g := by
  let _ := cartesian ξ hξ
  subst eP eQ
  simp only [eqToHom_refl, Category.id_comp, Category.comp_id]
  refine CartesianMonoidalCategory.hom_ext _ _ ?_ ?_
  · rw [tensorHom_fst]
    exact rightProj_natural _ prod_valid _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
      (prod_modelsC ξ hξ) φ 0 (prod_extVar 0) hf
  · rw [tensorHom_snd]
    exact rightProj_natural _ prod_valid _ rfl (id : Fin 2 → Fin 2) prod_dom prod_cod
      (prod_modelsC ξ hξ) φ 1 (prod_extVar 1) hg

/-! ## List objects -/

/-- The functor `Y ↦ (1, prod(X, Y))` of the declaration of `list`. -/
abbrev listFC (X : C) : C ⥤ (Fin 2 → C) := leftE list_valid (ξ.reduct afterList.hom) rfl ![X]

/-- `ξlist(X)`. -/
abbrev listC (X : C) : C := Lobj (ξ.reduct afterList.hom) ![X]

/-- `ξnil : 1 → list(X)` and `ξcons : prod(X, list(X)) → list(X)`. -/
abbrev listAlphaC (X : C) : ∀ i, (listFC ξ X).obj (listC ξ X) i ⟶ listC ξ X :=
  leftAlpha list_valid (ξ.reduct afterList.hom) rfl list_cod ![X]

theorem listFC_obj_zero (X Y : C) : (listFC ξ X).obj Y 0 = oneC ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

/-- The arguments `(X, Y)` of `prod` in `prod(X, Y)`. -/
def listArgC (X Y : C) :
    {P : Par prod.extVar C // (listFC ξ X).obj Y 1 = (prodFC ξ).obj P} := ⟨_, rfl⟩

/-- The action of `Y ↦ (X, Y)` on morphisms. -/
def listMapArgC (X : C) {Y Z : C} (h : Y ⟶ Z) :
    {φ : (listArgC ξ X Y).1 ⟶ (listArgC ξ X Z).1 // (listFC ξ X).map h 1 = (prodFC ξ).map φ} :=
  ⟨_, rfl⟩

theorem listArgC_eq (X Y : C) : (listArgC ξ X Y).1 = ofCs ![X, Y] :=
  funext fun j => by fin_cases j <;> rfl

theorem listFC_obj_one (X Y : C) : (listFC ξ X).obj Y 1 = prodC ξ X Y :=
  (listArgC ξ X Y).2.trans (congrArg (prodFC ξ).obj (listArgC_eq ξ X Y))

include hξ in
/-- `(listFC X).map h 1` is `X ◁ h`. -/
theorem listFC_map_one (X : C) {Y Z : C} (h : Y ⟶ Z) :
    letI := cartesian ξ hξ
    eqToHom (listFC_obj_one ξ X Y).symm ≫ (listFC ξ X).map h 1 ≫
      eqToHom (listFC_obj_one ξ X Z) = X ◁ h := by
  let _ := cartesian ξ hξ
  have := prodFC_map ξ hξ (listMapArgC ξ X h).1 (listArgC_eq ξ X Y) (listArgC_eq ξ X Z)
    (f := 𝟙 X) (g := h) HEq.rfl HEq.rfl
  rw [← id_tensorHom]
  exact this

/-- The family `(f, g)` on `(1, prod(X, B))`. -/
def listFam (hξ : ξ.Models theory) {X B : C} (f : oneC ξ ⟶ B)
    (g : (letI := cartesian ξ hξ; X ⊗ B) ⟶ B) : ∀ i, (listFC ξ X).obj B i ⟶ B :=
  Fin.cases (eqToHom (listFC_obj_zero ξ X B) ≫ f)
    (Fin.cases (eqToHom (listFC_obj_one ξ X B) ≫ g) fun i => i.elim0)

include hξ in
theorem listFam_spec {X B : C} (f : oneC ξ ⟶ B) (g : (letI := cartesian ξ hξ; X ⊗ B) ⟶ B)
    (h : listC ξ X ⟶ B) :
    letI := cartesian ξ hξ
    (∀ i, listAlphaC ξ X i ≫ h = (listFC ξ X).map h i ≫ listFam ξ hξ f g i) ↔
      eqToHom (listFC_obj_zero ξ X _).symm ≫ listAlphaC ξ X 0 ≫ h = f ∧
        eqToHom (listFC_obj_one ξ X _).symm ≫ listAlphaC ξ X 1 ≫ h = X ◁ h ≫ g := by
  let _ := cartesian ξ hξ
  have h0 : (listFC ξ X).map h 0 ≫ eqToHom (listFC_obj_zero ξ X B) =
      eqToHom (listFC_obj_zero ξ X _) := (oneC_isTerminal ξ hξ).hom_ext _ _
  have h1 : (listFC ξ X).map h 1 ≫ eqToHom (listFC_obj_one ξ X B) =
      eqToHom (listFC_obj_one ξ X _) ≫ X ◁ h := by
    rw [← listFC_map_one ξ hξ X h, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
  constructor
  · intro hh
    refine ⟨?_, ?_⟩
    · rw [hh 0]
      simp only [listFam, Fin.cases_zero]
      rw [← Category.assoc ((listFC ξ X).map h 0), h0, eqToHom_trans_assoc, eqToHom_refl,
        Category.id_comp]
    · have e : listFam ξ hξ f g 1 = eqToHom (listFC_obj_one ξ X B) ≫ g := rfl
      rw [hh 1, e, ← Category.assoc ((listFC ξ X).map h 1), h1, Category.assoc,
        eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
  · rintro ⟨hz, hs⟩ i
    refine Fin.cases ?_ (fun j => Fin.cases ?_ (fun k => k.elim0) j) i
    · simp only [listFam, Fin.cases_zero]
      rw [← Category.assoc ((listFC ξ X).map h 0), h0, ← hz, eqToHom_trans_assoc, eqToHom_refl,
        Category.id_comp]
    · show listAlphaC ξ X 1 ≫ h = (listFC ξ X).map h 1 ≫ (eqToHom (listFC_obj_one ξ X B) ≫ g)
      rw [← Category.assoc ((listFC ξ X).map h 1), h1, Category.assoc, ← hs,
        eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]

include hξ in
theorem list_universalC (X B : C) (f : ∀ i, (listFC ξ X).obj B i ⟶ B) :
    ∃! h : listC ξ X ⟶ B, ∀ i, listAlphaC ξ X i ≫ h = (listFC ξ X).map h i ≫ f i :=
  left_universal _ list_valid _ rfl list_cod
    (DeclSeq.models_declEqs beforeList list list_valid afterList ξ hξ) ![X] B f

/-- Hagino, Section 3.3.5: `⟨ξlist, ξnil, ξcons⟩` are list objects. -/
noncomputable def listObj : @ListObj C _ (cartesian ξ hξ) :=
  letI := cartesian ξ hξ
  { obj := listC ξ
    nil := fun X => eqToHom (listFC_obj_zero ξ X _).symm ≫ listAlphaC ξ X 0
    cons := fun X => eqToHom (listFC_obj_one ξ X _).symm ≫ listAlphaC ξ X 1
    prl := fun f g => (list_universalC ξ hξ _ _ (listFam ξ hξ f g)).choose
    nil_prl := fun f g => by
      rw [Category.assoc]
      exact ((listFam_spec ξ hξ f g _).1
        (list_universalC ξ hξ _ _ (listFam ξ hξ f g)).choose_spec.1).1
    cons_prl := fun f g => by
      rw [Category.assoc]
      exact ((listFam_spec ξ hξ f g _).1
        (list_universalC ξ hξ _ _ (listFam ξ hξ f g)).choose_spec.1).2
    prl_unique := fun f g h hn hc =>
      (list_universalC ξ hξ _ _ (listFam ξ hξ f g)).choose_spec.2 h
        ((listFam_spec ξ hξ f g h).2 ⟨by rw [← Category.assoc]; exact hn,
          by rw [← Category.assoc]; exact hc⟩) }

/-! ## Exponentials -/

include hξ in
theorem exp_modelsC : (ξ.reduct afterExp.hom).Models
    (S₄.declEqs exp (beforeExp.noFree CSig.empty_noFree) exp_valid) :=
  DeclSeq.models_declEqs beforeExp exp exp_valid afterExp ξ hξ

/-- `X ↦ prod(X, A)`, the domain of `eval`. -/
abbrev expFC : C × (Par exp.extVar C)ᵒᵖ ⥤ (Fin 1 → C) :=
  rightF (ξ.reduct afterExp.hom) rfl exp_valid

/-- `X ↦ B`, the codomain of `eval`. -/
abbrev expGC : C × Par exp.extVar C ⥤ (Fin 1 → C) :=
  rightG (ξ.reduct afterExp.hom) rfl exp_valid

/-- `ξexp(A, B)`. -/
abbrev expC (A B : C) : C := Lobj (ξ.reduct afterExp.hom) ![A, B]

/-- The arguments `(Y, A)` of `prod` in `prod(Y, A)`. -/
def expArgC (Y A B : C) :
    {P : Par prod.extVar C // (expFC ξ).obj (Y, op (ofCs ![A, B])) 0 = (prodFC ξ).obj P} :=
  ⟨_, rfl⟩

/-- The action of `Y ↦ (Y, A)` on morphisms. -/
def expMapArgC (A B : C) {Y Z : C} (h : Y ⟶ Z) :
    {φ : (expArgC ξ Y A B).1 ⟶ (expArgC ξ Z A B).1 //
      (expFC ξ).map (h ×ₘ 𝟙 (op (ofCs ![A, B]))) 0 = (prodFC ξ).map φ} :=
  ⟨_, rfl⟩

theorem expArgC_eq (Y A B : C) : (expArgC ξ Y A B).1 = ofCs ![Y, A] :=
  funext fun j => by fin_cases j <;> rfl

theorem expFC_obj (Y A B : C) : (expFC ξ).obj (Y, op (ofCs ![A, B])) 0 = prodC ξ Y A :=
  (expArgC ξ Y A B).2.trans (congrArg (prodFC ξ).obj (expArgC_eq ξ Y A B))

include hξ in
/-- `prod(h, I)` is `h ▷ A`. -/
theorem expFC_map (A B : C) {Y Z : C} (h : Y ⟶ Z) :
    letI := cartesian ξ hξ
    eqToHom (expFC_obj ξ Y A B).symm ≫ (expFC ξ).map (h ×ₘ 𝟙 (op (ofCs ![A, B]))) 0 ≫
      eqToHom (expFC_obj ξ Z A B) = h ▷ A := by
  let _ := cartesian ξ hξ
  have := prodFC_map ξ hξ (expMapArgC ξ A B h).1 (expArgC_eq ξ Y A B) (expArgC_eq ξ Z A B)
    (f := h) (g := 𝟙 A) HEq.rfl HEq.rfl
  rw [← tensorHom_id]
  exact this

/-- `ξeval : prod(exp(A, B), A) → B`. -/
noncomputable def evalC (A B : C) : prodC ξ (expC ξ A B) A ⟶ B :=
  eqToHom (expFC_obj ξ _ A B).symm ≫ rightEps exp_valid (ξ.reduct afterExp.hom) rfl ![A, B] 0

include hξ in
/-- Hagino, Section 3.3.3: the universal property of `ξexp(A, B)` with `ξeval`, in Mathlib's
notation. -/
theorem exp_universalC (A B Y : C) (f : prodC ξ Y A ⟶ B) :
    letI := cartesian ξ hξ
    ∃! h : Y ⟶ expC ξ A B, h ▷ A ≫ evalC ξ A B = f := by
  let _ := cartesian ξ hξ
  let R := rightAtOfC _ exp_valid _ rfl (exp_modelsC ξ hξ) ![A, B]
  let Yd : RDAlg (expFC ξ) (expGC ξ) (ofCs ![A, B]) :=
    ⟨Y, fun i => Fin.cases (motive := fun i =>
      (expFC ξ).obj (Y, op (ofCs ![A, B])) i ⟶ (expGC ξ).obj (Y, ofCs ![A, B]) i)
      (eqToHom (expFC_obj ξ Y A B) ≫ f) (fun j => j.elim0) i⟩
  have key : ∀ h : Y ⟶ expC ξ A B,
      (Yd.str ≫ (expGC ξ).map (h ×ₘ 𝟙 (ofCs (D := exp) ![A, B])) =
        (expFC ξ).map (h ×ₘ 𝟙 (op (ofCs ![A, B]))) ≫ R.eps) ↔
      h ▷ A ≫ evalC ξ A B = f := fun h => by
    have e : h ▷ A ≫ evalC ξ A B = eqToHom (expFC_obj ξ Y A B).symm ≫
        (expFC ξ).map (h ×ₘ 𝟙 (op (ofCs ![A, B]))) 0 ≫
          rightEps exp_valid (ξ.reduct afterExp.hom) rfl ![A, B] 0 := by
      rw [← expFC_map ξ hξ A B h, evalC]
      simp only [Category.assoc]
      erw [eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
      rfl
    rw [e]
    constructor
    · intro hc
      have c0 : (eqToHom (expFC_obj ξ Y A B) ≫ f) ≫ 𝟙 B =
          (expFC ξ).map (h ×ₘ 𝟙 (op (ofCs ![A, B]))) 0 ≫
            rightEps exp_valid (ξ.reduct afterExp.hom) rfl ![A, B] 0 := by
        have := congrFun hc 0
        exact this
      rw [← c0, Category.comp_id]
      erw [eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
    · intro hc
      funext i
      fin_cases i
      show (eqToHom (expFC_obj ξ Y A B) ≫ f) ≫ 𝟙 B = (expFC ξ).map (h ×ₘ 𝟙 _) 0 ≫
        rightEps exp_valid (ξ.reduct afterExp.hom) rfl ![A, B] 0
      rw [← hc, Category.comp_id]
      erw [eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
  exact ⟨R.lift Yd, (key _).1 (R.lift_comm Yd), fun h hh => R.lift_unique Yd h ((key h).2 hh)⟩

/-! ## The monoidal closed structure -/

/-- The swap `X ⊗ Y → Y ⊗ X`. -/
noncomputable abbrev swapC (X Y : C) : (letI := cartesian ξ hξ; X ⊗ Y ⟶ Y ⊗ X) :=
  letI := cartesian ξ hξ
  lift (snd X Y) (fst X Y)

theorem swapC_swapC (X Y : C) : swapC ξ hξ X Y ≫ swapC ξ hξ Y X = 𝟙 _ := by
  let _ := cartesian ξ hξ
  ext <;> simp

theorem swapC_natural (A : C) {X Y : C} (f : X ⟶ Y) :
    letI := cartesian ξ hξ
    swapC ξ hξ X A ≫ A ◁ f = f ▷ A ≫ swapC ξ hξ Y A := by
  let _ := cartesian ξ hξ
  ext <;> simp

/-- Currying: `(A ⊗ Y → B) ≃ (Y → exp(A, B))`. -/
noncomputable def curryEquiv (A Y B : C) :
    (letI := cartesian ξ hξ; A ⊗ Y ⟶ B) ≃ (Y ⟶ expC ξ A B) :=
  letI := cartesian ξ hξ
  { toFun := fun f => (exp_universalC ξ hξ A B Y (swapC ξ hξ Y A ≫ f)).choose
    invFun := fun h => swapC ξ hξ A Y ≫ h ▷ A ≫ evalC ξ A B
    left_inv := fun f => by
      simp only
      rw [(exp_universalC ξ hξ A B Y (swapC ξ hξ Y A ≫ f)).choose_spec.1, ← Category.assoc,
        swapC_swapC, Category.id_comp]
    right_inv := fun h => ((exp_universalC ξ hξ A B Y _).choose_spec.2 h
      (by beta_reduce; rw [← Category.assoc, swapC_swapC]; exact (Category.id_comp _).symm)).symm }

theorem curryEquiv_spec (A X B : C) (g : (letI := cartesian ξ hξ; A ⊗ X ⟶ B)) :
    letI := cartesian ξ hξ
    curryEquiv ξ hξ A X B g ▷ A ≫ evalC ξ A B = swapC ξ hξ X A ≫ g :=
  (exp_universalC ξ hξ A B X (swapC ξ hξ X A ≫ g)).choose_spec.1

theorem curryEquiv_natural (A : C) (X' X B : C) (f : X' ⟶ X)
    (g : (letI := cartesian ξ hξ; A ⊗ X ⟶ B)) :
    letI := cartesian ξ hξ
    curryEquiv ξ hξ A X' B (A ◁ f ≫ g) = f ≫ curryEquiv ξ hξ A X B g := by
  let _ := cartesian ξ hξ
  refine ((exp_universalC ξ hξ A B X' _).choose_spec.2 _ ?_).symm
  beta_reduce
  rw [comp_whiskerRight, Category.assoc, curryEquiv_spec, ← Category.assoc, ← swapC_natural,
    Category.assoc]

/-- Hagino, Section 3.3.3: `ξexp` makes `C` monoidal closed (cartesian closed), with internal
homs `ξexp(A, B)`. -/
@[instance_reducible]
noncomputable def closed : @MonoidalClosed C _ (cartesian ξ hξ).toMonoidalCategory :=
  letI := cartesian ξ hξ
  { closed := fun A =>
      { rightAdj := Adjunction.rightAdjointOfEquiv (F := tensorLeft A) (G_obj := expC ξ A)
          (curryEquiv ξ hξ A) (fun X' X _ f g => curryEquiv_natural ξ hξ A X' X _ f g)
        adj := Adjunction.adjunctionOfEquivRight (F := tensorLeft A) (G_obj := expC ξ A)
          (curryEquiv ξ hξ A) (fun X' X _ f g => curryEquiv_natural ξ hξ A X' X _ f g) } }

/-! ## Consequences -/

/-- Hagino, Prop 3.3.2 in every model of the standard declarations: rule 8 of Def 3.3.1 (primitive
recursion) has exactly one solution, with `nat` the declared `ξnat`. -/
theorem primRec_existsUnique {A Y : C} (g : A ⟶ Y)
    (h : (letI := cartesian ξ hξ; Y ⊗ ((nno ξ hξ).N ⊗ A)) ⟶ Y) :
    letI := cartesian ξ hξ
    letI := closed ξ hξ
    ∃! f : (nno ξ hξ).N ⊗ A ⟶ Y, (nno ξ hξ).IsRec g h f :=
  letI := cartesian ξ hξ
  letI := closed ξ hξ
  (nno ξ hξ).primRec_existsUnique g h

end CPL.Examples.LibraryCCC
