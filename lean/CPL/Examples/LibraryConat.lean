module

public import CPL.Examples.LibraryCCC
public import CPL.Examples.SetModelConat
public import CPL.CDT.Conat
public import CPL.CSL.FreeModel

/-!
# `nat → conat` is a monomorphism in every model of Figure 3.1

Every model `ξ` of the declarations of Figure 3.1 in a category `C` gives, besides the cartesian
closed structure and the natural numbers object of `CPL.Examples.LibraryCCC`,

* binary coproducts `ξcoprod` (`CPL.Examples.LibraryConat.hasBinaryCoproducts`);
* a co-natural number object `⟨ξconat, ξpred⟩` in the sense of `CPL.Conat`
  (`CPL.Examples.LibraryConat.conatObj`).

`CPL.Conat` is stated with Mathlib's `𝟙_ C ⨿ X`, which is a chosen coproduct, only isomorphic
to the model's `coprod(1, X)` (`sumIso`). So the result of CPL/CDT/Conat.lean applies to every
model: the morphism `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat` of Hagino §3.3.6,
built from the model's own `copr`, `pr`, `in1`, `in2`, `case`, `zero` and `succ`, is a
monomorphism (`toConatC_mono`).

In particular this holds in the free model of the theory of Figure 3.1, the category of CPL's
expressions modulo its equations (Hagino, Prop 2.6.8; `free_toConatC_mono`). That the class of
the CPL expression `copr(pr(in1, in2 ∘ case(zero, succ)))` is `toConatC` there is not proved:
see `PLAN.md` §8.
-/

@[expose] public section

namespace CPL.Examples.LibraryConat

open CategoryTheory Limits MonoidalCategory CartesianMonoidalCategory CPL DeclSem
  DomainEq CDT.Library CPL.Examples.DomainEq CPL.Examples.LibraryCCC

universe v u

variable {C : Type u} [Category.{v} C] (ξ : S₁₀.Assignment C) (hξ : ξ.Models theory)

/-! ## Binary coproducts -/

include hξ in
/-- Hagino, Section 3.3.2: the model's `coprod` gives binary coproducts. -/
theorem hasBinaryCoproducts : HasBinaryCoproducts C :=
  have : ∀ {A B : C}, HasColimit (pair A B) := fun {A B} =>
    HasColimit.mk ⟨_, coprod_isColimit_seq ξ hξ A B⟩
  hasBinaryCoproducts_of_hasColimit_pair C

include hξ in
theorem coprod_modelsC : (ξ.reduct afterCoprod.hom).Models
    (S₃.declEqs coprod (SetModel.beforeCoprod.noFree CSig.empty_noFree) coprod_valid) :=
  DeclSeq.models_declEqs SetModel.beforeCoprod coprod coprod_valid afterCoprod ξ hξ

/-! ## `coprod(1, X)` -/

/-- The functor `X ↦ coprod(1, X)` of the declaration of `conat`. -/
abbrev conatGC : C ⥤ (Fin 1 → C) := rightE' conat_valid (ξ.reduct afterConat.hom) rfl Fin.elim0

/-- `ξcoprod`, as a functor of the parameters. -/
abbrev coprodFC := (ξ.reduct afterCoprod.hom).fn (S₃.newSym coprod)

/-- The arguments `(1, X)` of `coprod` in `coprod(1, X)`. -/
def conatArgC (X : C) :
    {P : Par coprod.extVar C // (conatGC ξ).obj X 0 = (coprodFC ξ).obj P} := ⟨_, rfl⟩

/-- The action of `X ↦ (1, X)` on morphisms. -/
def conatMapArgC {X Y : C} (h : X ⟶ Y) :
    {φ : (conatArgC ξ X).1 ⟶ (conatArgC ξ Y).1 // (conatGC ξ).map h 0 = (coprodFC ξ).map φ} :=
  ⟨_, rfl⟩

/-- `ξ1`, as the first argument of `coprod(1, X)`. -/
abbrev conatUC (X : C) : C := toCs (conatArgC ξ X).1 0

theorem conatUC_eq (X : C) : conatUC ξ X = oneC ξ :=
  congrArg (ξ.fn _).obj (funext fun j => j.elim0)

/-- `in1 : ξ1 → coprod(1, X)`, with `ξ1` as computed by the declaration. -/
noncomputable def inl₀C (X : C) : conatUC ξ X ⟶ (conatGC ξ).obj X 0 :=
  leftInjP (ξ.reduct afterCoprod.hom) id coprod_dom coprod_cod (conatArgC ξ X).1 0

/-- `in1 : 1 → coprod(1, X)`. -/
noncomputable def inlC (X : C) : oneC ξ ⟶ (conatGC ξ).obj X 0 :=
  eqToHom (conatUC_eq ξ X).symm ≫ inl₀C ξ X

/-- `in2 : X → coprod(1, X)`. -/
noncomputable def inrC (X : C) : X ⟶ (conatGC ξ).obj X 0 :=
  leftInjP (ξ.reduct afterCoprod.hom) id coprod_dom coprod_cod (conatArgC ξ X).1 1

include hξ in
/-- `coprod(1, X)` with `in1`, `in2` is a coproduct. -/
theorem coprod_universalC (X T : C) (f : oneC ξ ⟶ T) (g : X ⟶ T) :
    ∃! h : (conatGC ξ).obj X 0 ⟶ T, inlC ξ X ≫ h = f ∧ inrC ξ X ≫ h = g := by
  obtain ⟨h, hh, hu⟩ := leftInjP_universal _ coprod_valid _ rfl (id : Fin 2 → Fin 2) coprod_dom
    coprod_cod (coprod_modelsC ξ hξ) (conatArgC ξ X).1 T
    (Fin.cases (motive := fun i => toCs (conatArgC ξ X).1 (id i) ⟶ T)
      (eqToHom (conatUC_eq ξ X) ≫ f)
      (Fin.cases (motive := fun i => toCs (conatArgC ξ X).1 (id i.succ) ⟶ T) g
        (fun i => i.elim0)))
  have e : ∀ h' : (conatGC ξ).obj X 0 ⟶ T, inlC ξ X ≫ h' = f ↔
      inl₀C ξ X ≫ h' = eqToHom (conatUC_eq ξ X) ≫ f := fun h' => by
    rw [inlC, Category.assoc]
    exact ⟨fun hh => by rw [← hh, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp],
      fun hh => by rw [hh, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]⟩
  refine ⟨h, ⟨(e h).2 (hh 0), hh 1⟩, fun h' hh' => hu h' fun i => ?_⟩
  fin_cases i
  · exact (e h').1 hh'.1
  · exact hh'.2

include hξ in
theorem inlC_map {X Y : C} (h : X ⟶ Y) : inlC ξ X ≫ (conatGC ξ).map h 0 = inlC ξ Y := by
  have := leftInjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) coprod_dom coprod_cod
    (coprod_modelsC ξ hξ) (conatMapArgC ξ h).1 0 (SetModel.coprod_extVar 0) HEq.rfl
  obtain ⟨g, h1⟩ : ∃ g : conatUC ξ X ⟶ conatUC ξ Y,
      inl₀C ξ X ≫ (conatGC ξ).map h 0 = g ≫ inl₀C ξ Y :=
    ⟨_, (congrArg (inl₀C ξ X ≫ ·) (conatMapArgC ξ h).2).trans this⟩
  have hT : IsTerminal (conatUC ξ Y) :=
    (oneC_isTerminal ξ hξ).ofIso (eqToIso (conatUC_eq ξ Y).symm)
  rw [inlC, inlC, Category.assoc, h1, ← Category.assoc]
  exact congrArg (· ≫ inl₀C ξ Y) (hT.hom_ext _ _)

include hξ in
theorem inrC_map {X Y : C} (h : X ⟶ Y) : inrC ξ X ≫ (conatGC ξ).map h 0 = h ≫ inrC ξ Y := by
  have := leftInjP_natural _ _ _ rfl (id : Fin 2 → Fin 2) coprod_dom coprod_cod
    (coprod_modelsC ξ hξ) (conatMapArgC ξ h).1 1 (SetModel.coprod_extVar 1) HEq.rfl
  rw [(conatMapArgC ξ h).2]
  exact this

/-- `case(f, g) : coprod(1, X) → T`. -/
noncomputable def caseC {X T : C} (f : oneC ξ ⟶ T) (g : X ⟶ T) : (conatGC ξ).obj X 0 ⟶ T :=
  (coprod_universalC ξ hξ X T f g).choose

theorem inlC_caseC {X T : C} (f : oneC ξ ⟶ T) (g : X ⟶ T) : inlC ξ X ≫ caseC ξ hξ f g = f :=
  (coprod_universalC ξ hξ X T f g).choose_spec.1.1

theorem inrC_caseC {X T : C} (f : oneC ξ ⟶ T) (g : X ⟶ T) : inrC ξ X ≫ caseC ξ hξ f g = g :=
  (coprod_universalC ξ hξ X T f g).choose_spec.1.2

/-! ## Mathlib's `1 ⨿ X` and the model's `coprod(1, X)` -/

/-- `1 ⨿ X ≅ coprod(1, X)`, by `[in1, in2]`. -/
noncomputable def sumIso (X : C) :
    (letI := cartesian ξ hξ; haveI := hasBinaryCoproducts ξ hξ; 𝟙_ C ⨿ X) ≅
      (conatGC ξ).obj X 0 :=
  letI := cartesian ξ hξ
  haveI := hasBinaryCoproducts ξ hξ
  { hom := coprod.desc (inlC ξ X) (inrC ξ X)
    inv := caseC ξ hξ coprod.inl coprod.inr
    hom_inv_id := by
      ext
      · rw [coprod.inl_desc_assoc, Category.comp_id]
        exact inlC_caseC ξ hξ _ _
      · rw [coprod.inr_desc_assoc, Category.comp_id]
        exact inrC_caseC ξ hξ _ _
    inv_hom_id := (coprod_universalC ξ hξ X _ (inlC ξ X) (inrC ξ X)).unique
      ⟨by rw [← Category.assoc, inlC_caseC, coprod.inl_desc],
        by rw [← Category.assoc, inrC_caseC, coprod.inr_desc]⟩
      ⟨Category.comp_id _, Category.comp_id _⟩ }

theorem sumIso_hom (X : C) :
    letI := cartesian ξ hξ
    haveI := hasBinaryCoproducts ξ hξ
    (sumIso ξ hξ X).hom = coprod.desc (inlC ξ X) (inrC ξ X) := rfl

/-- `1 ⨿ h` and `coprod(1, h)` agree. -/
@[reassoc]
theorem map_sumIso_hom {X Y : C} (h : X ⟶ Y) :
    letI := cartesian ξ hξ
    haveI := hasBinaryCoproducts ξ hξ
    coprod.map (𝟙 _) h ≫ (sumIso ξ hξ Y).hom = (sumIso ξ hξ X).hom ≫ (conatGC ξ).map h 0 := by
  let _ := cartesian ξ hξ
  have := hasBinaryCoproducts ξ hξ
  ext
  · simp only [sumIso_hom, coprod.inl_map_assoc, coprod.inl_desc, coprod.inl_desc_assoc,
      Category.id_comp, inlC_map ξ hξ]
  · simp only [sumIso_hom, coprod.inr_map_assoc, coprod.inr_desc, coprod.inr_desc_assoc,
      inrC_map ξ hξ]

/-! ## The co-natural number object -/

/-- `ξconat`. -/
abbrev conatC : C := Lobj (ξ.reduct afterConat.hom) (Fin.elim0 : Fin 0 → C)

/-- `ξpred : conat → coprod(1, conat)`. -/
abbrev predC : conatC ξ ⟶ (conatGC ξ).obj (conatC ξ) 0 :=
  rightAlpha conat_valid (ξ.reduct afterConat.hom) rfl conat_dom Fin.elim0 0

include hξ in
/-- `ξconat` with `ξpred` is a final coalgebra of `X ↦ coprod(1, X)`. -/
theorem conat_universalC (B : C) (f : B ⟶ (conatGC ξ).obj B 0) :
    ∃! h : B ⟶ conatC ξ, h ≫ predC ξ = f ≫ (conatGC ξ).map h 0 := by
  obtain ⟨h, hh, hu⟩ := right_universal _ conat_valid _ rfl conat_dom
    (DeclSeq.models_declEqs beforeConat conat conat_valid afterConat ξ hξ) Fin.elim0 B
    (Fin.cases (motive := fun i => B ⟶ (conatGC ξ).obj B i) f (fun j => j.elim0))
  refine ⟨h, hh 0, fun h' hh' => hu h' fun i => ?_⟩
  fin_cases i
  exact hh'

/-- `copr(f)`, for `f : B → coprod(1, B)`. -/
noncomputable def coprC {B : C} (f : B ⟶ (conatGC ξ).obj B 0) : B ⟶ conatC ξ :=
  (conat_universalC ξ hξ B f).choose

theorem coprC_pred {B : C} (f : B ⟶ (conatGC ξ).obj B 0) :
    coprC ξ hξ f ≫ predC ξ = f ≫ (conatGC ξ).map (coprC ξ hξ f) 0 :=
  (conat_universalC ξ hξ B f).choose_spec.1

/-- Hagino, Section 3.3.6: `⟨ξconat, ξpred⟩` is a co-natural number object, with Mathlib's
`1 ⨿ X` in place of `coprod(1, X)`. -/
noncomputable def conatObj : @Conat C _ (cartesian ξ hξ) (hasBinaryCoproducts ξ hξ) :=
  letI := cartesian ξ hξ
  haveI := hasBinaryCoproducts ξ hξ
  { N := conatC ξ
    pred := predC ξ ≫ (sumIso ξ hξ _).inv
    copr := fun f => coprC ξ hξ (f ≫ (sumIso ξ hξ _).hom)
    copr_pred := fun f => by
      rw [← Category.assoc, coprC_pred, Category.assoc, Category.assoc,
        ← map_sumIso_hom_assoc, Iso.hom_inv_id, Category.comp_id]
    copr_unique := fun f h hh => (conat_universalC ξ hξ _ _).unique
      (by rw [Category.assoc, ← map_sumIso_hom, ← Category.assoc, ← hh, Category.assoc,
        Category.assoc, Iso.inv_hom_id, Category.comp_id]) (coprC_pred ξ hξ _) }

/-! ## `nat → conat` -/

/-- `ξnat`, as the object of `nno`. -/
noncomputable abbrev natN : C := @NNO.N C _ (cartesian ξ hξ) (nno ξ hξ)

/-- `pr(in1, in2 ∘ case(zero, succ)) : nat → coprod(1, nat)`, in the model. -/
noncomputable def predNatC : natN ξ hξ ⟶ (conatGC ξ).obj (natN ξ hξ) 0 :=
  letI := cartesian ξ hξ
  (nno ξ hξ).pr (inlC ξ _) (caseC ξ hξ (nno ξ hξ).zero (nno ξ hξ).succ ≫ inrC ξ _)

/-- `NNO.pred` is the model's `pr(in1, in2 ∘ case(zero, succ))`, up to `1 ⨿ nat ≅
coprod(1, nat)`. -/
theorem pred_sumIso_hom :
    letI := cartesian ξ hξ
    haveI := hasBinaryCoproducts ξ hξ
    (nno ξ hξ).pred ≫ (sumIso ξ hξ _).hom = predNatC ξ hξ := by
  let _ := cartesian ξ hξ
  have := hasBinaryCoproducts ξ hξ
  have hc : coprod.desc (inlC ξ (natN ξ hξ)) (inrC ξ (natN ξ hξ)) ≫
      caseC ξ hξ (nno ξ hξ).zero (nno ξ hξ).succ = coprod.desc (nno ξ hξ).zero (nno ξ hξ).succ := by
    ext
    · rw [coprod.inl_desc_assoc]
      exact (inlC_caseC ξ hξ _ _).trans (coprod.inl_desc _ _).symm
    · rw [coprod.inr_desc_assoc]
      exact (inrC_caseC ξ hξ _ _).trans (coprod.inr_desc _ _).symm
  refine (nno ξ hξ).pr_unique _ _ _ ?_ ?_
  · rw [NNO.zero_pred_assoc, sumIso_hom, coprod.inl_desc]
  · rw [NNO.succ_pred_assoc, sumIso_hom, coprod.inr_desc, Category.assoc,
      ← Category.assoc _ (caseC ξ hξ _ _), hc, NNO.pred_desc_assoc]

/-- Hagino, Section 3.3.6, in every model of Figure 3.1: every `h : nat → conat` with
`pred ∘ h = coprod(1, h) ∘ pr(in1, in2 ∘ case(zero, succ))` is a monomorphism. -/
theorem mono_of_coprC (h : natN ξ hξ ⟶ conatC ξ)
    (hh : h ≫ predC ξ = predNatC ξ hξ ≫ (conatGC ξ).map h 0) : Mono h := by
  let _ := cartesian ξ hξ
  let _ := closed ξ hξ
  have := hasBinaryCoproducts ξ hξ
  refine (nno ξ hξ).mono_of_pred (predC ξ ≫ (sumIso ξ hξ _).inv) h ?_
  rw [← Category.assoc, hh, ← pred_sumIso_hom]
  simp only [Category.assoc]
  rw [← map_sumIso_hom_assoc, Iso.hom_inv_id, Category.comp_id]

/-- Hagino, Section 3.3.6: `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat`, in the
model. -/
noncomputable def toConatC : natN ξ hξ ⟶ conatC ξ := coprC ξ hξ (predNatC ξ hξ)

/-- Hagino, Section 3.3.6 (an open question in the thesis), in every model of Figure 3.1:
`copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat` is a monomorphism. -/
theorem toConatC_mono : Mono (toConatC ξ hξ) :=
  mono_of_coprC ξ hξ _ (coprC_pred ξ hξ _)

/-- `toConatC` is `NNO.toConat` for `nno` and `conatObj`. -/
theorem toConatC_eq :
    letI := cartesian ξ hξ
    letI := closed ξ hξ
    haveI := hasBinaryCoproducts ξ hξ
    toConatC ξ hξ = (nno ξ hξ).toConat (conatObj ξ hξ) := by
  let _ := cartesian ξ hξ
  have := hasBinaryCoproducts ξ hξ
  show coprC ξ hξ _ = coprC ξ hξ _
  rw [pred_sumIso_hom]

/-! ## The free model -/

/-- The signature of Figure 3.1 has no functor symbol with a free argument. -/
theorem S₁₀_noFree : S₁₀.Γ.NoFree := seq.noFree CSig.empty_noFree

/-- Hagino, Section 3.3.6, in the free model of Figure 3.1 (Prop 2.6.8): in the category of
CPL's expressions modulo its equations, `copr(pr(in1, in2 ∘ case(zero, succ))) : nat → conat`
is a monomorphism. -/
theorem free_toConatC_mono :
    Mono (toConatC (FreeCat.assignment (Θ := theory) S₁₀_noFree)
      (FreeCat.models theory S₁₀_noFree)) :=
  toConatC_mono _ _

end CPL.Examples.LibraryConat
