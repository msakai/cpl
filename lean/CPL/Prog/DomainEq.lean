module

public import CPL.CDT.Universal
public import CPL.Prog.Computable
public import Mathlib.CategoryTheory.Endofunctor.Algebra
public import Mathlib.CategoryTheory.Limits.Shapes.Products

/-!
# Computable objects solve domain equations (Hagino, Theorems 4.4.1 and 4.4.2)

A computable left object `L` (every natural transformation is `αⱼ : Eⱼ(L, X⃗) → L`) is, in any
structure satisfying its equations and having the coproducts `∐ⱼ`, an initial algebra of the
endofunctor `X ↦ ∐ⱼ Eⱼ(X, A⃗)`. By Lambek's lemma (Mathlib's
`Endofunctor.Algebra.Initial.str_isIso`), `L(A⃗) ≅ ∐ⱼ Eⱼ(L(A⃗), A⃗)`, and any other algebra
(in particular any other solution `A ≅ ∐ⱼ Eⱼ(A, A⃗)`) receives a unique algebra morphism.
Dually, a right object `R` whose natural transformations are all `αⱼ : R → Eⱼ'(R, X⃗)` is a
terminal coalgebra of `X ↦ ∏ⱼ Eⱼ'(X, A⃗)`.

The first part of the file is plain category theory: an initial `F, Δ`-dialgebra (`F : C ⥤ Cᵐ`,
`Δ` the diagonal) is an initial algebra of `∐ᵢ Fᵢ` (`DomainEq.sumAlg_isInitial`), and dually.
The second part gets the universal property of such a dialgebra from Prop 3.4.4
(`DeclSem.leftAtOfC`, `DeclSem.rightAtOfC`).

Two objects with the universal property of an initial (terminal) dialgebra are isomorphic
(`DomainEq.leftIsoOfUniversal`, `rightIsoOfUniversal`); this identifies declared objects with
concrete ones (CPL/Examples/SetModel.lean).

The functor `Eⱼ(·, A⃗)` is `param (leftF ξ hl hD) (ofCs a)`, the `j`-th component of the functor
`F⃗(·, A⃗)` of Prop 3.4.4; its object at `X` is `Eⱼ.obj ξ.fn (X, A⃗)` (`DeclSem.leftF_obj`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Limits Opposite
open scoped CategoryTheory.Prod

universe w v₁ u₁

variable {C : Type u₁} [Category.{v₁} C] {ι : Type w}

namespace DomainEq

/-! ## Initial dialgebras of `F, Δ` and initial algebras of `∐ᵢ Fᵢ` -/

section Sum

variable [HasCoproductsOfShape ι C] (F : C ⥤ (ι → C))

/-- The endofunctor `X ↦ ∐ᵢ Fᵢ(X)`. -/
noncomputable abbrev sumF : C ⥤ C where
  obj X := ∐ F.obj X
  map h := Limits.Sigma.map fun i => F.map h i
  map_id X := by simp only [F.map_id]; exact Sigma.map_id
  map_comp f g := by simp only [F.map_comp]; exact (Sigma.map_comp_map _ _).symm

variable {F} {L : C} (η : ∀ i, F.obj L i ⟶ L)

/-- `⟨L, [η₁, …, ηₘ]⟩`, an algebra of `∐ᵢ Fᵢ`. -/
noncomputable def sumAlg : Endofunctor.Algebra (sumF F) := ⟨L, Sigma.desc η⟩

/-- The condition on algebra morphisms out of `sumAlg η`, componentwise. -/
theorem sumF_map_comp_iff {B : C} (s : (sumF F).obj B ⟶ B) (h : L ⟶ B) :
    (sumF F).map h ≫ s = Sigma.desc η ≫ h ↔ ∀ i, η i ≫ h = F.map h i ≫ Sigma.ι _ i ≫ s := by
  constructor
  · intro e i
    have := Sigma.ι _ i ≫= e
    rw [Sigma.ι_comp_desc_assoc] at this
    exact this.symm.trans (Sigma.ι_map_assoc _ _ _)
  · intro e
    refine Sigma.hom_ext _ _ fun i => ?_
    rw [Sigma.ι_comp_desc_assoc, e i]
    exact Sigma.ι_map_assoc _ _ _

/-- An initial `F, Δ`-dialgebra `⟨L, η⃗⟩` (for every `fᵢ : Fᵢ(B) → B` there is a unique
`h : L → B` with `h ∘ ηᵢ = fᵢ ∘ Fᵢ(h)`) is an initial algebra of `∐ᵢ Fᵢ`. -/
noncomputable def sumAlg_isInitial
    (hU : ∀ (B : C) (f : ∀ i, F.obj B i ⟶ B), ∃! h : L ⟶ B, ∀ i, η i ≫ h = F.map h i ≫ f i) :
    IsInitial (sumAlg η) :=
  IsInitial.ofUniqueHom
    (fun A => ⟨(hU A.a fun i => Sigma.ι _ i ≫ A.str).choose,
      (sumF_map_comp_iff η A.str _).2 (hU A.a _).choose_spec.1⟩)
    (fun A m => Endofunctor.Algebra.Hom.ext
      ((hU A.a fun i => Sigma.ι _ i ≫ A.str).unique
        ((sumF_map_comp_iff η A.str _).1 m.h) (hU A.a _).choose_spec.1))

end Sum

/-! ## Terminal dialgebras of `Δ, G` and terminal coalgebras of `∏ᵢ Gᵢ` -/

section Prod

variable [HasProductsOfShape ι C] (G : C ⥤ (ι → C))

/-- The endofunctor `X ↦ ∏ᵢ Gᵢ(X)`. -/
noncomputable abbrev prodF : C ⥤ C where
  obj X := ∏ᶜ G.obj X
  map h := Limits.Pi.map fun i => G.map h i
  map_id X := by simp only [G.map_id]; exact Limits.Pi.map_id
  map_comp f g := by simp only [G.map_comp]; exact (Limits.Pi.map_comp_map _ _).symm

variable {G} {R : C} (ε : ∀ i, R ⟶ G.obj R i)

/-- `⟨R, ⟨ε₁, …, εₘ⟩⟩`, a coalgebra of `∏ᵢ Gᵢ`. -/
noncomputable def prodCoalg : Endofunctor.Coalgebra (prodF G) := ⟨R, Pi.lift ε⟩

/-- The condition on coalgebra morphisms into `prodCoalg ε`, componentwise. -/
theorem prodF_map_comp_iff {B : C} (s : B ⟶ (prodF G).obj B) (h : B ⟶ R) :
    s ≫ (prodF G).map h = h ≫ Pi.lift ε ↔ ∀ i, h ≫ ε i = s ≫ Pi.π _ i ≫ G.map h i := by
  constructor
  · intro e i
    have := e =≫ Pi.π _ i
    rw [Category.assoc, Category.assoc, Pi.lift_comp_π] at this
    exact this.symm.trans (congrArg (s ≫ ·) (Pi.map_π _ _))
  · intro e
    refine Pi.hom_ext _ _ fun i => ?_
    rw [Category.assoc, Category.assoc, Pi.lift_comp_π, e i]
    exact congrArg (s ≫ ·) (Pi.map_π _ _)

/-- A terminal `Δ, G`-dialgebra `⟨R, ε⃗⟩` (for every `fᵢ : B → Gᵢ(B)` there is a unique
`h : B → R` with `εᵢ ∘ h = Gᵢ(h) ∘ fᵢ`) is a terminal coalgebra of `∏ᵢ Gᵢ`. -/
noncomputable def prodCoalg_isTerminal
    (hU : ∀ (B : C) (f : ∀ i, B ⟶ G.obj B i), ∃! h : B ⟶ R, ∀ i, h ≫ ε i = f i ≫ G.map h i) :
    IsTerminal (prodCoalg ε) :=
  IsTerminal.ofUniqueHom
    (fun A => ⟨(hU A.V fun i => A.str ≫ Pi.π _ i).choose,
      (prodF_map_comp_iff ε A.str _).2 fun i => by
        rw [(hU A.V _).choose_spec.1 i, Category.assoc]⟩)
    (fun A m => Endofunctor.Coalgebra.Hom.ext
      ((hU A.V fun i => A.str ≫ Pi.π _ i).unique
        (fun i => by rw [(prodF_map_comp_iff ε A.str _).1 m.h i, Category.assoc])
        (hU A.V _).choose_spec.1))

end Prod

/-! ## Uniqueness up to isomorphism

Two objects with the universal property of an initial `F, Δ`-dialgebra (or of a terminal
`Δ, G`-dialgebra) are isomorphic, by an isomorphism commuting with the structure maps. Unlike
`sumAlg_isInitial` this needs no coproducts. -/

section Unique

/-- Two initial `F, Δ`-dialgebras are isomorphic. -/
noncomputable def leftIsoOfUniversal (F : C ⥤ (ι → C)) {L L' : C} (η : ∀ i, F.obj L i ⟶ L)
    (η' : ∀ i, F.obj L' i ⟶ L')
    (hU : ∀ (B : C) (f : ∀ i, F.obj B i ⟶ B), ∃! h : L ⟶ B, ∀ i, η i ≫ h = F.map h i ≫ f i)
    (hU' : ∀ (B : C) (f : ∀ i, F.obj B i ⟶ B), ∃! h : L' ⟶ B, ∀ i, η' i ≫ h = F.map h i ≫ f i) :
    L ≅ L' where
  hom := (hU L' η').choose
  inv := (hU' L η).choose
  hom_inv_id := (hU L η).unique
    (fun i => by
      rw [← Category.assoc, (hU L' η').choose_spec.1 i, Category.assoc,
        (hU' L η).choose_spec.1 i, ← Category.assoc, F.map_comp]
      rfl)
    (fun i => by rw [Category.comp_id, F.map_id]; exact (Category.id_comp _).symm)
  inv_hom_id := (hU' L' η').unique
    (fun i => by
      rw [← Category.assoc, (hU' L η).choose_spec.1 i, Category.assoc,
        (hU L' η').choose_spec.1 i, ← Category.assoc, F.map_comp]
      rfl)
    (fun i => by rw [Category.comp_id, F.map_id]; exact (Category.id_comp _).symm)

theorem leftIsoOfUniversal_comm (F : C ⥤ (ι → C)) {L L' : C} (η : ∀ i, F.obj L i ⟶ L)
    (η' : ∀ i, F.obj L' i ⟶ L')
    (hU : ∀ (B : C) (f : ∀ i, F.obj B i ⟶ B), ∃! h : L ⟶ B, ∀ i, η i ≫ h = F.map h i ≫ f i)
    (hU' : ∀ (B : C) (f : ∀ i, F.obj B i ⟶ B), ∃! h : L' ⟶ B, ∀ i, η' i ≫ h = F.map h i ≫ f i)
    (i : ι) : η i ≫ (leftIsoOfUniversal F η η' hU hU').hom =
      F.map (leftIsoOfUniversal F η η' hU hU').hom i ≫ η' i :=
  (hU L' η').choose_spec.1 i

/-- Two terminal `Δ, G`-dialgebras are isomorphic. -/
noncomputable def rightIsoOfUniversal (G : C ⥤ (ι → C)) {R R' : C} (ε : ∀ i, R ⟶ G.obj R i)
    (ε' : ∀ i, R' ⟶ G.obj R' i)
    (hU : ∀ (B : C) (f : ∀ i, B ⟶ G.obj B i), ∃! h : B ⟶ R, ∀ i, h ≫ ε i = f i ≫ G.map h i)
    (hU' : ∀ (B : C) (f : ∀ i, B ⟶ G.obj B i), ∃! h : B ⟶ R', ∀ i, h ≫ ε' i = f i ≫ G.map h i) :
    R ≅ R' where
  hom := (hU' R ε).choose
  inv := (hU R' ε').choose
  hom_inv_id := (hU R ε).unique
    (fun i => by
      rw [Category.assoc, (hU R' ε').choose_spec.1 i, ← Category.assoc,
        (hU' R ε).choose_spec.1 i, Category.assoc, G.map_comp]
      rfl)
    (fun i => by rw [Category.id_comp, G.map_id]; exact (Category.comp_id _).symm)
  inv_hom_id := (hU' R' ε').unique
    (fun i => by
      rw [Category.assoc, (hU' R ε).choose_spec.1 i, ← Category.assoc,
        (hU R' ε').choose_spec.1 i, Category.assoc, G.map_comp]
      rfl)
    (fun i => by rw [Category.id_comp, G.map_id]; exact (Category.comp_id _).symm)

theorem rightIsoOfUniversal_comm (G : C ⥤ (ι → C)) {R R' : C} (ε : ∀ i, R ⟶ G.obj R i)
    (ε' : ∀ i, R' ⟶ G.obj R' i)
    (hU : ∀ (B : C) (f : ∀ i, B ⟶ G.obj B i), ∃! h : B ⟶ R, ∀ i, h ≫ ε i = f i ≫ G.map h i)
    (hU' : ∀ (B : C) (f : ∀ i, B ⟶ G.obj B i), ∃! h : B ⟶ R', ∀ i, h ≫ ε' i = f i ≫ G.map h i)
    (i : ι) : (rightIsoOfUniversal G ε ε' hU hU').hom ≫ ε' i =
      ε i ≫ G.map (rightIsoOfUniversal G ε ε' hU hU').hom i :=
  (hU' R ε).choose_spec.1 i

end Unique

end DomainEq

namespace DeclSem

open DomainEq

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

/-! ## Computable left objects -/

section Left

variable (hl : D.side = .left) (hcod : ∀ i, D.cod i = Decl.self)

omit [Category.{v₁} C] in
include hl in
/-- The natural transformations of a computable left object (LC) all end at `L`. -/
theorem cod_self_of_computable {p : SymPred S.Γ} (hc : D.Computable p) (i : Fin D.m) :
    D.cod i = Decl.self := by
  unfold Decl.Computable at hc
  rw [hl] at hc
  exact FExp.isVar_iff.1 (hc i)

/-- The functor `X ↦ (E₁(X, A⃗), …, Eₘ(X, A⃗))` of a left object. -/
abbrev leftE (a : Fin D.n → C) : C ⥤ (Fin D.m → C) := param (leftF ξ hl hD) (ofCs a)

/-- `ξαⱼ : Eⱼ(ξL(A⃗), A⃗) → ξL(A⃗)` for a computable left object. -/
def leftAlpha (a : Fin D.n → C) (i : Fin D.m) : (leftE hD ξ hl a).obj (Lobj ξ a) i ⟶ Lobj ξ a :=
  leftEta hD ξ hl a i ≫ eqToHom ((leftG_obj hD ξ hl _ a i).trans (obj_E'_self ξ hcod _ a i))

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hξ in
/-- A computable left object is an initial `E⃗(·, A⃗), Δ`-dialgebra: for any `fⱼ : Eⱼ(B, A⃗) → B`
there is a unique `h : L(A⃗) → B` with `h ∘ αⱼ = fⱼ ∘ Eⱼ(h, A⃗)`, namely `ψ(f⃗)`. -/
theorem left_universal (a : Fin D.n → C) (B : C) (f : ∀ i, (leftE hD ξ hl a).obj B i ⟶ B) :
    ∃! h : Lobj ξ a ⟶ B,
      ∀ i, leftAlpha hD ξ hl hcod a i ≫ h = (leftE hD ξ hl a).map h i ≫ f i := by
  let L := leftAtOfC hS hD ξ hl hξ a
  let Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a) :=
    ⟨B, fun i => f i ≫ eqToHom ((obj_E'_self ξ hcod B a i).symm.trans
      (leftG_obj hD ξ hl B a i).symm)⟩
  have key : ∀ h : Lobj ξ a ⟶ B,
      (L.eta ≫ (leftG ξ hl hD).map (h ×ₘ 𝟙 (op (ofCs a))) =
        (leftF ξ hl hD).map (h ×ₘ 𝟙 (ofCs a)) ≫ Y.str) ↔
      ∀ i, leftAlpha hD ξ hl hcod a i ≫ h = (leftE hD ξ hl a).map h i ≫ f i := fun h => by
    have hl' : ∀ i, (L.eta ≫ (leftG ξ hl hD).map (h ×ₘ 𝟙 (op (ofCs a)))) i ≍
        leftAlpha hD ξ hl hcod a i ≫ h :=
      fun i => heq_comp rfl ((leftG_obj hD ξ hl _ a i).trans (obj_E'_self ξ hcod _ a i))
        ((leftG_obj hD ξ hl B a i).trans (obj_E'_self ξ hcod B a i))
        (comp_eqToHom_heq _ _).symm (leftG_map_heq hD ξ hl hcod a h i)
    have hr' : ∀ i, ((leftF ξ hl hD).map (h ×ₘ 𝟙 (ofCs a)) ≫ Y.str) i ≍
        (leftE hD ξ hl a).map h i ≫ f i :=
      fun i => heq_comp rfl rfl ((leftG_obj hD ξ hl B a i).trans (obj_E'_self ξ hcod B a i))
        HEq.rfl (comp_eqToHom_heq _ _)
    constructor
    · intro hc i
      exact eq_of_heq ((hl' i).symm.trans ((heq_of_eq (congrFun hc i)).trans (hr' i)))
    · intro hc
      funext i
      exact eq_of_heq ((hl' i).trans ((heq_of_eq (hc i)).trans (hr' i).symm))
  exact ⟨L.desc Y, (key _).1 (L.desc_comm Y), fun h hh => L.desc_unique Y h ((key h).2 hh)⟩

variable [HasCoproductsOfShape (Fin D.m) C]

include hS hξ

/-- Hagino, Thm 4.4.1: in a structure satisfying the equations of a computable left object `L`
and having `m`-ary coproducts, `⟨L(A⃗), [α₁, …, αₘ]⟩` is an initial algebra of
`X ↦ ∐ⱼ Eⱼ(X, A⃗)`. -/
noncomputable def left_isInitial (a : Fin D.n → C) :
    IsInitial (sumAlg (leftAlpha hD ξ hl hcod a)) :=
  sumAlg_isInitial _ (left_universal hS hD ξ hl hcod hξ a)

/-- Hagino, Thm 4.4.1: `L(A⃗) ≅ ∐ⱼ Eⱼ(L(A⃗), A⃗)`, by `[α₁, …, αₘ]`. -/
theorem left_isIso (a : Fin D.n → C) : IsIso (Sigma.desc (leftAlpha hD ξ hl hcod a)) :=
  Endofunctor.Algebra.Initial.str_isIso (left_isInitial hS hD ξ hl hcod hξ a)

/-- Hagino, Thm 4.4.1: the isomorphism `∐ⱼ Eⱼ(L(A⃗), A⃗) ≅ L(A⃗)`. -/
noncomputable def leftIso (a : Fin D.n → C) :
    (sumF (leftE hD ξ hl a)).obj (Lobj ξ a) ≅ Lobj ξ a :=
  haveI := left_isIso hS hD ξ hl hcod hξ a
  asIso (Sigma.desc (leftAlpha hD ξ hl hcod a))

/-- Hagino, Thm 4.4.1: for any `A` with `i : ∐ⱼ Eⱼ(A, A⃗) → A` (in particular an isomorphism),
there is a unique `h : L(A⃗) → A` with `h ∘ [α⃗] = i ∘ ∐ⱼ Eⱼ(h, A⃗)`. -/
theorem left_unique (a : Fin D.n → C) (A : C) (i : (sumF (leftE hD ξ hl a)).obj A ⟶ A) :
    ∃! h : Lobj ξ a ⟶ A,
      (sumF (leftE hD ξ hl a)).map h ≫ i = Sigma.desc (leftAlpha hD ξ hl hcod a) ≫ h := by
  let I := left_isInitial hS hD ξ hl hcod hξ a
  exact ⟨(I.to ⟨A, i⟩).f, (I.to ⟨A, i⟩).h, fun h hh =>
    congrArg Endofunctor.Algebra.Hom.f (I.hom_ext (⟨h, hh⟩ : sumAlg _ ⟶ ⟨A, i⟩) (I.to _))⟩

end Left

/-! ## Right objects with `αⱼ : R → Eⱼ'` -/

section Right

variable (hr : D.side = .right) (hdom : ∀ i, D.dom i = Decl.self)

/-- The functor `X ↦ (E₁'(X, A⃗), …, Eₘ'(X, A⃗))` of a right object. -/
abbrev rightE' (a : Fin D.n → C) : C ⥤ (Fin D.m → C) := param (rightG ξ hr hD) (ofCs a)

/-- `ξαⱼ : ξR(A⃗) → Eⱼ'(ξR(A⃗), A⃗)` for a right object with every `Eⱼ = R`. -/
def rightAlpha (a : Fin D.n → C) (i : Fin D.m) : Lobj ξ a ⟶ (rightE' hD ξ hr a).obj (Lobj ξ a) i :=
  eqToHom ((obj_E_self ξ hdom _ a i).symm.trans (rightF_obj hD ξ hr _ a i).symm) ≫
    rightEps hD ξ hr a i

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hξ in
/-- A right object with every `Eⱼ = R` is a terminal `Δ, E⃗'(·, A⃗)`-dialgebra: for any
`fⱼ : B → Eⱼ'(B, A⃗)` there is a unique `h : B → R(A⃗)` with `αⱼ ∘ h = Eⱼ'(h, A⃗) ∘ fⱼ`, namely
`ψ(f⃗)`. -/
theorem right_universal (a : Fin D.n → C) (B : C) (f : ∀ i, B ⟶ (rightE' hD ξ hr a).obj B i) :
    ∃! h : B ⟶ Lobj ξ a,
      ∀ i, h ≫ rightAlpha hD ξ hr hdom a i = f i ≫ (rightE' hD ξ hr a).map h i := by
  let R := rightAtOfC hS hD ξ hr hξ a
  let Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a) :=
    ⟨B, fun i => eqToHom ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i)) ≫ f i⟩
  have key : ∀ h : B ⟶ Lobj ξ a,
      (Y.str ≫ (rightG ξ hr hD).map (h ×ₘ 𝟙 (ofCs a)) =
        (rightF ξ hr hD).map (h ×ₘ 𝟙 (op (ofCs a))) ≫ R.eps) ↔
      ∀ i, h ≫ rightAlpha hD ξ hr hdom a i = f i ≫ (rightE' hD ξ hr a).map h i := fun h => by
    have hl' : ∀ i, (Y.str ≫ (rightG ξ hr hD).map (h ×ₘ 𝟙 (ofCs a))) i ≍
        f i ≫ (rightE' hD ξ hr a).map h i :=
      fun i => heq_comp ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i)) rfl rfl
        (eqToHom_comp_heq _ _) HEq.rfl
    have hr' : ∀ i, ((rightF ξ hr hD).map (h ×ₘ 𝟙 (op (ofCs a))) ≫ R.eps) i ≍
        h ≫ rightAlpha hD ξ hr hdom a i :=
      fun i => heq_comp ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i))
        ((rightF_obj hD ξ hr _ a i).trans (obj_E_self ξ hdom _ a i)) rfl
        (rightF_map_heq hD ξ hr hdom a h i) (eqToHom_comp_heq _ _).symm
    constructor
    · intro hc i
      exact eq_of_heq ((hr' i).symm.trans ((heq_of_eq (congrFun hc i)).symm.trans (hl' i)))
    · intro hc
      funext i
      exact eq_of_heq ((hl' i).trans ((heq_of_eq (hc i)).symm.trans (hr' i).symm))
  exact ⟨R.lift Y, (key _).1 (R.lift_comm Y), fun h hh => R.lift_unique Y h ((key h).2 hh)⟩

variable [HasProductsOfShape (Fin D.m) C]

include hS hξ

/-- Hagino, Thm 4.4.2: in a structure satisfying the equations of a right object `R` with every
`αⱼ : R → Eⱼ'(R, X⃗)` and having `m`-ary products, `⟨R(A⃗), ⟨α₁, …, αₘ⟩⟩` is a terminal
coalgebra of `X ↦ ∏ⱼ Eⱼ'(X, A⃗)`. -/
noncomputable def right_isTerminal (a : Fin D.n → C) :
    IsTerminal (prodCoalg (rightAlpha hD ξ hr hdom a)) :=
  prodCoalg_isTerminal _ (right_universal hS hD ξ hr hdom hξ a)

/-- Hagino, Thm 4.4.2: `R(A⃗) ≅ ∏ⱼ Eⱼ'(R(A⃗), A⃗)`, by `⟨α₁, …, αₘ⟩`. -/
theorem right_isIso (a : Fin D.n → C) : IsIso (Pi.lift (rightAlpha hD ξ hr hdom a)) :=
  Endofunctor.Coalgebra.Terminal.str_isIso (right_isTerminal hS hD ξ hr hdom hξ a)

/-- Hagino, Thm 4.4.2: the isomorphism `R(A⃗) ≅ ∏ⱼ Eⱼ'(R(A⃗), A⃗)`. -/
noncomputable def rightIso (a : Fin D.n → C) :
    Lobj ξ a ≅ (prodF (rightE' hD ξ hr a)).obj (Lobj ξ a) :=
  haveI := right_isIso hS hD ξ hr hdom hξ a
  asIso (Pi.lift (rightAlpha hD ξ hr hdom a))

/-- Hagino, Thm 4.4.2: for any `A` with `i : A → ∏ⱼ Eⱼ'(A, A⃗)` (in particular an isomorphism),
there is a unique `h : A → R(A⃗)` with `⟨α⃗⟩ ∘ h = ∏ⱼ Eⱼ'(h, A⃗) ∘ i`. -/
theorem right_unique (a : Fin D.n → C) (A : C) (i : A ⟶ (prodF (rightE' hD ξ hr a)).obj A) :
    ∃! h : A ⟶ Lobj ξ a,
      i ≫ (prodF (rightE' hD ξ hr a)).map h = h ≫ Pi.lift (rightAlpha hD ξ hr hdom a) := by
  let T := right_isTerminal hS hD ξ hr hdom hξ a
  exact ⟨(T.from ⟨A, i⟩).f, (T.from ⟨A, i⟩).h, fun h hh =>
    congrArg Endofunctor.Coalgebra.Hom.f (T.hom_ext (⟨h, hh⟩ : ⟨A, i⟩ ⟶ prodCoalg _) (T.from _))⟩

end Right

end DeclSem

end CPL
