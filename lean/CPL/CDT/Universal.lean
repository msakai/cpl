module

public import CPL.CDT.SemanticsInitial

/-!
# Universal properties of projection and injection declarations (Hagino, Section 3.3)

A right declaration whose natural transformations are all `αᵢ : R → Xₖᵢ`
(`right object R(X⃗) with ψ is α₁: R → Xₖ₁; …; αₘ: R → Xₖₘ end object`, e.g. `1` and `prod`)
declares a limit of a discrete diagram: in a model, for any morphisms `fᵢ : B → Aₖᵢ` there is a
unique `h : B → R(A⃗)` with `αᵢ ∘ h = fᵢ` (`DeclSem.right_proj_universal`). Dually, a left
declaration with all `αᵢ : Xₖᵢ → L` (e.g. `0` and `coprod`) declares a colimit
(`DeclSem.left_inj_universal`).

Both follow from Prop 3.4.4 on objects (`DeclSem.rightAtOfC`, `DeclSem.leftAtOfC`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Opposite FExp AExp
open scoped CategoryTheory.Prod

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace DeclSem

/-! ## The functors `ξ(X)` and `ξ(Xⱼ)` -/

/-- `ξλ(X, X⃗).X` maps `(h, I)` to `h`. -/
theorem interp_self_map_heq {Γ : FSig} {n : ℕ} (ξf : Γ.Assignment C) (Ex : FExp Γ (n + 1))
    (hEx : Ex = .var 0) {Q : Type*} [Category Q] (Φ : C × Q ⥤ ∀ k, VarCat C (Ex.varity k))
    {X X' : C} (h : X ⟶ X') (q : Q) (hΦ : Φ.map (h ×ₘ 𝟙 q) 0 ≍ h) :
    (Ex.interp ξf).map (Φ.map (h ×ₘ 𝟙 q)) ≍ h := by
  subst hEx
  exact HEq.trans (VarCat.toC_map_heq _ (FExp.one_le_varity_var 0) (by simp [Var.one_def])
    (Φ.map (h ×ₘ 𝟙 q) 0)) hΦ

/-- `ξλ(X, X⃗).Xⱼ` maps `(h, I)` to `I`. -/
theorem interp_param_map_heq {Γ : FSig} {n : ℕ} (ξf : Γ.Assignment C) (Ex : FExp Γ (n + 1))
    (j : Fin n) (hEx : Ex = .var j.succ) {Q : Type*} [Category Q]
    (Φ : C × Q ⥤ ∀ k, VarCat C (Ex.varity k)) {X X' : C} (h : X ⟶ X') (q : Q) (x : C)
    (hΦ : Φ.map (h ×ₘ 𝟙 q) j.succ ≍ 𝟙 x) :
    (Ex.interp ξf).map (Φ.map (h ×ₘ 𝟙 q)) ≍ 𝟙 x := by
  subst hEx
  exact HEq.trans (VarCat.toC_map_heq _ (FExp.one_le_varity_var j.succ)
    (by simp [Var.one_def]) (Φ.map (h ×ₘ 𝟙 q) j.succ)) hΦ

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

/-! ## Right objects with projections -/

section Right

variable (hr : D.side = .right) (k : Fin D.m → Fin D.n)
  (hdom : ∀ i, D.dom i = Decl.self) (hcod : ∀ i, D.cod i = Decl.param (k i))

include hdom in
theorem E_eq_self (i : Fin D.m) : DeclEq.E S D i = .var 0 := by
  simp only [DeclEq.E, Decl.facPremDom, hdom]
  rfl

include hcod in
theorem E'_eq_param (i : Fin D.m) : DeclEq.E' S D i = .var (k i).succ := by
  simp only [DeclEq.E', Decl.facPremCod, hcod]
  rfl

include hdom in
theorem obj_E_self (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (DeclEq.E S D i).obj ξ.fn (Fin.cons X a) = X := by
  rw [E_eq_self hdom, obj_var]
  rfl

include hcod in
theorem obj_E'_param (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (DeclEq.E' S D i).obj ξ.fn (Fin.cons X a) = a (k i) := by
  rw [E'_eq_param k hcod, obj_var]
  rfl

/-- The projection `ξαᵢ : ξR(A⃗) → Aₖᵢ`. -/
def rightProj (a : Fin D.n → C) (i : Fin D.m) : Lobj ξ a ⟶ a (k i) :=
  eqToHom ((ntDom_obj ξ a i).trans (obj_E_self ξ hdom _ a i)).symm ≫ ξ.nt (S.newNT D i) a ≫
    eqToHom ((ntCod_obj ξ a i).trans (obj_E'_param ξ k hcod _ a i))

include hdom in
theorem rightF_map_heq (a : Fin D.n → C) {X X' : C} (h : X ⟶ X') (i : Fin D.m) :
    (rightF ξ hr hD).map (h ×ₘ 𝟙 (op (ofCs a))) i ≍ h :=
  interp_self_map_heq ξ.fn _ (E_eq_self hdom i) _ h _ (VarCat.embed_map_heq_self
    ((DeclEq.E S D i).varity 0) .pos _ (by rw [E_eq_self hdom]; simp [Var.one_def]) h)

include hcod in
theorem rightG_map_heq (a : Fin D.n → C) {X X' : C} (h : X ⟶ X') (i : Fin D.m) :
    (rightG ξ hr hD).map (h ×ₘ 𝟙 (ofCs a)) i ≍ 𝟙 (a (k i)) :=
  interp_param_map_heq ξ.fn _ (k i) (E'_eq_param k hcod i) _ h _ (a (k i))
    ((heq_of_eq (covArgs_map_succ _ _ _ h _ (k i))).trans
      ((id_heq_id (congrFun (covArgs_obj _ _ _ X a) (k i).succ)).trans
        (VarCat.id_heq _ (by rw [E'_eq_param k hcod]; simp [Var.one_def]) _)))

theorem rightEps_heq (a : Fin D.n → C) (i : Fin D.m) :
    rightEps hD ξ hr a i ≍ rightProj ξ k hdom hcod a i :=
  (eqToHom_comp_comp_eqToHom_heq _ _ _).trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hr hξ in
/-- Hagino, Section 3.3: a right object declared by projections `αᵢ : R → Xₖᵢ` is a limit of
the discrete diagram `Aₖ₁, …, Aₖₘ`: for any `fᵢ : B → Aₖᵢ` there is a unique `h : B → R(A⃗)`
with `αᵢ ∘ h = fᵢ`, namely `ψ(f⃗)`. -/
theorem right_proj_universal (a : Fin D.n → C) (B : C) (f : ∀ i, B ⟶ a (k i)) :
    ∃! h : B ⟶ Lobj ξ a, ∀ i, h ≫ rightProj ξ k hdom hcod a i = f i := by
  let R := rightAtOfC hS hD ξ hr hξ a
  let Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a) :=
    ⟨B, fun i => eqToHom ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i)) ≫
      f i ≫ eqToHom ((obj_E'_param ξ k hcod B a i).symm.trans (rightG_obj hD ξ hr B a i).symm)⟩
  -- the commutation condition of a morphism `Y ⟶ R`, componentwise
  have key : ∀ h : B ⟶ Lobj ξ a,
      (Y.str ≫ (rightG ξ hr hD).map (h ×ₘ 𝟙 (ofCs a)) =
        (rightF ξ hr hD).map (h ×ₘ 𝟙 (op (ofCs a))) ≫ R.eps) ↔
      ∀ i, h ≫ rightProj ξ k hdom hcod a i = f i := fun h => by
    have hl : ∀ i, (Y.str ≫ (rightG ξ hr hD).map (h ×ₘ 𝟙 (ofCs a))) i ≍ f i ≫ 𝟙 (a (k i)) :=
      fun i => heq_comp ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i))
        ((rightG_obj hD ξ hr B a i).trans (obj_E'_param ξ k hcod B a i))
        ((rightG_obj hD ξ hr _ a i).trans (obj_E'_param ξ k hcod _ a i))
        (eqToHom_comp_comp_eqToHom_heq _ _ _) (rightG_map_heq hD ξ hr k hcod a h i)
    have hr' : ∀ i, ((rightF ξ hr hD).map (h ×ₘ 𝟙 (op (ofCs a))) ≫ R.eps) i ≍
        h ≫ rightProj ξ k hdom hcod a i :=
      fun i => heq_comp ((rightF_obj hD ξ hr B a i).trans (obj_E_self ξ hdom B a i))
        ((rightF_obj hD ξ hr _ a i).trans (obj_E_self ξ hdom _ a i))
        ((rightG_obj hD ξ hr _ a i).trans (obj_E'_param ξ k hcod _ a i))
        (rightF_map_heq hD ξ hr hdom a h i) (rightEps_heq hD ξ hr k hdom hcod a i)
    constructor
    · intro hc i
      have := (hl i).symm.trans ((heq_of_eq (congrFun hc i)).trans (hr' i))
      rw [Category.comp_id] at this
      exact (eq_of_heq this).symm
    · intro hc
      funext i
      refine eq_of_heq ((hl i).trans (HEq.trans ?_ (hr' i).symm))
      rw [Category.comp_id, hc i]
  refine ⟨R.lift Y, (key _).1 (R.lift_comm Y), fun h hh => R.lift_unique Y h ((key h).2 hh)⟩

end Right

/-! ## Left objects with injections -/

section Left

variable (hl : D.side = .left) (k : Fin D.m → Fin D.n)
  (hdom : ∀ i, D.dom i = Decl.param (k i)) (hcod : ∀ i, D.cod i = Decl.self)

include hdom in
theorem E_eq_param (i : Fin D.m) : DeclEq.E S D i = .var (k i).succ := by
  simp only [DeclEq.E, Decl.facPremDom, hdom]
  rfl

include hcod in
theorem E'_eq_self (i : Fin D.m) : DeclEq.E' S D i = .var 0 := by
  simp only [DeclEq.E', Decl.facPremCod, hcod]
  rfl

include hdom in
theorem obj_E_param (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (DeclEq.E S D i).obj ξ.fn (Fin.cons X a) = a (k i) := by
  rw [E_eq_param k hdom, obj_var]
  rfl

include hcod in
theorem obj_E'_self (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (DeclEq.E' S D i).obj ξ.fn (Fin.cons X a) = X := by
  rw [E'_eq_self hcod, obj_var]
  rfl

/-- The injection `ξαᵢ : Aₖᵢ → ξL(A⃗)`. -/
def leftInj (a : Fin D.n → C) (i : Fin D.m) : a (k i) ⟶ Lobj ξ a :=
  eqToHom ((obj_E_param ξ k hdom _ a i).symm.trans (ntDom_obj ξ a i).symm) ≫
    ξ.nt (S.newNT D i) a ≫ eqToHom ((ntCod_obj ξ a i).trans (obj_E'_self ξ hcod _ a i))

include hdom in
theorem leftF_map_heq (a : Fin D.n → C) {X X' : C} (h : X ⟶ X') (i : Fin D.m) :
    (leftF ξ hl hD).map (h ×ₘ 𝟙 (ofCs a)) i ≍ 𝟙 (a (k i)) :=
  interp_param_map_heq ξ.fn _ (k i) (E_eq_param k hdom i) _ h _ (a (k i))
    ((heq_of_eq (covArgs_map_succ _ _ _ h _ (k i))).trans
      ((id_heq_id (congrFun (covArgs_obj _ _ _ X a) (k i).succ)).trans
        (VarCat.id_heq _ (by rw [E_eq_param k hdom]; simp [Var.one_def]) _)))

include hcod in
theorem leftG_map_heq (a : Fin D.n → C) {X X' : C} (h : X ⟶ X') (i : Fin D.m) :
    (leftG ξ hl hD).map (h ×ₘ 𝟙 (op (ofCs a))) i ≍ h :=
  interp_self_map_heq ξ.fn _ (E'_eq_self hcod i) _ h _ (VarCat.embed_map_heq_self
    ((DeclEq.E' S D i).varity 0) .pos _ (by rw [E'_eq_self hcod]; simp [Var.one_def]) h)

theorem leftEta_heq (a : Fin D.n → C) (i : Fin D.m) :
    leftEta hD ξ hl a i ≍ leftInj ξ k hdom hcod a i :=
  (eqToHom_comp_comp_eqToHom_heq _ _ _).trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hl hξ in
/-- Hagino, Section 3.3: a left object declared by injections `αᵢ : Xₖᵢ → L` is a colimit of
the discrete diagram `Aₖ₁, …, Aₖₘ`: for any `fᵢ : Aₖᵢ → B` there is a unique `h : L(A⃗) → B`
with `h ∘ αᵢ = fᵢ`, namely `ψ(f⃗)`. -/
theorem left_inj_universal (a : Fin D.n → C) (B : C) (f : ∀ i, a (k i) ⟶ B) :
    ∃! h : Lobj ξ a ⟶ B, ∀ i, leftInj ξ k hdom hcod a i ≫ h = f i := by
  let L := leftAtOfC hS hD ξ hl hξ a
  let Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a) :=
    ⟨B, fun i => eqToHom ((leftF_obj hD ξ hl B a i).trans (obj_E_param ξ k hdom B a i)) ≫
      f i ≫ eqToHom ((obj_E'_self ξ hcod B a i).symm.trans (leftG_obj hD ξ hl B a i).symm)⟩
  have key : ∀ h : Lobj ξ a ⟶ B,
      (L.eta ≫ (leftG ξ hl hD).map (h ×ₘ 𝟙 (op (ofCs a))) =
        (leftF ξ hl hD).map (h ×ₘ 𝟙 (ofCs a)) ≫ Y.str) ↔
      ∀ i, leftInj ξ k hdom hcod a i ≫ h = f i := fun h => by
    have hl' : ∀ i, (L.eta ≫ (leftG ξ hl hD).map (h ×ₘ 𝟙 (op (ofCs a)))) i ≍
        leftInj ξ k hdom hcod a i ≫ h :=
      fun i => heq_comp ((leftF_obj hD ξ hl _ a i).trans (obj_E_param ξ k hdom _ a i))
        ((leftG_obj hD ξ hl _ a i).trans (obj_E'_self ξ hcod _ a i))
        ((leftG_obj hD ξ hl B a i).trans (obj_E'_self ξ hcod B a i))
        (leftEta_heq hD ξ hl k hdom hcod a i) (leftG_map_heq hD ξ hl hcod a h i)
    have hr' : ∀ i, ((leftF ξ hl hD).map (h ×ₘ 𝟙 (ofCs a)) ≫ Y.str) i ≍ 𝟙 (a (k i)) ≫ f i :=
      fun i => heq_comp ((leftF_obj hD ξ hl _ a i).trans (obj_E_param ξ k hdom _ a i))
        ((leftF_obj hD ξ hl B a i).trans (obj_E_param ξ k hdom B a i))
        ((leftG_obj hD ξ hl B a i).trans (obj_E'_self ξ hcod B a i))
        (leftF_map_heq hD ξ hl k hdom a h i) (eqToHom_comp_comp_eqToHom_heq _ _ _)
    constructor
    · intro hc i
      have := (hl' i).symm.trans ((heq_of_eq (congrFun hc i)).trans (hr' i))
      rw [Category.id_comp] at this
      exact eq_of_heq this
    · intro hc
      funext i
      refine eq_of_heq ((hl' i).trans (HEq.trans ?_ (hr' i).symm))
      rw [Category.id_comp, hc i]
  refine ⟨L.desc Y, (key _).1 (L.desc_comm Y), fun h hh => L.desc_unique Y h ((key h).2 hh)⟩

end Left

end DeclSem

end CPL
