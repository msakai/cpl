module

public import CPL.CDT.SemanticsArgs

/-!
# Initial and final dialgebras from a CDT declaration (Hagino, Prop 3.4.4, part 2)

Let `⟨C, ξ⟩` satisfy the equations of a declaration `D` (Def 3.4.1).

* For a left object `L`, `F⃗ = ⟨ξλ(L, X⃗).E₁, …⟩ : C × P → Cᵐ` and
  `G⃗ = ⟨ξλ(L, X⃗).E₁', …⟩ : C × Pᵒᵖ → Cᵐ` (`DeclSem.leftF`, `DeclSem.leftG`), and
  `⟨ξL(A⃗), ξα⃗_A⃗⟩` is an initial `F⃗(·, A⃗), G⃗(·, A⃗)`-dialgebra with mediating morphism `ξψ`
  (`DeclSem.leftAtOfC`): existence from `LEQ₁, …, LEQₘ`, uniqueness from `LCEQ`.
* Dually for a right object (`DeclSem.rightAtOfC`, from `REQᵢ` and `RCEQ`).
-/

@[expose] public section

namespace CPL

open CategoryTheory Opposite FExp AExp
open scoped CategoryTheory.Prod

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace DeclSem

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

/-! ## Left objects -/

section Left

variable (hl : D.side = .left)

/-- The arguments of `ξλ(L, X⃗).Eᵢ` (left object). -/
def leftFArgs (hD : D.Valid) (i : Fin D.m) :
    C × Par D.extVar C ⥤ ∀ k, VarCat C ((DeclEq.E S D i).varity k) :=
  covArgs D.extVar (DeclEq.E S D i) (E_zero_le hD i) (fun j => by
    rw [DeclEq.varity_E]
    exact ((D.le_var_left hl i j).1).trans (D.var_le_extVar j))

/-- The arguments of `ξλ(L, X⃗).Eᵢ'` (left object). -/
def leftGArgs (hD : D.Valid) (i : Fin D.m) :
    C × (Par D.extVar C)ᵒᵖ ⥤ ∀ k, VarCat C ((DeclEq.E' S D i).varity k) :=
  conArgs D.extVar (DeclEq.E' S D i) (E'_zero_le hD i) (fun j => by
    rw [DeclEq.varity_E']
    exact Var.le_neg_mul_of_neg_mul_le (((D.le_var_left hl i j).2).trans (D.var_le_extVar j)))

/-- Hagino, Prop 3.4.4: `F⃗ = ⟨ξλ(L, X⃗).E₁, …, ξλ(L, X⃗).Eₘ⟩ : C × P → Cᵐ`. -/
def leftF (hD : D.Valid) : C × Par D.extVar C ⥤ (Fin D.m → C) :=
  Functor.pi' fun i => leftFArgs (C := C) hl hD i ⋙ (DeclEq.E S D i).interp ξ.fn

/-- Hagino, Prop 3.4.4: `G⃗ = ⟨ξλ(L, X⃗).E₁', …, ξλ(L, X⃗).Eₘ'⟩ : C × Pᵒᵖ → Cᵐ`. -/
def leftG (hD : D.Valid) : C × (Par D.extVar C)ᵒᵖ ⥤ (Fin D.m → C) :=
  Functor.pi' fun i => leftGArgs (C := C) hl hD i ⋙ (DeclEq.E' S D i).interp ξ.fn

theorem leftF_obj (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (leftF ξ hl hD).obj (X, ofCs a) i = (DeclEq.E S D i).obj ξ.fn (Fin.cons X a) := by
  change ((DeclEq.E S D i).interp ξ.fn).obj ((covArgs _ _ _ _).obj (X, ofCs a)) = _
  rw [covArgs_obj]
  rfl

theorem leftG_obj (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (leftG ξ hl hD).obj (X, op (ofCs a)) i = (DeclEq.E' S D i).obj ξ.fn (Fin.cons X a) := by
  change ((DeclEq.E' S D i).interp ξ.fn).obj ((conArgs _ _ _ _).obj (X, op (ofCs a))) = _
  rw [conArgs_obj]
  rfl


theorem facDom_obj_left (hl : D.side = .left) (B : C) (a : Fin D.n → C) :
    ((S.extend D).facDom (S.newFac D)).obj ξ.fn (Fin.cons B a) = Lobj ξ a := by
  change D.facDom.obj ξ.fn _ = _
  rw [DeclEq.facDom_left hl, newAppParams_obj]

theorem facCod_obj_left (hl : D.side = .left) (B : C) (a : Fin D.n → C) :
    ((S.extend D).facCod (S.newFac D)).obj ξ.fn (Fin.cons B a) = B := by
  change D.facCod.obj ξ.fn _ = _
  rw [DeclEq.facCod_left hl, obj_var]
  rfl

/-- `η_A = ⟨ξα₁, …, ξαₘ⟩_A⃗ : F⃗(L(A⃗), A⃗) → G⃗(L(A⃗), A⃗)`. -/
def leftEta (a : Fin D.n → C) :
    (leftF ξ hl hD).obj (Lobj ξ a, ofCs a) ⟶ (leftG ξ hl hD).obj (Lobj ξ a, op (ofCs a)) :=
  fun i => eqToHom ((leftF_obj hD ξ hl _ a i).trans (ntDom_obj ξ a i).symm) ≫
    ξ.nt (S.newNT D i) a ≫ eqToHom ((ntCod_obj ξ a i).trans (leftG_obj hD ξ hl _ a i).symm)

/-- The dialgebra `⟨ξL(A⃗), η_A⟩`. -/
def leftAlg (a : Fin D.n → C) : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a) :=
  ⟨Lobj ξ a, leftEta hD ξ hl a⟩

/-- The mediating morphism `ξψ(f⃗) : ξL(A⃗) → B` for a dialgebra `⟨B, f⃗⟩`. -/
def leftDesc (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a)) :
    Lobj ξ a ⟶ Y.carrier :=
  eqToHom (facDom_obj_left ξ hl Y.carrier a).symm ≫
    ξ.fac (S.newFac D) (Fin.cons Y.carrier a) (fun i =>
      eqToHom (leftF_obj hD ξ hl Y.carrier a i).symm ≫ Y.str i ≫
        eqToHom (leftG_obj hD ξ hl Y.carrier a i)) ≫
    eqToHom (facCod_obj_left ξ hl Y.carrier a)

/-- The morphism variable assignment `fᵢ ↦ Y.strᵢ`, `g ↦ g` at `B, A⃗`. -/
def leftOmega (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a))
    (g : Lobj ξ a ⟶ Y.carrier) : MorAssignment ξ (DeclEq.ρ₁ S D) (Fin.cons Y.carrier a)
  | some i => eqToHom (leftF_obj hD ξ hl Y.carrier a i).symm ≫ Y.str i ≫
      eqToHom (leftG_obj hD ξ hl Y.carrier a i)
  | none => eqToHom (facDom_obj_left ξ hl Y.carrier a) ≫ g ≫
      eqToHom (facCod_obj_left ξ hl Y.carrier a).symm

theorem den_g_left (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a))
    (g : Lobj ξ a ⟶ Y.carrier) :
    den ξ _ (leftOmega hD ξ hl a Y g) (.var none) _ _ (DeclEq.g_hasType S D) ≍ g := by
  refine (den_heq ξ _ _ _ (HasType.var (ρ := DeclEq.ρ₁ S D) none)).trans ?_
  rw [den_var]
  exact eqToHom_comp_comp_eqToHom_heq _ _ _

theorem den_psiF_left (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a))
    (g : Lobj ξ a ⟶ Y.carrier) :
    den ξ _ (leftOmega hD ξ hl a Y g) (DeclEq.psiF S D) _ _ (DeclEq.psiF_hasType S D) ≍
      leftDesc hD ξ hl a Y := by
  have hs : ∀ i, HasType (DeclEq.ρ₁ S D) (.var (some i))
      (((S.extend D).facPremDom (S.newFac D) i).subst .var)
      (((S.extend D).facPremCod (S.newFac D) i).subst .var) := fun i => by
    rw [FExp.subst_var, FExp.subst_var]
    exact HasType.var (ρ := DeclEq.ρ₁ S D) (some i)
  refine (den_heq ξ _ _ _ (HasType.fac (S.newFac D) .var _ hs)).trans ?_
  rw [den_fac ξ _ _ _ _ _ hs]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine CSig.Assignment.fac_heq ξ (S.newFac D) (funext fun k => obj_var _ _ _) fun i => ?_
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine (den_heq ξ _ _ _ (HasType.var (ρ := DeclEq.ρ₁ S D) (some i))).trans ?_
  rw [den_var]
  exact eqToHom_comp_comp_eqToHom_heq _ _ _

theorem subst_selfK_obj (F : FExp (S.extend D).Γ (D.n + 1)) (B : C) (a : Fin D.n → C) :
    (F.subst (DeclEq.selfK S D)).obj ξ.fn (Fin.cons B a) = F.obj ξ.fn (Fin.cons (Lobj ξ a) a) := by
  rw [obj_subst]
  congr 1
  funext k
  exact selfK_obj ξ B a k

theorem den_alphaA_heq (a : Fin D.n → C) {B : C}
    (ω : MorAssignment ξ (DeclEq.ρ₁ S D) (Fin.cons B a)) (i : Fin D.m) :
    den ξ _ ω (DeclEq.alphaA S D i) _ _ (DeclEq.alphaA_hasType S D i) ≍ ξ.nt (S.newNT D i) a := by
  refine (den_heq ξ _ _ _ (HasType.nt (S.newNT D i) _)).trans ?_
  rw [den_nt]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine CSig.Assignment.nt_heq ξ _ (funext fun j => ?_)
  rw [obj_var]
  rfl

include hS in
/-- `LEQᵢ`-shaped equations hold iff the corresponding square of dialgebras commutes. -/
theorem leqT_holds_iff (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a))
    (g : Lobj ξ a ⟶ Y.carrier) {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (DeclEq.ρ₁ S D) x D.facDom D.facCod) (d : Lobj ξ a ⟶ Y.carrier)
    (hd : den ξ _ (leftOmega hD ξ hl a Y g) x _ _ hx ≍ d) (i : Fin D.m) :
    (DeclEq.leqT S D hS hD hl x hx i).Holds ξ _ (leftOmega hD ξ hl a Y g) ↔
      leftEta hD ξ hl a i ≫ (leftG ξ hl hD).map (d ×ₘ 𝟙 (op (ofCs a))) i =
        (leftF ξ hl hD).map (d ×ₘ 𝟙 (ofCs a)) i ≫ Y.str i := by
  have hE' := den_mapL_heq hS ξ hl (DeclEq.E' S D i) (DeclEq.varity_E'_zero hD i)
    (E'_zero_le hD i) (leftGArgs hl hD i) (op (ofCs a)) a
    (fun X => conArgs_obj _ _ _ X a) (fun d => heq_of_eq (conArgs_map_zero _ _ _ d _))
    (fun d j => (heq_of_eq (conArgs_map_succ _ _ _ d _ j)).trans
      (id_heq_id (congrFun (conArgs_obj _ _ _ _ a) j.succ))) (leftOmega hD ξ hl a Y g) hx d hd
  have hE := den_mapL_heq hS ξ hl (DeclEq.E S D i) (DeclEq.varity_E_zero hD i)
    (E_zero_le hD i) (leftFArgs hl hD i) (ofCs a) a
    (fun X => covArgs_obj _ _ _ X a) (fun d => heq_of_eq (covArgs_map_zero _ _ _ d _))
    (fun d j => (heq_of_eq (covArgs_map_succ _ _ _ d _ j)).trans
      (id_heq_id (congrFun (covArgs_obj _ _ _ _ a) j.succ))) (leftOmega hD ξ hl a Y g) hx d hd
  have hα : den ξ _ (leftOmega hD ξ hl a Y g) (DeclEq.alphaA S D i) _ _
      (DeclEq.alphaA_hasType S D i) ≍ leftEta hD ξ hl a i :=
    (den_alphaA_heq ξ a (leftOmega hD ξ hl a Y g) i).trans
      (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  have hf : den ξ _ (leftOmega hD ξ hl a Y g) (.var (some i)) _ _
      (HasType.var (ρ := DeclEq.ρ₁ S D) (some i)) ≍ Y.str i := by
    rw [den_var]
    exact eqToHom_comp_comp_eqToHom_heq _ _ _
  have hlhs := heq_comp ((subst_selfK_obj ξ _ _ a).trans (leftF_obj hD ξ hl _ a i).symm)
    ((subst_selfK_obj ξ _ _ a).trans (leftG_obj hD ξ hl _ a i).symm)
    (leftG_obj hD ξ hl _ a i).symm
    hα hE'
  have hrhs := heq_comp ((subst_selfK_obj ξ _ _ a).trans (leftF_obj hD ξ hl _ a i).symm)
    (leftF_obj hD ξ hl _ a i).symm (leftG_obj hD ξ hl _ a i).symm hE hf
  simp only [TEq.Holds, DeclEq.leqT]
  rw [den_comp ξ _ _ (DeclEq.mapL_hasType hS hl hx _ (DeclEq.varity_E'_zero hD i))
      (DeclEq.alphaA_hasType S D i),
    den_comp ξ _ _ (K := (DeclEq.E S D i).subst (DeclEq.selfK S D)) (M := DeclEq.E S D i)
      (L := DeclEq.E' S D i) (HasType.var (ρ := DeclEq.ρ₁ S D) (some i))
      (DeclEq.mapL_hasType hS hl hx _ (DeclEq.varity_E_zero hD i))]
  exact ⟨fun h => eq_of_heq (hlhs.symm.trans ((heq_of_eq h).trans hrhs)),
    fun h => eq_of_heq (hlhs.trans ((heq_of_eq h).trans hrhs.symm))⟩

theorem declEqs_left (hl : D.side = .left) :
    S.declEqs D hS hD = Set.range (DeclEq.leq S D hS hD hl) ∪
      {DeclEq.lceq S D hS hD hl, DeclEq.feq S D hS true (by simpa using hl)} := by
  unfold CSig.declEqs
  split
  · rfl
  · rename_i h; rw [hl] at h; cases h

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hξ in
theorem sat_leq (i : Fin D.m) : ξ.Satisfies (DeclEq.leq S D hS hD hl i) :=
  hξ _ (by rw [declEqs_left hS hD hl]; exact .inl ⟨i, rfl⟩)

include hξ in
theorem sat_lceq : ξ.Satisfies (DeclEq.lceq S D hS hD hl) :=
  hξ _ (by rw [declEqs_left hS hD hl]; exact .inr (.inl rfl))

include hξ in
theorem sat_lfeq : ξ.Satisfies (DeclEq.feq S D hS true (by simpa using hl)) :=
  hξ _ (by rw [declEqs_left hS hD hl]; exact .inr (.inr rfl))

include hξ in
/-- `ξψ(f⃗)` is a morphism of dialgebras `⟨ξL(A⃗), η_A⟩ → ⟨B, f⃗⟩` (from `LEQ₁, …, LEQₘ`). -/
theorem leftDesc_comm (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a)) :
    (leftAlg hD ξ hl a).str ≫ (param (leftG ξ hl hD) (op (ofCs a))).map (leftDesc hD ξ hl a Y) =
      (param (leftF ξ hl hD) (ofCs a)).map (leftDesc hD ξ hl a Y) ≫ Y.str := by
  funext i
  exact (leqT_holds_iff hS hD ξ hl a Y (leftDesc hD ξ hl a Y) (DeclEq.psiF_hasType S D)
    (leftDesc hD ξ hl a Y) (den_psiF_left hD ξ hl a Y _) i).1
    (sat_leq hS hD ξ hl hξ i _ _ fun k => k.elim0)

include hξ in
/-- `ξψ(f⃗)` is the only morphism of dialgebras `⟨ξL(A⃗), η_A⟩ → ⟨B, f⃗⟩` (from `LCEQ`). -/
theorem leftDesc_unique (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a))
    (m : leftAlg hD ξ hl a ⟶ Y) : m.hom = leftDesc hD ξ hl a Y := by
  have h := sat_lceq hS hD ξ hl hξ (Fin.cons Y.carrier a) (leftOmega hD ξ hl a Y m.hom)
    fun i => (leqT_holds_iff hS hD ξ hl a Y m.hom (DeclEq.g_hasType S D) m.hom
      (den_g_left hD ξ hl a Y m.hom) i).2 (congrFun m.comm i)
  exact eq_of_heq ((den_g_left hD ξ hl a Y m.hom).symm.trans ((heq_of_eq h).trans
    (den_psiF_left hD ξ hl a Y m.hom)))

include hξ in
/-- Hagino, Prop 3.4.4 (left object, on objects): `⟨ξL(A⃗), ξα⃗_A⃗⟩` is an initial
`F⃗(·, A⃗), G⃗(·, A⃗)`-dialgebra, i.e. `ξL(A⃗) = Left[F⃗, G⃗](A⃗)`; the mediating morphism is
`ξψ`. -/
def leftAtOfC (a : Fin D.n → C) : LeftAt (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a) where
  alg := leftAlg hD ξ hl a
  isInitial := Limits.IsInitial.ofUniqueHom
    (fun Y => Dialgebra.homMk (leftDesc hD ξ hl a Y) (leftDesc_comm hS hD ξ hl hξ a Y))
    (fun Y m => Dialgebra.hom_ext (leftDesc_unique hS hD ξ hl hξ a Y m))

theorem leftAtOfC_desc (a : Fin D.n → C) (Y : LDAlg (leftF ξ hl hD) (leftG ξ hl hD) (ofCs a)) :
    (leftAtOfC hS hD ξ hl hξ a).desc Y = leftDesc hD ξ hl a Y :=
  rfl

end Left

/-! ## Right objects -/

section Right

variable (hr : D.side = .right)

/-- The arguments of `ξλ(R, X⃗).Eᵢ` (right object). -/
def rightFArgs (hD : D.Valid) (i : Fin D.m) :
    C × (Par D.extVar C)ᵒᵖ ⥤ ∀ k, VarCat C ((DeclEq.E S D i).varity k) :=
  conArgs D.extVar (DeclEq.E S D i) (E_zero_le hD i) (fun j => by
    rw [DeclEq.varity_E]
    exact Var.le_neg_mul_of_neg_mul_le (((D.le_var_right hr i j).1).trans (D.var_le_extVar j)))

/-- The arguments of `ξλ(R, X⃗).Eᵢ'` (right object). -/
def rightGArgs (hD : D.Valid) (i : Fin D.m) :
    C × Par D.extVar C ⥤ ∀ k, VarCat C ((DeclEq.E' S D i).varity k) :=
  covArgs D.extVar (DeclEq.E' S D i) (E'_zero_le hD i) (fun j => by
    rw [DeclEq.varity_E']
    exact ((D.le_var_right hr i j).2).trans (D.var_le_extVar j))

/-- Hagino, Prop 3.4.4 (right object): `F⃗ = ⟨ξλ(R, X⃗).E₁, …⟩ : C × Pᵒᵖ → Cᵐ`. -/
def rightF (hD : D.Valid) : C × (Par D.extVar C)ᵒᵖ ⥤ (Fin D.m → C) :=
  Functor.pi' fun i => rightFArgs (C := C) hr hD i ⋙ (DeclEq.E S D i).interp ξ.fn

/-- Hagino, Prop 3.4.4 (right object): `G⃗ = ⟨ξλ(R, X⃗).E₁', …⟩ : C × P → Cᵐ`. -/
def rightG (hD : D.Valid) : C × Par D.extVar C ⥤ (Fin D.m → C) :=
  Functor.pi' fun i => rightGArgs (C := C) hr hD i ⋙ (DeclEq.E' S D i).interp ξ.fn

theorem rightF_obj (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (rightF ξ hr hD).obj (X, op (ofCs a)) i = (DeclEq.E S D i).obj ξ.fn (Fin.cons X a) := by
  change ((DeclEq.E S D i).interp ξ.fn).obj ((conArgs _ _ _ _).obj (X, op (ofCs a))) = _
  rw [conArgs_obj]
  rfl

theorem rightG_obj (X : C) (a : Fin D.n → C) (i : Fin D.m) :
    (rightG ξ hr hD).obj (X, ofCs a) i = (DeclEq.E' S D i).obj ξ.fn (Fin.cons X a) := by
  change ((DeclEq.E' S D i).interp ξ.fn).obj ((covArgs _ _ _ _).obj (X, ofCs a)) = _
  rw [covArgs_obj]
  rfl

include hr in
theorem facDom_obj_right (B : C) (a : Fin D.n → C) :
    ((S.extend D).facDom (S.newFac D)).obj ξ.fn (Fin.cons B a) = B := by
  change D.facDom.obj ξ.fn _ = _
  rw [DeclEq.facDom_right hr, obj_var]
  rfl

include hr in
theorem facCod_obj_right (B : C) (a : Fin D.n → C) :
    ((S.extend D).facCod (S.newFac D)).obj ξ.fn (Fin.cons B a) = Lobj ξ a := by
  change D.facCod.obj ξ.fn _ = _
  rw [DeclEq.facCod_right hr, newAppParams_obj]

/-- `ε_A = ⟨ξα₁, …, ξαₘ⟩_A⃗ : F⃗(R(A⃗), A⃗) → G⃗(R(A⃗), A⃗)`. -/
def rightEps (a : Fin D.n → C) :
    (rightF ξ hr hD).obj (Lobj ξ a, op (ofCs a)) ⟶ (rightG ξ hr hD).obj (Lobj ξ a, ofCs a) :=
  fun i => eqToHom ((rightF_obj hD ξ hr _ a i).trans (ntDom_obj ξ a i).symm) ≫
    ξ.nt (S.newNT D i) a ≫ eqToHom ((ntCod_obj ξ a i).trans (rightG_obj hD ξ hr _ a i).symm)

/-- The dialgebra `⟨ξR(A⃗), ε_A⟩`. -/
def rightAlg (a : Fin D.n → C) : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a) :=
  ⟨Lobj ξ a, rightEps hD ξ hr a⟩

/-- The mediating morphism `ξψ(f⃗) : B → ξR(A⃗)` for a dialgebra `⟨B, f⃗⟩`. -/
def rightLift (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a)) :
    Y.carrier ⟶ Lobj ξ a :=
  eqToHom (facDom_obj_right ξ hr Y.carrier a).symm ≫
    ξ.fac (S.newFac D) (Fin.cons Y.carrier a) (fun i =>
      eqToHom (rightF_obj hD ξ hr Y.carrier a i).symm ≫ Y.str i ≫
        eqToHom (rightG_obj hD ξ hr Y.carrier a i)) ≫
    eqToHom (facCod_obj_right ξ hr Y.carrier a)

/-- The morphism variable assignment `fᵢ ↦ Y.strᵢ`, `g ↦ g` at `B, A⃗`. -/
def rightOmega (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a))
    (g : Y.carrier ⟶ Lobj ξ a) : MorAssignment ξ (DeclEq.ρ₁ S D) (Fin.cons Y.carrier a)
  | some i => eqToHom (rightF_obj hD ξ hr Y.carrier a i).symm ≫ Y.str i ≫
      eqToHom (rightG_obj hD ξ hr Y.carrier a i)
  | none => eqToHom (facDom_obj_right ξ hr Y.carrier a) ≫ g ≫
      eqToHom (facCod_obj_right ξ hr Y.carrier a).symm

theorem den_g_right (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a))
    (g : Y.carrier ⟶ Lobj ξ a) :
    den ξ _ (rightOmega hD ξ hr a Y g) (.var none) _ _ (DeclEq.g_hasType S D) ≍ g := by
  refine (den_heq ξ _ _ _ (HasType.var (ρ := DeclEq.ρ₁ S D) none)).trans ?_
  rw [den_var]
  exact eqToHom_comp_comp_eqToHom_heq _ _ _

theorem den_psiF_right (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a))
    (g : Y.carrier ⟶ Lobj ξ a) :
    den ξ _ (rightOmega hD ξ hr a Y g) (DeclEq.psiF S D) _ _ (DeclEq.psiF_hasType S D) ≍
      rightLift hD ξ hr a Y := by
  have hs : ∀ i, HasType (DeclEq.ρ₁ S D) (.var (some i))
      (((S.extend D).facPremDom (S.newFac D) i).subst .var)
      (((S.extend D).facPremCod (S.newFac D) i).subst .var) := fun i => by
    rw [FExp.subst_var, FExp.subst_var]
    exact HasType.var (ρ := DeclEq.ρ₁ S D) (some i)
  refine (den_heq ξ _ _ _ (HasType.fac (S.newFac D) .var _ hs)).trans ?_
  rw [den_fac ξ _ _ _ _ _ hs]
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine CSig.Assignment.fac_heq ξ (S.newFac D) (funext fun k => obj_var _ _ _) fun i => ?_
  refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
  refine HEq.trans ?_ (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  refine (den_heq ξ _ _ _ (HasType.var (ρ := DeclEq.ρ₁ S D) (some i))).trans ?_
  rw [den_var]
  exact eqToHom_comp_comp_eqToHom_heq _ _ _

include hS in
/-- `REQᵢ`-shaped equations hold iff the corresponding square of dialgebras commutes. -/
theorem reqT_holds_iff (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a))
    (g : Y.carrier ⟶ Lobj ξ a) {x : AExp (S.extend D) (Option (Fin D.m)) (D.n + 1)}
    (hx : HasType (DeclEq.ρ₁ S D) x D.facDom D.facCod) (d : Y.carrier ⟶ Lobj ξ a)
    (hd : den ξ _ (rightOmega hD ξ hr a Y g) x _ _ hx ≍ d) (i : Fin D.m) :
    (DeclEq.reqT S D hS hD hr x hx i).Holds ξ _ (rightOmega hD ξ hr a Y g) ↔
      Y.str i ≫ (rightG ξ hr hD).map (d ×ₘ 𝟙 (ofCs a)) i =
        (rightF ξ hr hD).map (d ×ₘ 𝟙 (op (ofCs a))) i ≫ rightEps hD ξ hr a i := by
  have hE := den_mapR_heq hS ξ hr (DeclEq.E S D i) (DeclEq.varity_E_zero hD i)
    (E_zero_le hD i) (rightFArgs hr hD i) (op (ofCs a)) a
    (fun X => conArgs_obj _ _ _ X a) (fun d => heq_of_eq (conArgs_map_zero _ _ _ d _))
    (fun d j => (heq_of_eq (conArgs_map_succ _ _ _ d _ j)).trans
      (id_heq_id (congrFun (conArgs_obj _ _ _ _ a) j.succ))) (rightOmega hD ξ hr a Y g) hx d hd
  have hE' := den_mapR_heq hS ξ hr (DeclEq.E' S D i) (DeclEq.varity_E'_zero hD i)
    (E'_zero_le hD i) (rightGArgs hr hD i) (ofCs a) a
    (fun X => covArgs_obj _ _ _ X a) (fun d => heq_of_eq (covArgs_map_zero _ _ _ d _))
    (fun d j => (heq_of_eq (covArgs_map_succ _ _ _ d _ j)).trans
      (id_heq_id (congrFun (covArgs_obj _ _ _ _ a) j.succ))) (rightOmega hD ξ hr a Y g) hx d hd
  have hα : den ξ _ (rightOmega hD ξ hr a Y g) (DeclEq.alphaA S D i) _ _
      (DeclEq.alphaA_hasType S D i) ≍ rightEps hD ξ hr a i :=
    (den_alphaA_heq ξ a (rightOmega hD ξ hr a Y g) i).trans
      (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  have hf : den ξ _ (rightOmega hD ξ hr a Y g) (.var (some i)) _ _
      (HasType.var (ρ := DeclEq.ρ₁ S D) (some i)) ≍ Y.str i := by
    rw [den_var]
    exact eqToHom_comp_comp_eqToHom_heq _ _ _
  have hlhs := heq_comp (rightF_obj hD ξ hr _ a i).symm
    ((subst_selfK_obj ξ _ _ a).trans (rightF_obj hD ξ hr _ a i).symm)
    ((subst_selfK_obj ξ _ _ a).trans (rightG_obj hD ξ hr _ a i).symm) hE hα
  have hrhs := heq_comp (rightF_obj hD ξ hr _ a i).symm (rightG_obj hD ξ hr _ a i).symm
    ((subst_selfK_obj ξ _ _ a).trans (rightG_obj hD ξ hr _ a i).symm) hf hE'
  simp only [TEq.Holds, DeclEq.reqT]
  rw [den_comp ξ _ _ (DeclEq.alphaA_hasType S D i)
      (DeclEq.mapR_hasType hS hr hx _ (DeclEq.varity_E_zero hD i)),
    den_comp ξ _ _ (K := DeclEq.E S D i) (M := DeclEq.E' S D i)
      (L := (DeclEq.E' S D i).subst (DeclEq.selfK S D))
      (DeclEq.mapR_hasType hS hr hx _ (DeclEq.varity_E'_zero hD i))
      (HasType.var (ρ := DeclEq.ρ₁ S D) (some i))]
  exact ⟨fun h => (eq_of_heq (hlhs.symm.trans ((heq_of_eq h).trans hrhs))).symm,
    fun h => eq_of_heq (hlhs.trans ((heq_of_eq h.symm).trans hrhs.symm))⟩

theorem declEqs_right :
    S.declEqs D hS hD = Set.range (DeclEq.req S D hS hD hr) ∪
      {DeclEq.rceq S D hS hD hr, DeclEq.feq S D hS false (by simpa using hr)} := by
  unfold CSig.declEqs
  split
  · rename_i h; rw [hr] at h; cases h
  · rfl

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hξ in
theorem sat_req (i : Fin D.m) : ξ.Satisfies (DeclEq.req S D hS hD hr i) :=
  hξ _ (by rw [declEqs_right hS hD hr]; exact .inl ⟨i, rfl⟩)

include hξ in
theorem sat_rceq : ξ.Satisfies (DeclEq.rceq S D hS hD hr) :=
  hξ _ (by rw [declEqs_right hS hD hr]; exact .inr (.inl rfl))

include hξ in
theorem sat_rfeq : ξ.Satisfies (DeclEq.feq S D hS false (by simpa using hr)) :=
  hξ _ (by rw [declEqs_right hS hD hr]; exact .inr (.inr rfl))

include hξ in
/-- `ξψ(f⃗)` is a morphism of dialgebras `⟨B, f⃗⟩ → ⟨ξR(A⃗), ε_A⟩` (from `REQ₁, …, REQₘ`). -/
theorem rightLift_comm (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a)) :
    Y.str ≫ (param (rightG ξ hr hD) (ofCs a)).map (rightLift hD ξ hr a Y) =
      (param (rightF ξ hr hD) (op (ofCs a))).map (rightLift hD ξ hr a Y) ≫
        (rightAlg hD ξ hr a).str := by
  funext i
  exact (reqT_holds_iff hS hD ξ hr a Y (rightLift hD ξ hr a Y) (DeclEq.psiF_hasType S D)
    (rightLift hD ξ hr a Y) (den_psiF_right hD ξ hr a Y _) i).1
    (sat_req hS hD ξ hr hξ i _ _ fun k => k.elim0)

include hξ in
/-- `ξψ(f⃗)` is the only morphism of dialgebras `⟨B, f⃗⟩ → ⟨ξR(A⃗), ε_A⟩` (from `RCEQ`). -/
theorem rightLift_unique (a : Fin D.n → C)
    (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a)) (m : Y ⟶ rightAlg hD ξ hr a) :
    m.hom = rightLift hD ξ hr a Y := by
  have h := sat_rceq hS hD ξ hr hξ (Fin.cons Y.carrier a) (rightOmega hD ξ hr a Y m.hom)
    fun i => (reqT_holds_iff hS hD ξ hr a Y m.hom (DeclEq.g_hasType S D) m.hom
      (den_g_right hD ξ hr a Y m.hom) i).2 (congrFun m.comm i)
  exact eq_of_heq ((den_g_right hD ξ hr a Y m.hom).symm.trans ((heq_of_eq h).trans
    (den_psiF_right hD ξ hr a Y m.hom)))

include hξ in
/-- Hagino, Prop 3.4.4 (right object, on objects): `⟨ξR(A⃗), ξα⃗_A⃗⟩` is a final
`F⃗(·, A⃗), G⃗(·, A⃗)`-dialgebra, i.e. `ξR(A⃗) = Right[F⃗, G⃗](A⃗)`; the mediating morphism is
`ξψ`. -/
def rightAtOfC (a : Fin D.n → C) : RightAt (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a) where
  alg := rightAlg hD ξ hr a
  isTerminal := Limits.IsTerminal.ofUniqueHom
    (fun Y => Dialgebra.homMk (rightLift hD ξ hr a Y) (rightLift_comm hS hD ξ hr hξ a Y))
    (fun Y m => Dialgebra.hom_ext (rightLift_unique hS hD ξ hr hξ a Y m))

theorem rightAtOfC_lift (a : Fin D.n → C) (Y : RDAlg (rightF ξ hr hD) (rightG ξ hr hD) (ofCs a)) :
    (rightAtOfC hS hD ξ hr hξ a).lift Y = rightLift hD ξ hr a Y :=
  rfl

end Right

end DeclSem

end CPL
