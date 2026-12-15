module

public import CPL.CDT.Universal
public import CPL.CDT.Semantics

/-!
# Naturality of projections and injections (Hagino, Section 3.3 with Prop 3.4.4)

In a model, the projections `αᵢ : R(X⃗) → Xₖᵢ` of a right object such as `prod` and the injections
`αᵢ : Xₖᵢ → L(X⃗)` of a left object such as `coprod` are natural in the parameters:

* `DeclSem.rightProj_natural`: `αᵢ ∘ ξR(f⃗) = fₖᵢ ∘ αᵢ`;
* `DeclSem.leftInj_natural`: `ξL(f⃗) ∘ αᵢ = αᵢ ∘ fₖᵢ`.

A structure gives no such property by itself: the functor `ξR` and the morphisms `ξαᵢ` are
independent data. It comes from Prop 3.4.4: `ξR = Right[F⃗, G⃗]` (`DeclSem.rightFunctor_eq`),
whose action on morphisms is defined by the universal property (Prop 3.1.4). This is the
bridge from a model of the declarations of Figure 3.1 to the usual operations on products and
coproducts, used for the set model (CPL/Examples/SetModel.lean).

The parameters are arbitrary objects `P` of `C^{w₁} × ⋯ × C^{wₙ}` (`rightProjP`, `leftInjP`), as
they appear in the functors `ξE` of functorial expressions built from `R` or `L`.
-/

@[expose] public section

namespace CPL

open CategoryTheory Opposite FExp AExp
open scoped CategoryTheory.Prod

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

namespace DeclSem

/-- `ξλ(X, X⃗).Xⱼ` maps a morphism to its `j`-th component. -/
theorem interp_var_map_heq {Γ : FSig} {n : ℕ} (ξf : Γ.Assignment C) (Ex : FExp Γ n) (j : Fin n)
    (hEx : Ex = .var j) {Q : Type*} [Category Q] (Φ : Q ⥤ ∀ k, VarCat C (Ex.varity k))
    {q q' : Q} (m : q ⟶ q') {x y : C} (g : x ⟶ y) (hΦ : Φ.map m j ≍ g) :
    (Ex.interp ξf).map (Φ.map m) ≍ g := by
  subst hEx
  exact HEq.trans (VarCat.toC_map_heq _ (FExp.one_le_varity_var j) (by simp [Var.one_def])
    (Φ.map m j)) hΦ

variable {S : CSig} {D : Decl S.Γ} (hS : S.Γ.NoFree) (hD : D.Valid)
  (ξ : (S.extend D).Assignment C)

/-! ## Right objects with projections -/

section Right

variable (hr : D.side = .right) (k : Fin D.m → Fin D.n)
  (hdom : ∀ i, D.dom i = Decl.self) (hcod : ∀ i, D.cod i = Decl.param (k i))

include hdom in
/-- `F⃗(I, f⃗)ᵢ = I` for `Eᵢ = R`. -/
theorem rightF_map_param_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (X : C)
    (i : Fin D.m) : (rightF ξ hr hD).map (𝟙 X ×ₘ f.op) i ≍ 𝟙 X :=
  interp_var_map_heq ξ.fn _ 0 (E_eq_self hdom i) _ _ (𝟙 X) (VarCat.embed_map_heq_self
    ((DeclEq.E S D i).varity 0) .pos _ (by rw [E_eq_self hdom]; simp [Var.one_def]) (𝟙 X))

include hcod in
/-- `G⃗(I, f⃗)ᵢ = fₖᵢ` for `Eᵢ' = Xₖᵢ`. -/
theorem rightG_map_param_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (X : C)
    (i : Fin D.m) (hv : D.extVar (k i) = .pos) {g : a (k i) ⟶ b (k i)} (hg : f (k i) ≍ g) :
    (rightG ξ hr hD).map (𝟙 X ×ₘ f) i ≍ g :=
  interp_var_map_heq ξ.fn _ (k i).succ (E'_eq_param k hcod i) _ _ g
    ((VarCat.embed_map_heq_self _ _ _ (by
      rw [E'_eq_param k hcod]
      simp only [FExp.varity_var, Var.one_def, hv]
      exact Pi.single_eq_same _ _) (f (k i))).trans hg)

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hr hξ in
/-- The projections are natural: `αᵢ ∘ ξR(f⃗) = fₖᵢ ∘ αᵢ`. -/
theorem rightProj_natural {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (i : Fin D.m)
    (hv : D.extVar (k i) = .pos) {g : a (k i) ⟶ b (k i)} (hg : f (k i) ≍ g) :
    (ξ.fn (S.newSym D)).map f ≫ rightProj ξ k hdom hcod b i = rightProj ξ k hdom hcod a i ≫ g := by
  set Ra := rightAtOfC hS hD ξ hr hξ a
  set Rb := rightAtOfC hS hD ξ hr hξ b
  have hmap : Rb.lift (Ra.push f) ≍ (ξ.fn (S.newSym D)).map f := by
    have h := Functor.hcongr_hom (rightFunctor_eq hS hD ξ hr hξ) f
    change (rightAt hS hD ξ hr hξ (ofCs b)).lift ((rightAt hS hD ξ hr hξ (ofCs a)).push f) ≍ _
      at h
    rw [rightAt_ofCs, rightAt_ofCs] at h
    exact h
  have oFa : ∀ X, (rightF ξ hr hD).obj (X, op (ofCs a)) i = X := fun X =>
    (rightF_obj hD ξ hr X a i).trans (obj_E_self ξ hdom X a i)
  have oFb : ∀ X, (rightF ξ hr hD).obj (X, op (ofCs b)) i = X := fun X =>
    (rightF_obj hD ξ hr X b i).trans (obj_E_self ξ hdom X b i)
  have oGa : ∀ X, (rightG ξ hr hD).obj (X, ofCs a) i = a (k i) := fun X =>
    (rightG_obj hD ξ hr X a i).trans (obj_E'_param ξ k hcod X a i)
  have oGb : ∀ X, (rightG ξ hr hD).obj (X, ofCs b) i = b (k i) := fun X =>
    (rightG_obj hD ξ hr X b i).trans (obj_E'_param ξ k hcod X b i)
  have hL : ((Ra.push f).str ≫ (rightG ξ hr hD).map (Rb.lift (Ra.push f) ×ₘ 𝟙 (ofCs b))) i ≍
      (𝟙 Ra.obj ≫ rightProj ξ k hdom hcod a i ≫ g) ≫ 𝟙 (b (k i)) :=
    heq_comp (oFb _) (oGb _) (oGb _)
      (heq_comp (oFb _) (oFa _) (oGb _) (rightF_map_param_heq hD ξ hr hdom f _ i)
        (heq_comp (oFa _) (oGa _) (oGb _) (rightEps_heq hD ξ hr k hdom hcod a i)
          (rightG_map_param_heq hD ξ hr k hcod f _ i hv hg)))
      (rightG_map_heq hD ξ hr k hcod b _ i)
  have hR : ((rightF ξ hr hD).map (Rb.lift (Ra.push f) ×ₘ 𝟙 (op (ofCs b))) ≫ Rb.eps) i ≍
      Rb.lift (Ra.push f) ≫ rightProj ξ k hdom hcod b i :=
    heq_comp (oFb _) (oFb _) (oGb _) (rightF_map_heq hD ξ hr hdom b _ i)
      (rightEps_heq hD ξ hr k hdom hcod b i)
  have h := hL.symm.trans ((heq_of_eq (congrFun (Rb.lift_comm (Ra.push f)) i)).trans hR)
  exact eq_of_heq ((heq_comp rfl rfl rfl hmap.symm HEq.rfl).trans (h.symm.trans
    (heq_of_eq ((Category.comp_id _).trans (Category.id_comp _)))))

/-- The projection `αᵢ : ξR(P) → Pₖᵢ` at an arbitrary object `P` of the parameter category. -/
def rightProjP (P : Par D.extVar C) (i : Fin D.m) :
    (ξ.fn (S.newSym D)).obj P ⟶ toCs P (k i) :=
  eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P)).symm ≫
    rightProj ξ k hdom hcod (toCs P) i

theorem rightProjP_ofCs (a : Fin D.n → C) (i : Fin D.m) :
    rightProjP ξ k hdom hcod (ofCs a) i ≍ rightProj ξ k hdom hcod a i := by
  have key : ∀ a' (_ : a' = a), rightProj ξ k hdom hcod a' i ≍ rightProj ξ k hdom hcod a i := by
    rintro _ rfl; rfl
  exact (eqToHom_comp_heq _ _).trans (key _ (toCs_ofCs a))

include hr hξ in
/-- `ξR(P)` is a product of the `Pₖᵢ`, with the projections `αᵢ`. -/
theorem rightProjP_universal (P : Par D.extVar C) (B : C)
    (f : ∀ i, B ⟶ toCs P (k i)) :
    ∃! h : B ⟶ (ξ.fn (S.newSym D)).obj P, ∀ i, h ≫ rightProjP ξ k hdom hcod P i = f i := by
  obtain ⟨h₀, hh₀, hu⟩ := right_proj_universal hS hD ξ hr k hdom hcod hξ (toCs P) B f
  refine ⟨h₀ ≫ eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P)), fun i => ?_,
    fun h hh => ?_⟩
  · rw [rightProjP, Category.assoc, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
    exact hh₀ i
  · have := hu (h ≫ eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P)).symm)
      (fun i => by rw [Category.assoc]; exact hh i)
    rw [← this, Category.assoc, eqToHom_trans, eqToHom_refl, Category.comp_id]

include hr hξ in
/-- The projections are natural, at arbitrary objects of the parameter category. -/
theorem rightProjP_natural {P Q : Par D.extVar C} (φ : P ⟶ Q) (i : Fin D.m)
    (hv : D.extVar (k i) = .pos)
    {g : toCs P (k i) ⟶
      toCs Q (k i)} (hg : φ (k i) ≍ g) :
    (ξ.fn (S.newSym D)).map φ ≫ rightProjP ξ k hdom hcod Q i =
      rightProjP ξ k hdom hcod P i ≫ g := by
  obtain ⟨a, rfl⟩ : ∃ a, ofCs a = P := ⟨_, ofCs_toCs P⟩
  obtain ⟨b, rfl⟩ : ∃ b, ofCs b = Q := ⟨_, ofCs_toCs Q⟩
  have ea := VarCat.unC_ofC _ (D.extVar_ne_free (k i)) (a (k i))
  have eb := VarCat.unC_ofC _ (D.extVar_ne_free (k i)) (b (k i))
  have h := rightProj_natural hS hD ξ hr k hdom hcod hξ φ i hv
    (g := eqToHom ea.symm ≫ g ≫ eqToHom eb) (hg.trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm)
  exact eq_of_heq ((heq_comp rfl rfl eb HEq.rfl (rightProjP_ofCs ξ k hdom hcod b i)).trans
    ((heq_of_eq h).trans (heq_comp rfl ea eb (rightProjP_ofCs ξ k hdom hcod a i)
      (eqToHom_comp_comp_eqToHom_heq _ _ _).symm).symm))

end Right

/-! ## Left objects with injections -/

section Left

variable (hl : D.side = .left) (k : Fin D.m → Fin D.n)
  (hdom : ∀ i, D.dom i = Decl.param (k i)) (hcod : ∀ i, D.cod i = Decl.self)

include hdom in
/-- `F⃗(I, f⃗)ᵢ = fₖᵢ` for `Eᵢ = Xₖᵢ`. -/
theorem leftF_map_param_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (X : C)
    (i : Fin D.m) (hv : D.extVar (k i) = .pos) {g : a (k i) ⟶ b (k i)} (hg : f (k i) ≍ g) :
    (leftF ξ hl hD).map (𝟙 X ×ₘ f) i ≍ g :=
  interp_var_map_heq ξ.fn _ (k i).succ (E_eq_param k hdom i) _ _ g
    ((VarCat.embed_map_heq_self _ _ _ (by
      rw [E_eq_param k hdom]
      simp only [FExp.varity_var, Var.one_def, hv]
      exact Pi.single_eq_same _ _) (f (k i))).trans hg)

include hcod in
/-- `G⃗(I, f⃗)ᵢ = I` for `Eᵢ' = L`. -/
theorem leftG_map_param_heq {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (X : C)
    (i : Fin D.m) : (leftG ξ hl hD).map (𝟙 X ×ₘ f.op) i ≍ 𝟙 X :=
  interp_var_map_heq ξ.fn _ 0 (E'_eq_self hcod i) _ _ (𝟙 X) (VarCat.embed_map_heq_self
    ((DeclEq.E' S D i).varity 0) .pos _ (by rw [E'_eq_self hcod]; simp [Var.one_def]) (𝟙 X))

variable (hξ : ξ.Models (S.declEqs D hS hD))

include hl hξ in
/-- The injections are natural: `ξL(f⃗) ∘ αᵢ = αᵢ ∘ fₖᵢ`. -/
theorem leftInj_natural {a b : Fin D.n → C} (f : ofCs (D := D) a ⟶ ofCs b) (i : Fin D.m)
    (hv : D.extVar (k i) = .pos) {g : a (k i) ⟶ b (k i)} (hg : f (k i) ≍ g) :
    leftInj ξ k hdom hcod a i ≫ (ξ.fn (S.newSym D)).map f = g ≫ leftInj ξ k hdom hcod b i := by
  set La := leftAtOfC hS hD ξ hl hξ a
  set Lb := leftAtOfC hS hD ξ hl hξ b
  have hmap : La.desc (Lb.pull f) ≍ (ξ.fn (S.newSym D)).map f := by
    have h := Functor.hcongr_hom (leftFunctor_eq hS hD ξ hl hξ) f
    change (leftAt hS hD ξ hl hξ (ofCs a)).desc ((leftAt hS hD ξ hl hξ (ofCs b)).pull f) ≍ _ at h
    rw [leftAt_ofCs, leftAt_ofCs] at h
    exact h
  have oFa : ∀ X, (leftF ξ hl hD).obj (X, ofCs a) i = a (k i) := fun X =>
    (leftF_obj hD ξ hl X a i).trans (obj_E_param ξ k hdom X a i)
  have oFb : ∀ X, (leftF ξ hl hD).obj (X, ofCs b) i = b (k i) := fun X =>
    (leftF_obj hD ξ hl X b i).trans (obj_E_param ξ k hdom X b i)
  have oGa : ∀ X, (leftG ξ hl hD).obj (X, op (ofCs a)) i = X := fun X =>
    (leftG_obj hD ξ hl X a i).trans (obj_E'_self ξ hcod X a i)
  have oGb : ∀ X, (leftG ξ hl hD).obj (X, op (ofCs b)) i = X := fun X =>
    (leftG_obj hD ξ hl X b i).trans (obj_E'_self ξ hcod X b i)
  have hL : (La.eta ≫ (leftG ξ hl hD).map (La.desc (Lb.pull f) ×ₘ 𝟙 (op (ofCs a)))) i ≍
      leftInj ξ k hdom hcod a i ≫ La.desc (Lb.pull f) :=
    heq_comp (oFa _) (oGa _) (oGa _) (leftEta_heq hD ξ hl k hdom hcod a i)
      (leftG_map_heq hD ξ hl hcod a _ i)
  have hR : ((leftF ξ hl hD).map (La.desc (Lb.pull f) ×ₘ 𝟙 (ofCs a)) ≫ (Lb.pull f).str) i ≍
      𝟙 (a (k i)) ≫ g ≫ leftInj ξ k hdom hcod b i ≫ 𝟙 Lb.obj :=
    heq_comp (oFa _) (oFa _) (oGa _) (leftF_map_heq hD ξ hl k hdom a _ i)
      (heq_comp (oFa _) (oFb _) (oGa _) (leftF_map_param_heq hD ξ hl k hdom f _ i hv hg)
        (heq_comp (oFb _) (oGb _) (oGa _) (leftEta_heq hD ξ hl k hdom hcod b i)
          (leftG_map_param_heq hD ξ hl hcod f _ i)))
  have h := hL.symm.trans ((heq_of_eq (congrFun (La.desc_comm (Lb.pull f)) i)).trans hR)
  rw [Category.id_comp] at h
  exact eq_of_heq (((heq_comp rfl rfl rfl HEq.rfl hmap.symm).trans h).trans
    (heq_of_eq (congrArg (g ≫ ·) (Category.comp_id _))))

/-- The injection `αᵢ : Pₖᵢ → ξL(P)` at an arbitrary object `P` of the parameter category. -/
def leftInjP (P : Par D.extVar C) (i : Fin D.m) :
    toCs P (k i) ⟶ (ξ.fn (S.newSym D)).obj P :=
  leftInj ξ k hdom hcod (toCs P) i ≫
    eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P))

theorem leftInjP_ofCs (a : Fin D.n → C) (i : Fin D.m) :
    leftInjP ξ k hdom hcod (ofCs a) i ≍ leftInj ξ k hdom hcod a i := by
  have key : ∀ a' (_ : a' = a), leftInj ξ k hdom hcod a' i ≍ leftInj ξ k hdom hcod a i := by
    rintro _ rfl; rfl
  exact (comp_eqToHom_heq _ _).trans (key _ (toCs_ofCs a))

include hl hξ in
/-- `ξL(P)` is a coproduct of the `Pₖᵢ`, with the injections `αᵢ`. -/
theorem leftInjP_universal (P : Par D.extVar C) (B : C)
    (f : ∀ i, toCs P (k i) ⟶ B) :
    ∃! h : (ξ.fn (S.newSym D)).obj P ⟶ B, ∀ i, leftInjP ξ k hdom hcod P i ≫ h = f i := by
  obtain ⟨h₀, hh₀, hu⟩ := left_inj_universal hS hD ξ hl k hdom hcod hξ (toCs P) B f
  refine ⟨eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P)).symm ≫ h₀, fun i => ?_,
    fun h hh => ?_⟩
  · rw [leftInjP, Category.assoc, eqToHom_trans_assoc, eqToHom_refl, Category.id_comp]
    exact hh₀ i
  · have := hu (eqToHom (congrArg (ξ.fn (S.newSym D)).obj (ofCs_toCs P)) ≫ h)
      (fun i => by rw [← Category.assoc]; exact hh i)
    rw [← this, ← Category.assoc, eqToHom_trans, eqToHom_refl, Category.id_comp]

include hl hξ in
/-- The injections are natural, at arbitrary objects of the parameter category. -/
theorem leftInjP_natural {P Q : Par D.extVar C} (φ : P ⟶ Q) (i : Fin D.m)
    (hv : D.extVar (k i) = .pos)
    {g : toCs P (k i) ⟶
      toCs Q (k i)} (hg : φ (k i) ≍ g) :
    leftInjP ξ k hdom hcod P i ≫ (ξ.fn (S.newSym D)).map φ =
      g ≫ leftInjP ξ k hdom hcod Q i := by
  obtain ⟨a, rfl⟩ : ∃ a, ofCs a = P := ⟨_, ofCs_toCs P⟩
  obtain ⟨b, rfl⟩ : ∃ b, ofCs b = Q := ⟨_, ofCs_toCs Q⟩
  have ea := VarCat.unC_ofC _ (D.extVar_ne_free (k i)) (a (k i))
  have eb := VarCat.unC_ofC _ (D.extVar_ne_free (k i)) (b (k i))
  have h := leftInj_natural hS hD ξ hl k hdom hcod hξ φ i hv
    (g := eqToHom ea.symm ≫ g ≫ eqToHom eb) (hg.trans (eqToHom_comp_comp_eqToHom_heq _ _ _).symm)
  exact eq_of_heq ((heq_comp ea.symm rfl rfl (leftInjP_ofCs ξ k hdom hcod a i).symm HEq.rfl).symm.trans
    ((heq_of_eq h).trans (heq_comp ea.symm eb.symm rfl (eqToHom_comp_comp_eqToHom_heq _ _ _)
      (leftInjP_ofCs ξ k hdom hcod b i).symm)))

end Left

end DeclSem

end CPL
