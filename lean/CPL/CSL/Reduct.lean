module

public import CPL.CSL.Rename
public import CPL.CSL.MapExpDen

/-!
# Reducts of structures along signature morphisms, and the satisfaction condition

A signature morphism `σ : S ⟶ S'` turns an assignment `ξ'` of `S'` in `C` into an assignment
`ξ'|σ` of `S` (`CSig.Assignment.reduct`): a symbol of `S` is interpreted as its image under `σ`.
This is how a structure of a signature extended by declarations is a structure of the smaller
signature.

Main results:

* `AExp.den_rename`: the denotation of `σe` under `ξ'` is that of `e` under `ξ'|σ`.
* `CSig.Assignment.satisfies_rename_iff`: the satisfaction condition
  `ξ' ⊨ σφ ↔ ξ'|σ ⊨ φ`, and `models_rename_iff` for theories.
* `reduct_id`, `reduct_comp`: reducts are functorial.
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

variable {S S' S'' : CSig}

/-- Interpreting the renamed expression `σK` with `ξ'` is interpreting `K` with `ξ' ∘ σ`. -/
theorem FExp.obj_rename {Γ Γ' : FSig} (σ : Γ.Hom Γ') (ξ : Γ'.Assignment C) {n : ℕ}
    (K : FExp Γ n) (A : Fin n → C) :
    (K.rename σ).obj ξ A = K.obj (fun _ _ F => ξ (σ.map F)) A := by
  induction K with
  | var i => simp only [FExp.rename_var, FExp.obj_var]
  | app F E ih =>
    simp only [FExp.rename_app, FExp.obj_app, ih]

theorem eqToHom_comp_heq_self {X X' Y : C} (p : X = X') (f : X' ⟶ Y) : eqToHom p ≫ f ≍ f := by
  subst p; simp

theorem comp_eqToHom_heq_self {X Y Y' : C} (f : X ⟶ Y) (p : Y = Y') : f ≫ eqToHom p ≍ f := by
  subst p; simp

/-- `eqToHom ≫ eqToHom ≫ f ≫ eqToHom ≫ eqToHom ≍ f`. -/
theorem eqToHom_eqToHom_heq {W X X' Y Y' Z : C} (p : W = X) (q : X = X') (f : X' ⟶ Y)
    (r : Y = Y') (t : Y' = Z) : eqToHom p ≫ eqToHom q ≫ f ≫ eqToHom r ≫ eqToHom t ≍ f := by
  subst p q r t; simp

namespace CSig.Assignment

/-- The reduct `ξ'|σ` of an assignment of `S'` along `σ : S ⟶ S'`. -/
def reduct (σ : S ⟶ S') (ξ : S'.Assignment C) : S.Assignment C where
  fn _ _ F := ξ.fn (σ.fsig.map F)
  nt α A := eqToHom ((FExp.obj_rename _ _ _ _).symm.trans
      (congrArg (FExp.obj ξ.fn · A) (σ.ntDom_nt α).symm)) ≫
    ξ.nt (σ.nt α) A ≫
    eqToHom ((congrArg (FExp.obj ξ.fn · A) (σ.ntCod_nt α)).trans (FExp.obj_rename _ _ _ _))
  fac ψ A f := eqToHom ((FExp.obj_rename _ _ _ _).symm.trans
      (congrArg (FExp.obj ξ.fn · A) (σ.facDom_fac ψ).symm)) ≫
    ξ.fac (σ.fac ψ) A (fun i =>
      eqToHom ((congrArg (FExp.obj ξ.fn · A) (σ.facPremDom_fac ψ i)).trans
        (FExp.obj_rename _ _ _ _)) ≫ f i ≫
      eqToHom ((FExp.obj_rename _ _ _ _).symm.trans
        (congrArg (FExp.obj ξ.fn · A) (σ.facPremCod_fac ψ i).symm))) ≫
    eqToHom ((congrArg (FExp.obj ξ.fn · A) (σ.facCod_fac ψ)).trans (FExp.obj_rename _ _ _ _))

theorem reduct_fn (σ : S ⟶ S') (ξ : S'.Assignment C) {k : ℕ} {v : Fin k → Var}
    (F : S.Γ.Sym k v) : (ξ.reduct σ).fn F = ξ.fn (σ.fsig.map F) :=
  rfl

end CSig.Assignment

namespace AExp

variable {V : Type} {l : ℕ} (σ : S ⟶ S') (ξ : S'.Assignment C) (A : Fin l → C)

/-- The denotation of a renamed expression: `(ξ'(σe))_A ≍ ((ξ'|σ)e)_A`, for assignments that
agree. -/
theorem den_rename {ρ : Ctx S V l} (ω' : MorAssignment ξ (Ctx.rename σ ρ) A)
    (ω : MorAssignment (ξ.reduct σ) ρ A) (hω : ∀ f, ω' f ≍ ω f)
    {e : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ e K L) {K' L' : FExp S'.Γ l}
    (h' : HasType (Ctx.rename σ ρ) (e.rename σ) K' L') :
    den ξ A ω' (e.rename σ) K' L' h' ≍ den (ξ.reduct σ) A ω e K L h := by
  induction h generalizing K' L' with
  | id K =>
    obtain ⟨rfl, rfl⟩ := h'.unique ((HasType.id (ρ := ρ) K).rename σ)
    exact congr_arg_heq (fun X => 𝟙 X) (FExp.obj_rename _ _ _ _)
  | comp h₁ h₂ ih₁ ih₂ =>
    obtain ⟨rfl, rfl⟩ := h'.unique ((HasType.comp h₁ h₂).rename σ)
    rw [den_comp _ _ _ h₁ h₂]
    refine (heq_of_eq (den_comp ξ A ω' (h₁.rename σ) (h₂.rename σ))).trans ?_
    exact heq_comp (FExp.obj_rename _ _ _ _) (FExp.obj_rename _ _ _ _) (FExp.obj_rename _ _ _ _)
      (ih₂ _) (ih₁ _)
  | nt α Ks =>
    simp only [AExp.rename, den, CSig.Assignment.reduct, Category.assoc, eqToHom_comp_heq_iff,
      comp_eqToHom_heq_iff]
    exact (ξ.nt_heq _ (funext fun _ => FExp.obj_rename _ _ _ _)).trans
      (eqToHom_eqToHom_heq _ _ _ _ _).symm
  | fac ψ Ks es hs ih =>
    simp only [AExp.rename, den, CSig.Assignment.reduct, Category.assoc, eqToHom_comp_heq_iff,
      comp_eqToHom_heq_iff]
    refine HEq.trans ?_ (eqToHom_eqToHom_heq _ _ _ _ _).symm
    refine ξ.fac_heq _ (funext fun _ => FExp.obj_rename _ _ _ _) fun i => ?_
    refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
    refine HEq.trans ?_ (eqToHom_eqToHom_heq _ _ _ _ _).symm
    exact ih i _
  | @fn k v F es Ks Ls hs hfix ih =>
    obtain ⟨rfl, rfl⟩ := h'.unique ((HasType.fn F es Ks Ls hs hfix).rename σ)
    have hs' : ∀ i, HasType (Ctx.rename σ ρ) ((es i).rename σ)
        ((v i).src ((Ks i).rename σ.fsig) ((Ls i).rename σ.fsig))
        ((v i).tgt ((Ks i).rename σ.fsig) ((Ls i).rename σ.fsig)) := fun i => by
      rw [← Var.src_rename, ← Var.tgt_rename]
      exact (hs i).rename σ
    have hfix' : ∀ i, v i = .fixed → (es i).rename σ = .id ((Ks i).rename σ.fsig) :=
      fun i hv => by rw [hfix i hv]; rfl
    rw [den_fn _ _ _ F es Ks Ls hs hfix]
    refine (heq_of_eq (den_fn ξ A ω' (σ.fsig.map F) _ _ _ hs' hfix')).trans ?_
    simp only [denFn, eqToHom_comp_heq_iff, comp_eqToHom_heq_iff, heq_eqToHom_comp_iff,
      heq_comp_eqToHom_iff]
    refine Functor.map_heq_of_heq _ (funext fun i => ?_) (funext fun i => ?_)
      (pi_hom_heq (fun i => ?_) (fun i => ?_) fun i => ?_)
    · exact congrArg (VarCat.ofC _) (FExp.obj_rename _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_rename _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_rename _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_rename _ _ _ _)
    refine VarCat.ofHom_heq _ (FExp.obj_rename _ _ _ _) (FExp.obj_rename _ _ _ _) ?_ _ _
    refine (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ?_
    exact HEq.trans (ih i _) (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
  | var f =>
    have h₁ := (den_heq ξ A ω' h' (HasType.var (ρ := Ctx.rename σ ρ) f)).trans
      (heq_of_eq (den_var ξ A ω' f))
    exact h₁.trans ((hω f).trans (heq_of_eq (den_var (ξ.reduct σ) A ω f)).symm)

end AExp

namespace CSig.Assignment

variable {V : Type} {l : ℕ} (σ : S ⟶ S') (ξ : S'.Assignment C)

/-- An assignment of morphism variables for `σρ` in `ξ'` as one for `ρ` in `ξ'|σ`. -/
def reductMor {ρ : AExp.Ctx S V l} {A : Fin l → C} (ω' : MorAssignment ξ (Ctx.rename σ ρ) A) :
    MorAssignment (ξ.reduct σ) ρ A :=
  fun f => eqToHom (FExp.obj_rename _ _ _ _).symm ≫ ω' f ≫ eqToHom (FExp.obj_rename _ _ _ _)

/-- An assignment of morphism variables for `ρ` in `ξ'|σ` as one for `σρ` in `ξ'`. -/
def unreductMor {ρ : AExp.Ctx S V l} {A : Fin l → C} (ω : MorAssignment (ξ.reduct σ) ρ A) :
    MorAssignment ξ (Ctx.rename σ ρ) A :=
  fun f => eqToHom (FExp.obj_rename _ _ _ _) ≫ ω f ≫ eqToHom (FExp.obj_rename _ _ _ _).symm

theorem holds_rename_iff {ρ : AExp.Ctx S V l} {A : Fin l → C} (E : TEq ρ)
    (ω' : MorAssignment ξ (Ctx.rename σ ρ) A) (ω : MorAssignment (ξ.reduct σ) ρ A)
    (hω : ∀ f, ω' f ≍ ω f) : (E.rename σ).Holds ξ A ω' ↔ E.Holds (ξ.reduct σ) A ω := by
  have hl := den_rename σ ξ A ω' ω hω E.lhs_ty (E.lhs_ty.rename σ)
  have hr := den_rename σ ξ A ω' ω hω E.rhs_ty (E.rhs_ty.rename σ)
  exact ⟨fun h => eq_of_heq (hl.symm.trans ((heq_of_eq h).trans hr)),
    fun h => eq_of_heq (hl.trans ((heq_of_eq h).trans hr.symm))⟩

/-- The satisfaction condition: `ξ' ⊨ σφ ↔ ξ'|σ ⊨ φ`. -/
theorem satisfies_rename_iff (φ : CEq S) : ξ.Satisfies (φ.rename σ) ↔ (ξ.reduct σ).Satisfies φ := by
  constructor
  · intro h A ω hprem
    have hω : ∀ f, unreductMor σ ξ ω f ≍ ω f := fun f => eqToHom_comp_comp_eqToHom_heq _ _ _
    exact (holds_rename_iff σ ξ _ _ _ hω).1
      (h A _ fun i => (holds_rename_iff σ ξ _ _ _ hω).2 (hprem i))
  · intro h A ω' hprem
    have hω : ∀ f, ω' f ≍ reductMor σ ξ ω' f := fun f => (eqToHom_comp_comp_eqToHom_heq _ _ _).symm
    exact (holds_rename_iff σ ξ _ _ _ hω).2
      (h A _ fun i => (holds_rename_iff σ ξ _ _ _ hω).1 (hprem i))

/-- The satisfaction condition for theories: `ξ' ⊨ σΘ ↔ ξ'|σ ⊨ Θ`. -/
theorem models_rename_iff (Θ : CTheory S) : ξ.Models (Θ.rename σ) ↔ (ξ.reduct σ).Models Θ :=
  ⟨fun h φ hφ => (satisfies_rename_iff σ ξ φ).1 (h _ ⟨φ, hφ, rfl⟩),
    fun h _ ⟨φ, hφ, e⟩ => e ▸ (satisfies_rename_iff σ ξ φ).2 (h φ hφ)⟩

/-- Two assignments with the same functors are equal when their natural transformations and
factorizers agree up to `HEq`. -/
theorem ext_heq {ξ₁ ξ₂ : S.Assignment C} (hfn : ξ₁.fn = ξ₂.fn)
    (hnt : ∀ {n} (α : S.NT n) (A : Fin n → C), ξ₁.nt α A ≍ ξ₂.nt α A)
    (hfac : ∀ {n m} (ψ : S.Fac n m) (A : Fin n → C) (f₁ f₂) (_ : ∀ i, f₁ i ≍ f₂ i),
      ξ₁.fac ψ A f₁ ≍ ξ₂.fac ψ A f₂) : ξ₁ = ξ₂ := by
  cases ξ₁ with
  | mk fn₁ nt₁ fac₁ =>
  cases ξ₂ with
  | mk fn₂ nt₂ fac₂ =>
  simp only at hfn
  subst hfn
  have e₁ : @nt₁ = @nt₂ := by
    funext n α A
    exact eq_of_heq (hnt α A)
  subst e₁
  have e₂ : @fac₁ = @fac₂ := by
    funext n m ψ A f
    exact eq_of_heq (hfac ψ A f f fun _ => HEq.rfl)
  subst e₂
  rfl

/-- The reduct along the identity is the assignment itself. -/
theorem reduct_id : ξ.reduct (𝟙 S') = ξ :=
  ext_heq rfl (fun _ _ => eqToHom_comp_comp_eqToHom_heq _ _ _) fun ψ _ _ _ hf =>
    (eqToHom_comp_comp_eqToHom_heq _ _ _).trans
      (fac_heq ξ ψ rfl fun i => (eqToHom_comp_comp_eqToHom_heq _ _ _).trans (hf i))

/-- Reducts compose: `ξ''|(σ ≫ τ) = (ξ''|τ)|σ`. -/
theorem reduct_comp (τ : S' ⟶ S'') (ξ : S''.Assignment C) :
    ξ.reduct (σ ≫ τ) = (ξ.reduct τ).reduct σ :=
  ext_heq rfl (fun _ _ => (eqToHom_comp_comp_eqToHom_heq _ _ _).trans
      ((eqToHom_comp_comp_eqToHom_heq _ _ _).trans
        (eqToHom_comp_comp_eqToHom_heq _ _ _)).symm)
    fun _ _ _ _ hf => (eqToHom_comp_comp_eqToHom_heq _ _ _).trans (HEq.trans
      (fac_heq ξ _ rfl fun i => (eqToHom_comp_comp_eqToHom_heq _ _ _).trans ((hf i).trans
        ((eqToHom_comp_comp_eqToHom_heq _ _ _).trans
          (eqToHom_comp_comp_eqToHom_heq _ _ _)).symm))
      ((eqToHom_comp_comp_eqToHom_heq _ _ _).trans
        (eqToHom_comp_comp_eqToHom_heq _ _ _)).symm)

end CSig.Assignment

end CPL
