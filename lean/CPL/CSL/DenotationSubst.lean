module

public import CPL.CSL.Denotation

/-!
# Denotations and substitution

Two kinds of substitution act on annotated expressions:

* `e[K₁, …, Kₗ]`, substitution into the annotations (`AExp.subst`, Def 2.4.6);
* `e[e₁'', …, eₚ''/f₁, …, fₚ]`, substitution of annotated expressions for morphism variables
  (`AExp.bind`, used in Def 2.6.5 (6)).

This file shows how denotations behave under both:

* `AExp.den_bind`: the denotation of `e[e''/f]` is the denotation of `e` under the assignment
  `ω(f) = ξe''_f`.
* `AExp.den_subst`: the denotation of `e[K₁, …, Kₗ]` at `A` is the denotation of `e` at
  `ξK₁(A), …, ξKₗ(A)` (Prop 2.1.18 lifted to expressions). The two have types that are only
  propositionally equal, so the statement is a `HEq`.

They are used to show that satisfaction of conditional equations is closed under instances
(`CPL/CSL/Sentence.lean`), which is the soundness of rule (6) of Def 2.6.5.
-/

@[expose] public section

namespace CPL

open CategoryTheory

universe v₁ u₁

variable {C : Type u₁} [Category.{v₁} C]

/-! ### `HEq` congruence lemmas -/

theorem VarCat.ofHom_heq (v : Var) {X Y X' Y' : C} (hX : X = X') (hY : Y = Y')
    {f : v.src X Y ⟶ v.tgt X Y} {f' : v.src X' Y' ⟶ v.tgt X' Y'} (hf : f ≍ f')
    (h : v = .fixed → X = Y) (h' : v = .fixed → X' = Y') :
    VarCat.ofHom v f h ≍ VarCat.ofHom v f' h' := by
  subst hX hY
  cases eq_of_heq hf
  rfl

theorem Functor.map_heq_of_heq {D E : Type*} [Category D] [Category E] (G : D ⥤ E)
    {X Y X' Y' : D} (hX : X = X') (hY : Y = Y') {f : X ⟶ Y} {f' : X' ⟶ Y'} (hf : f ≍ f') :
    G.map f ≍ G.map f' := by
  subst hX hY
  cases eq_of_heq hf
  rfl

theorem pi_hom_heq {ι : Type*} {D : ι → Type*} [∀ i, Category (D i)] {X Y X' Y' : ∀ i, D i}
    (hX : ∀ i, X i = X' i) (hY : ∀ i, Y i = Y' i) {f : X ⟶ Y} {f' : X' ⟶ Y'}
    (hf : ∀ i, f i ≍ f' i) : f ≍ f' := by
  obtain rfl : X = X' := funext hX
  obtain rfl : Y = Y' := funext hY
  exact heq_of_eq (funext fun i => eq_of_heq (hf i))

namespace CSig.Assignment

variable {S : CSig} (ξ : S.Assignment C)

theorem nt_heq {n : ℕ} (α : S.NT n) {A A' : Fin n → C} (hA : A = A') :
    ξ.nt α A ≍ ξ.nt α A' := by
  subst hA; rfl

theorem fac_heq {n m : ℕ} (ψ : S.Fac n m) {A A' : Fin n → C} (hA : A = A')
    {f : ∀ i, (S.facPremDom ψ i).obj ξ.fn A ⟶ (S.facPremCod ψ i).obj ξ.fn A}
    {f' : ∀ i, (S.facPremDom ψ i).obj ξ.fn A' ⟶ (S.facPremCod ψ i).obj ξ.fn A'}
    (hf : ∀ i, f i ≍ f' i) : ξ.fac ψ A f ≍ ξ.fac ψ A' f' := by
  subst hA
  obtain rfl : f = f' := funext fun i => eq_of_heq (hf i)
  rfl

end CSig.Assignment

namespace AExp

variable {S : CSig} {V W : Type} {l m : ℕ}

/-! ### Substitution for morphism variables -/

/-- `e[σ(f₁), …, σ(fₚ)/f₁, …, fₚ]`: replace every morphism variable `f` of `e` with `σ(f)`. -/
def bind (σ : V → AExp S W l) : AExp S V l → AExp S W l
  | id K => id K
  | comp e₁ e₂ => comp (e₁.bind σ) (e₂.bind σ)
  | nt α Ks => nt α Ks
  | fac ψ Ks es => fac ψ Ks (fun i => (es i).bind σ)
  | fn F es => fn F (fun i => (es i).bind σ)
  | var f => σ f

/-- Substitution for morphism variables preserves types: if `ρ ⊢ e : K → L` and
`ρ' ⊢ σ(f) : ρ(f)` for every `f`, then `ρ' ⊢ e[σ] : K → L`. -/
theorem HasType.bind {ρ : Ctx S V l} {ρ' : Ctx S W l} {σ : V → AExp S W l}
    (hσ : ∀ f, HasType ρ' (σ f) (ρ f).1 (ρ f).2) {e : AExp S V l} {K L : FExp S.Γ l}
    (h : HasType ρ e K L) : HasType ρ' (e.bind σ) K L := by
  induction h with
  | id K => exact .id K
  | comp _ _ ih₁ ih₂ => exact .comp ih₁ ih₂
  | nt α Ks => exact .nt α Ks
  | fac ψ Ks es _ ih => exact .fac ψ Ks _ ih
  | fn F es Ks Ls _ hfix ih =>
    exact .fn F _ Ks Ls ih fun i hv => by simp only [hfix i hv, AExp.bind]
  | var f => exact hσ f

variable (ξ : S.Assignment C)

/-- The denotation of `e[σ]` under `ω` is the denotation of `e` under `f ↦ ξ(σ(f))`. -/
theorem den_bind {ρ : Ctx S V l} {ρ' : Ctx S W l} {σ : V → AExp S W l}
    (hσ : ∀ f, HasType ρ' (σ f) (ρ f).1 (ρ f).2) (A : Fin l → C) (ω : MorAssignment ξ ρ' A)
    {e : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ e K L) :
    den ξ A ω (e.bind σ) K L (h.bind hσ) =
      den ξ A (fun f => den ξ A ω (σ f) _ _ (hσ f)) e K L h := by
  induction h with
  | id K => rfl
  | comp h₁ h₂ ih₁ ih₂ =>
    rw [den_comp ξ A _ h₁ h₂, ← ih₁, ← ih₂]
    exact den_comp ξ A ω (h₁.bind hσ) (h₂.bind hσ)
  | nt α Ks => rfl
  | fac ψ Ks es hs ih =>
    rw [den_fac ξ A _ ψ Ks es hs]
    exact (den_fac ξ A ω ψ Ks _ (fun i => (hs i).bind hσ)).trans (by simp only [ih])
  | fn F es Ks Ls hs hfix ih =>
    rw [den_fn ξ A _ F es Ks Ls hs hfix]
    exact (den_fn ξ A ω F _ Ks Ls (fun i => (hs i).bind hσ)
      (fun i hv => by simp only [hfix i hv, AExp.bind])).trans (by simp only [ih])
  | var f => simp only [den_var]; rfl

/-! ### Substitution into the annotations -/

/-- The types of `e[K₁, …, Kₗ]` are those of `e` composed with `K₁, …, Kₗ`. -/
theorem HasType.subst_type {ρ : Ctx S V l} {e : AExp S V l} {K L : FExp S.Γ l}
    (h : HasType ρ e K L) (Ms : Fin l → FExp S.Γ m) {K' L' : FExp S.Γ m}
    (h' : HasType (ρ.subst Ms) (e.subst Ms) K' L') : K' = K.subst Ms ∧ L' = L.subst Ms :=
  h'.unique (h.subst Ms)

/-- Hagino, Prop 2.1.18 for expressions: the denotation of `e[K₁, …, Kₗ]` at `A` is the
denotation of `e` at `ξK₁(A), …, ξKₗ(A)`, for assignments `ω'`, `ω` that agree. -/
theorem den_subst {ρ : Ctx S V l} (Ms : Fin l → FExp S.Γ m) (A : Fin m → C)
    (ω : MorAssignment ξ (ρ.subst Ms) A)
    (ω' : MorAssignment ξ ρ (fun i => (Ms i).obj ξ.fn A)) (hω : ∀ f, ω f ≍ ω' f)
    {e : AExp S V l} {K L : FExp S.Γ l} (h : HasType ρ e K L) {K' L' : FExp S.Γ m}
    (h' : HasType (ρ.subst Ms) (e.subst Ms) K' L') :
    den ξ A ω (e.subst Ms) K' L' h' ≍ den ξ (fun i => (Ms i).obj ξ.fn A) ω' e K L h := by
  induction h generalizing K' L' with
  | id K =>
    obtain ⟨rfl, rfl⟩ := (HasType.id (ρ := ρ) K).subst_type Ms h'
    exact congr_arg_heq (fun X => 𝟙 X) (FExp.obj_subst _ _ _ _)
  | comp h₁ h₂ ih₁ ih₂ =>
    obtain ⟨rfl, rfl⟩ := (HasType.comp h₁ h₂).subst_type Ms h'
    rw [den_comp ξ _ _ h₁ h₂]
    refine (heq_of_eq (den_comp ξ A ω (h₁.subst Ms) (h₂.subst Ms))).trans ?_
    exact heq_comp (FExp.obj_subst _ _ _ _) (FExp.obj_subst _ _ _ _) (FExp.obj_subst _ _ _ _)
      (ih₂ _) (ih₁ _)
  | nt α Ks =>
    simp only [AExp.subst, den, eqToHom_comp_heq_iff, comp_eqToHom_heq_iff,
      heq_eqToHom_comp_iff, heq_comp_eqToHom_iff]
    exact ξ.nt_heq α (funext fun _ => FExp.obj_subst _ _ _ _)
  | fac ψ Ks es hs ih =>
    simp only [AExp.subst, den, eqToHom_comp_heq_iff, comp_eqToHom_heq_iff,
      heq_eqToHom_comp_iff, heq_comp_eqToHom_iff]
    refine ξ.fac_heq ψ (funext fun _ => FExp.obj_subst _ _ _ _) fun i => ?_
    simp only [eqToHom_comp_heq_iff, comp_eqToHom_heq_iff, heq_eqToHom_comp_iff,
      heq_comp_eqToHom_iff]
    exact ih i _
  | @fn k v F es Ks Ls hs hfix ih =>
    obtain ⟨rfl, rfl⟩ := (HasType.fn F es Ks Ls hs hfix).subst_type Ms h'
    have hs' : ∀ i, HasType (ρ.subst Ms) ((es i).subst Ms)
        ((v i).src ((Ks i).subst Ms) ((Ls i).subst Ms))
        ((v i).tgt ((Ks i).subst Ms) ((Ls i).subst Ms)) := fun i => by
      rw [← Var.src_map (FExp.subst · Ms), ← Var.tgt_map (FExp.subst · Ms)]
      exact (hs i).subst Ms
    have hfix' : ∀ i, v i = .fixed → (es i).subst Ms = .id ((Ks i).subst Ms) := fun i hv => by
      rw [hfix i hv]; rfl
    rw [den_fn ξ _ _ F es Ks Ls hs hfix]
    refine (heq_of_eq (den_fn ξ A ω F _ _ _ hs' hfix')).trans ?_
    simp only [denFn, eqToHom_comp_heq_iff, comp_eqToHom_heq_iff, heq_eqToHom_comp_iff,
      heq_comp_eqToHom_iff]
    refine Functor.map_heq_of_heq _ (funext fun i => ?_) (funext fun i => ?_)
      (pi_hom_heq (fun i => ?_) (fun i => ?_) fun i => ?_)
    · exact congrArg (VarCat.ofC _) (FExp.obj_subst _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_subst _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_subst _ _ _ _)
    · exact congrArg (VarCat.ofC _) (FExp.obj_subst _ _ _ _)
    refine VarCat.ofHom_heq _ (FExp.obj_subst _ _ _ _) (FExp.obj_subst _ _ _ _) ?_ _ _
    simp only [eqToHom_comp_heq_iff, comp_eqToHom_heq_iff, heq_eqToHom_comp_iff,
      heq_comp_eqToHom_iff]
    exact ih i _
  | var f =>
    obtain ⟨rfl, rfl⟩ := (HasType.var (ρ := ρ) f).subst_type Ms h'
    simp only [AExp.subst, den, eqToHom_comp_heq_iff, comp_eqToHom_heq_iff,
      heq_eqToHom_comp_iff, heq_comp_eqToHom_iff]
    exact hω f

end AExp

end CPL
