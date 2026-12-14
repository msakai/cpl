module

public import CPL.CSL.Sentence

/-!
# Translating expressions and sentences along signature morphisms

A signature morphism `σ : S ⟶ S'` (Hagino, Def 2.2.4) translates annotated expressions
(`AExp.rename`), typings (`AExp.HasType.rename`), equations (`TEq.rename`, `CEq.rename`) and
theories (`CTheory.rename`). This is what makes a CDT declaration a theory extension
`⟨Γ, Δ, Ψ, Θ⟩ → ⟨Γ ∪ {L}, …, σΘ ∪ …⟩` (Def 3.4.1).
-/

@[expose] public section

namespace CPL

open CategoryTheory AExp

variable {S S' : CSig} {V : Type} {l : ℕ}

namespace AExp

/-- `σe`: rename the symbols of an annotated expression along `σ`. -/
def rename (σ : S ⟶ S') : AExp S V l → AExp S' V l
  | id K => id (K.rename σ.fsig)
  | comp e₁ e₂ => comp (e₁.rename σ) (e₂.rename σ)
  | nt α Ks => nt (σ.nt α) (fun i => (Ks i).rename σ.fsig)
  | fac ψ Ks es => fac (σ.fac ψ) (fun i => (Ks i).rename σ.fsig) (fun i => (es i).rename σ)
  | fn F es => fn (σ.fsig.map F) (fun i => (es i).rename σ)
  | var f => var f

/-- `σρ`: rename the types of a morphism variable environment along `σ`. -/
def Ctx.rename (σ : S ⟶ S') (ρ : Ctx S V l) : Ctx S' V l :=
  fun f => ((ρ f).1.rename σ.fsig, (ρ f).2.rename σ.fsig)

theorem _root_.CPL.Var.src_rename {Γ Γ' : FSig} (σ : Γ.Hom Γ') (v : Var) (K L : FExp Γ l) :
    (v.src K L).rename σ = v.src (K.rename σ) (L.rename σ) := by
  cases v <;> rfl

theorem _root_.CPL.Var.tgt_rename {Γ Γ' : FSig} (σ : Γ.Hom Γ') (v : Var) (K L : FExp Γ l) :
    (v.tgt K L).rename σ = v.tgt (K.rename σ) (L.rename σ) := by
  cases v <;> rfl

/-- Renaming preserves typing: from `ρ ⊢ e : K → L`, `σρ ⊢ σe : σK → σL`. -/
theorem HasType.rename (σ : S ⟶ S') {ρ : Ctx S V l} {e : AExp S V l} {K L : FExp S.Γ l}
    (h : HasType ρ e K L) :
    HasType (Ctx.rename σ ρ) (e.rename σ) (K.rename σ.fsig) (L.rename σ.fsig) := by
  induction h with
  | id K => exact .id _
  | comp _ _ ih₁ ih₂ => exact .comp ih₁ ih₂
  | nt α Ks =>
    simp only [FExp.rename_subst, ← σ.ntDom_nt, ← σ.ntCod_nt]
    exact .nt _ _
  | fac ψ Ks es _ ih =>
    simp only [FExp.rename_subst, ← σ.facDom_fac, ← σ.facCod_fac]
    refine .fac _ _ _ fun i => ?_
    have := ih i
    simp only [FExp.rename_subst, ← σ.facPremDom_fac, ← σ.facPremCod_fac] at this
    exact this
  | fn F es Ks Ls _ hfix ih =>
    refine .fn (σ.fsig.map F) _ (fun i => (Ks i).rename σ.fsig) (fun i => (Ls i).rename σ.fsig)
      (fun i => ?_) (fun i hv => ?_)
    · have := ih i
      rw [Var.src_rename, Var.tgt_rename] at this
      exact this
    · simp only [AExp.rename, hfix i hv]
  | var f => exact .var f

@[simp] theorem rename_id (e : AExp S V l) : e.rename (𝟙 S) = e := by
  induction e with
  | id K => exact congrArg AExp.id (FExp.rename_id K)
  | comp e₁ e₂ ih₁ ih₂ => simp only [AExp.rename, ih₁, ih₂]
  | nt α Ks => exact congrArg (AExp.nt α) (funext fun i => FExp.rename_id (Ks i))
  | fac ψ Ks es ih =>
    exact congrArg₂ (AExp.fac ψ) (funext fun i => FExp.rename_id (Ks i)) (funext ih)
  | fn F es ih => exact congrArg (AExp.fn F) (funext ih)
  | var f => rfl

theorem rename_rename {S'' : CSig} (σ : S ⟶ S') (τ : S' ⟶ S'') (e : AExp S V l) :
    (e.rename σ).rename τ = e.rename (σ ≫ τ) := by
  induction e with
  | id K => exact congrArg AExp.id (FExp.rename_rename _ _ K)
  | comp e₁ e₂ ih₁ ih₂ => simp only [AExp.rename, ih₁, ih₂]
  | nt α Ks =>
    exact congrArg (AExp.nt _) (funext fun i => FExp.rename_rename _ _ (Ks i))
  | fac ψ Ks es ih =>
    exact congrArg₂ (AExp.fac _) (funext fun i => FExp.rename_rename _ _ (Ks i)) (funext ih)
  | fn F es ih => exact congrArg (AExp.fn _) (funext ih)
  | var f => rfl

theorem Ctx.rename_id (ρ : Ctx S V l) : Ctx.rename (𝟙 S) ρ = ρ :=
  funext fun _ => Prod.ext (FExp.rename_id _) (FExp.rename_id _)

theorem Ctx.rename_rename {S'' : CSig} (σ : S ⟶ S') (τ : S' ⟶ S'') (ρ : Ctx S V l) :
    Ctx.rename τ (Ctx.rename σ ρ) = Ctx.rename (σ ≫ τ) ρ :=
  funext fun _ => Prod.ext (FExp.rename_rename _ _ _) (FExp.rename_rename _ _ _)

end AExp

namespace TEq

variable {ρ : Ctx S V l}

/-- The translation `σ(e = e')` of a typed equation. -/
def rename (σ : S ⟶ S') (E : TEq ρ) : TEq (Ctx.rename σ ρ) where
  lhs := E.lhs.rename σ
  rhs := E.rhs.rename σ
  dom := E.dom.rename σ.fsig
  cod := E.cod.rename σ.fsig
  lhs_ty := E.lhs_ty.rename σ
  rhs_ty := E.rhs_ty.rename σ

end TEq

/-- The translation `σφ` of a conditional equation. -/
def CEq.rename (σ : S ⟶ S') (φ : CEq S) : CEq S' where
  l := φ.l
  V := φ.V
  ρ := Ctx.rename σ φ.ρ
  n := φ.n
  prem i := (φ.prem i).rename σ
  concl := φ.concl.rename σ

theorem TEq.heq_of_eq {ρ ρ' : Ctx S V l} (hρ : ρ = ρ') {E : TEq ρ} {E' : TEq ρ'}
    (hl : E.lhs = E'.lhs) (hr : E.rhs = E'.rhs) (hd : E.dom = E'.dom) (hc : E.cod = E'.cod) :
    E ≍ E' := by
  subst hρ
  cases E; cases E'
  simp only at hl hr hd hc
  subst hl hr hd hc
  rfl

theorem CEq.rename_id (φ : CEq S) : φ.rename (𝟙 S) = φ := by
  obtain ⟨l, V, ρ, n, prem, concl⟩ := φ
  have hρ := Ctx.rename_id ρ
  simp only [CEq.rename, CEq.mk.injEq, heq_eq_eq, true_and]
  refine ⟨hρ, Function.hfunext rfl fun i i' hi => ?_, ?_⟩
  · cases hi
    exact TEq.heq_of_eq hρ (AExp.rename_id _) (AExp.rename_id _) (FExp.rename_id _)
      (FExp.rename_id _)
  · exact TEq.heq_of_eq hρ (AExp.rename_id _) (AExp.rename_id _) (FExp.rename_id _)
      (FExp.rename_id _)

theorem CEq.rename_rename {S'' : CSig} (σ : S ⟶ S') (τ : S' ⟶ S'') (φ : CEq S) :
    (φ.rename σ).rename τ = φ.rename (σ ≫ τ) := by
  obtain ⟨l, V, ρ, n, prem, concl⟩ := φ
  have hρ := Ctx.rename_rename σ τ ρ
  simp only [CEq.rename, CEq.mk.injEq, heq_eq_eq, true_and]
  refine ⟨hρ, Function.hfunext rfl fun i i' hi => ?_, ?_⟩
  · cases hi
    exact TEq.heq_of_eq hρ (AExp.rename_rename _ _ _) (AExp.rename_rename _ _ _)
      (FExp.rename_rename _ _ _) (FExp.rename_rename _ _ _)
  · exact TEq.heq_of_eq hρ (AExp.rename_rename _ _ _) (AExp.rename_rename _ _ _)
      (FExp.rename_rename _ _ _) (FExp.rename_rename _ _ _)

/-- The translation `σΘ` of a theory. -/
def CTheory.rename (σ : S ⟶ S') (Θ : CTheory S) : CTheory S' := CEq.rename σ '' Θ

end CPL
