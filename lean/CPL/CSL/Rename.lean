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

/-- The translation `σΘ` of a theory. -/
def CTheory.rename (σ : S ⟶ S') (Θ : CTheory S) : CTheory S' := CEq.rename σ '' Θ

end CPL
